;;; nnmatrix-e2ee.el --- End-to-end encryption through a local proxy  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; Author: Ben H. W. <foss@bhw.name>
;; Maintainer: Ben H. W. <foss@bhw.name>
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Nnmatrix's end-to-end encryption comes from a local proxy,
;; nnmatrix-e2ee, written in Rust on matrix-sdk-crypto (in the e2ee/
;; directory of this repository): every request to a homeserver goes
;; through it, and it decrypts what nnmatrix receives and encrypts what
;; nnmatrix sends.  This library installs, runs and supervises it.
;;
;; `nnmatrix-connect' starts the proxy when it is not running (getting
;; the binary first, as `nnmatrix-e2ee-auto-install' says: a prebuilt
;; one, checked against the release's SHA256SUMS, or one built with
;; cargo from this package's own checkout), keeps it running, and stops
;; it when the last session disconnects.  M-x nnmatrix-e2ee-install gets
;; the binary ahead of time.
;;
;; Then join your encrypted identity with M-x nnmatrix-e2ee-bootstrap
;; (asks for the recovery key) and, optionally, verify the device with
;; M-x nnmatrix-e2ee-verify.  M-x nnmatrix-e2ee-check tells what, if
;; anything, is wrong; M-x nnmatrix-e2ee-log shows the proxy's log.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'plz)
(require 'subr-x)

(require 'nnmatrix-api)

(declare-function compilation-start "compile"
                  (command &optional mode name-function highlight-regexp continue))

;;;; Customization

(defgroup nnmatrix-e2ee nil
  "End-to-end encryption for nnmatrix.el, through the nnmatrix-e2ee proxy."
  :group 'nnmatrix
  :link '(url-link "https://github.com/bhwdev/nnmatrix")
  :prefix "nnmatrix-e2ee-")

(defconst nnmatrix-e2ee-binary-version "0.2.1"
  "The version of the nnmatrix-e2ee proxy this package is made for.
A binary at least this new is accepted; `nnmatrix-e2ee-install' gets
exactly this one.")

(defcustom nnmatrix-e2ee-program nil
  "The nnmatrix-e2ee executable to run, or nil to find one.
When nil, the \"nnmatrix-e2ee\" in the directories of variable
`exec-path' is used if it is at least version
`nnmatrix-e2ee-binary-version', else the one
`nnmatrix-e2ee-install' keeps under `nnmatrix-e2ee-binary-directory'.
A program set here has to be new enough as well."
  :type '(choice (const :tag "Find it" nil) file))

(defcustom nnmatrix-e2ee-binary-directory (locate-user-emacs-file "nnmatrix-e2ee/")
  "Where `nnmatrix-e2ee-install' puts the binaries it downloads or builds.
Each version gets a directory of its own: VERSION/bin/nnmatrix-e2ee.
Those of older versions are deleted once a proxy of the version
this package needs has started."
  :type 'directory)

(defcustom nnmatrix-e2ee-config-file nil
  "The proxy's config file, or nil for its default.
The default is config.toml in the nnmatrix-e2ee directory under the
user's config directory (usually ~/.config/nnmatrix-e2ee/).  Every
run of the binary is given this file."
  :type '(choice (const :tag "The binary's default" nil) file))

(defcustom nnmatrix-e2ee-auto-install 'ask
  "What `nnmatrix-connect' does when the proxy binary is missing.
`ask': offer to download or build it, like `nnmatrix-e2ee-install'.
t: download it without asking, or build it where no prebuilt
binary exists.
nil: signal an error that points to `nnmatrix-e2ee-install'."
  :type '(choice (const :tag "Ask" ask)
          (const :tag "Install without asking" t)
          (const :tag "Signal an error" nil)))

(defcustom nnmatrix-e2ee-stop-on-disconnect t
  "Whether to stop the proxy when the last session using it disconnects.
Only a proxy this Emacs started is stopped."
  :type 'boolean)

(defcustom nnmatrix-e2ee-startup-timeout 30
  "Seconds to wait for the proxy to start answering.
Start-up includes the config's store_passphrase_command, which
may wait for a passphrase prompt, so leave time for that."
  :type 'number)

(defcustom nnmatrix-e2ee-log-max-lines 5000
  "How many lines of the proxy's output its log buffer keeps."
  :type 'natnum)

(defcustom nnmatrix-e2ee-serve-arguments nil
  "Further arguments to \"nnmatrix-e2ee serve\", like (\"--log-level\" \"debug\").
Set where the proxy listens and keeps its stores in its config
file, not here: this package finds the proxy, and checks that it
is the one it started, by what the config says."
  :type '(repeat string))

(defcustom nnmatrix-e2ee-release-url
  "https://github.com/bhwdev/nnmatrix/releases/download/v%s/"
  "Where `nnmatrix-e2ee-install' downloads prebuilt binaries from.
A format string for the version.  The files nnmatrix-e2ee-TARGET
and SHA256SUMS are fetched from under it."
  :type 'string)

;;;; Variables

(defconst nnmatrix-e2ee--repository "https://github.com/bhwdev/nnmatrix"
  "The source repository, for building with cargo.")

(defconst nnmatrix-e2ee--prebuilt-targets
  '("x86_64-unknown-linux-musl" "aarch64-unknown-linux-musl" "aarch64-apple-darwin")
  "The targets each release has a prebuilt binary for.")

(defconst nnmatrix-e2ee--log-buffer-name "*nnmatrix-e2ee*"
  "The buffer holding the output of the proxy this Emacs runs.")

(defvar nnmatrix-e2ee--process nil
  "The proxy process this Emacs started, if any.")

(defvar nnmatrix-e2ee--adopted nil
  "A proxy found running when this Emacs needed one.
The alist its version route answered: name, version, pid.")

(defvar nnmatrix-e2ee--token-file nil
  "The file the proxy writes its admin token to, as last read from its config.
Only a proxy that can read it proves itself on the version route.")

(defvar nnmatrix-e2ee--stopping nil
  "Non-nil while the proxy this Emacs started is being stopped on purpose.")

(defvar nnmatrix-e2ee--backoff 0
  "The exponent of the delay before the next supervised restart.")

(defvar nnmatrix-e2ee--quick-deaths 0
  "How many times in a row the proxy exited soon after it started.")

(defvar nnmatrix-e2ee--restart-timer nil
  "The timer of a pending supervised restart.")

(defvar nnmatrix-e2ee--ready-timer nil
  "The timer polling a proxy started in the background until it answers.")

(defvar nnmatrix-e2ee--watchdog-timer nil
  "The timer checking that an adopted proxy is still there.")

(defvar nnmatrix-e2ee--backoff-unit 1.0
  "Seconds the delay before a supervised restart doubles from.")

(defconst nnmatrix-e2ee--quick-death-seconds 5
  "An exit this soon after the start counts as failing to start.")

(defconst nnmatrix-e2ee--max-quick-deaths 4
  "Failures to start in a row after which supervision gives up.")

(defconst nnmatrix-e2ee--stable-seconds 60
  "Uptime after which the restart delay starts again from the bottom.")

(defconst nnmatrix-e2ee--max-backoff 60
  "The longest delay before a supervised restart, in backoff units.")

(defconst nnmatrix-e2ee--watchdog-interval 60
  "Seconds between checks on an adopted proxy.")

;;;; Resolution

(defun nnmatrix-e2ee--version-list (version)
  "Return the semantic VERSION as a list for `version-list-<', or nil.
A pre-release (as in 0.19.0-rc.1) comes before its release; build
metadata (+...) is ignored."
  (when (and (stringp version)
             (string-match (rx bos (group (+ digit) (* "." (+ digit)))
                               (? (group "-" (+ (not (in "+")))))
                               (? "+" (* anything)) eos)
                           version))
    (append (version-to-list (match-string 1 version))
            (and (match-beginning 2) '(-1)))))

(defun nnmatrix-e2ee--version< (a b)
  "Whether the semantic version A is older than B; nil if either is none."
  (let ((a (nnmatrix-e2ee--version-list a))
        (b (nnmatrix-e2ee--version-list b)))
    (and a b (version-list-< a b))))

(defun nnmatrix-e2ee--parse-version (output)
  "Return the version in OUTPUT of \"nnmatrix-e2ee --version\", or nil."
  (when (string-match (rx bos (* (in " \t\n")) "nnmatrix-e2ee" (+ (in " \t"))
                          (group (+ (not (in " \t\n"))))
                          (* (in " \t\n")) eos)
                      output)
    (let ((version (match-string 1 output)))
      (and (nnmatrix-e2ee--version-list version) version))))

(defun nnmatrix-e2ee--new-enough-p (version)
  "Whether VERSION is at least `nnmatrix-e2ee-binary-version'."
  (and (nnmatrix-e2ee--version-list version)
       (not (nnmatrix-e2ee--version< version nnmatrix-e2ee-binary-version))))

(defun nnmatrix-e2ee--binary-version (program)
  "Return the version PROGRAM reports, or nil if it reports none."
  (with-temp-buffer
    (when (eq 0 (ignore-errors (call-process program nil t nil "--version")))
      (nnmatrix-e2ee--parse-version (buffer-string)))))

(defun nnmatrix-e2ee--managed-binary (&optional version)
  "Return the path of the binary of VERSION that `nnmatrix-e2ee-install' gets.
VERSION defaults to `nnmatrix-e2ee-binary-version'."
  (expand-file-name (concat (or version nnmatrix-e2ee-binary-version) "/bin/nnmatrix-e2ee")
                    nnmatrix-e2ee-binary-directory))

(defun nnmatrix-e2ee--managed-directory-p (directory)
  "Whether DIRECTORY has nothing but what `nnmatrix-e2ee-install' puts there.
That is bin/nnmatrix-e2ee (or a partial download of it) and the
records of cargo install."
  (let ((bin (expand-file-name "bin" directory)))
    (and (file-directory-p directory)
         (not (file-symlink-p directory))
         (cl-subsetp (directory-files directory nil directory-files-no-dot-files-regexp)
                     '("bin" ".crates.toml" ".crates2.json" ".guix-root")
                     :test #'equal)
         (or (not (file-exists-p bin))
             (and (file-directory-p bin)
                  (not (file-symlink-p bin))
                  (cl-subsetp (directory-files bin nil directory-files-no-dot-files-regexp)
                              '("nnmatrix-e2ee" "nnmatrix-e2ee.part")
                              :test #'equal))))))

(defun nnmatrix-e2ee--old-binary-directories ()
  "Return the directories `nnmatrix-e2ee-install' made for older versions."
  (and (file-directory-p nnmatrix-e2ee-binary-directory)
       (cl-loop for directory in (directory-files nnmatrix-e2ee-binary-directory t (rx bos digit))
                for version = (file-name-nondirectory directory)
                when (and (nnmatrix-e2ee--version< version nnmatrix-e2ee-binary-version)
                          (nnmatrix-e2ee--managed-directory-p directory))
                collect directory)))

(defun nnmatrix-e2ee--locate-binary ()
  "Return the nnmatrix-e2ee executable to run, or nil if there is none.
Signal an error if `nnmatrix-e2ee-program' is set but not usable."
  (if nnmatrix-e2ee-program
      (let* ((program (or (executable-find nnmatrix-e2ee-program)
                          (expand-file-name nnmatrix-e2ee-program)))
             (version (nnmatrix-e2ee--binary-version program)))
        (unless (nnmatrix-e2ee--new-enough-p version)
          (user-error "Nnmatrix-e2ee: `nnmatrix-e2ee-program' %s is %s; this needs version %s or newer"
                      program
                      (if version (concat "version " version) "no working nnmatrix-e2ee")
                      nnmatrix-e2ee-binary-version))
        program)
    (or (when-let* ((found (executable-find "nnmatrix-e2ee")))
          (and (nnmatrix-e2ee--new-enough-p (nnmatrix-e2ee--binary-version found))
               found))
        (let ((managed (nnmatrix-e2ee--managed-binary)))
          (and (file-executable-p managed) managed)))))

(defun nnmatrix-e2ee--program ()
  "Return the nnmatrix-e2ee executable to run, or signal that there is none."
  (or (nnmatrix-e2ee--locate-binary)
      (user-error "Nnmatrix-e2ee: no nnmatrix-e2ee %s or newer; M-x nnmatrix-e2ee-install gets one"
                  nnmatrix-e2ee-binary-version)))

(defun nnmatrix-e2ee--target ()
  "Return this system's release target, or nil if none is built for it."
  (let* ((cpu (pcase (car (split-string system-configuration "-"))
                ((or "x86_64" "amd64") "x86_64")
                ((or "aarch64" "arm64") "aarch64")))
         (os (pcase system-type
               ('gnu/linux "unknown-linux-musl")
               ('darwin "apple-darwin")))
         (target (and cpu os (concat cpu "-" os))))
    (car (member target nnmatrix-e2ee--prebuilt-targets))))

;;;; Running the binary

(defun nnmatrix-e2ee--config-args ()
  "Return the arguments that pass `nnmatrix-e2ee-config-file' on."
  (and nnmatrix-e2ee-config-file
       (list "--config" (expand-file-name nnmatrix-e2ee-config-file))))

(defun nnmatrix-e2ee--call (program &rest args)
  "Run PROGRAM with ARGS and nothing on its standard input.
Return its exit status and output as (STATUS . OUTPUT)."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil t nil args)))
      (cons status (buffer-string)))))

(defun nnmatrix-e2ee--json (string)
  "Parse the JSON STRING into alists, or return nil if it is not JSON."
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'symbol)
        (json-null nil)
        (json-false nil))
    (ignore-errors (json-read-from-string string))))

(defun nnmatrix-e2ee--info (&optional program)
  "Return PROGRAM's \"info --json\" report on the config, as an alist.
PROGRAM defaults to the located binary.  This reads the config
only; it runs no store_passphrase_command."
  (pcase-let ((`(,status . ,output)
               (apply #'nnmatrix-e2ee--call (or program (nnmatrix-e2ee--program))
                      "info" "--json" (nnmatrix-e2ee--config-args))))
    (or (and (eq status 0) (nnmatrix-e2ee--json output))
        (error "Nnmatrix-e2ee info failed: %s" (string-trim output)))))

;;;; Installation

(defun nnmatrix-e2ee--fetch (url &optional file)
  "Fetch URL with curl into FILE, or return its contents as a string.
A redirect from an https URL may lead to https only."
  (with-temp-buffer
    (let ((status (apply #'call-process plz-curl-program nil t nil
                         "--fail" "--location" "--silent" "--show-error"
                         (append (and (string-prefix-p "https://" url)
                                      (list "--proto-redir" "=https"))
                                 (and file (list "--output" file))
                                 (list url)))))
      (unless (eq status 0)
        (error "Could not fetch %s: %s" url (string-trim (buffer-string))))
      (unless file
        (buffer-string)))))

(defun nnmatrix-e2ee--expected-sha256 (sums asset)
  "Return the SHA-256 that SUMS, the text of a SHA256SUMS file, gives ASSET."
  (or (cl-loop for line in (split-string sums "\n" t)
               when (and (string-match (rx bos (group (= 64 hex)) (+ blank) (? "*")
                                           (group (+ nonl)) eos)
                                       line)
                         (equal (match-string 2 line) asset))
               return (downcase (match-string 1 line)))
      (error "SHA256SUMS lists no %s" asset)))

(defun nnmatrix-e2ee--verify-sha256 (file expected)
  "Signal an error unless FILE's SHA-256 is EXPECTED."
  (let ((actual (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (secure-hash 'sha256 (current-buffer)))))
    (unless (string= actual expected)
      (error "Checksum mismatch for %s: expected %s, got %s"
             (file-name-nondirectory file) expected actual))))

(defun nnmatrix-e2ee--fetch-sums (base version)
  "Fetch the SHA256SUMS of the release of VERSION, under BASE.
Say plainly when there is no such release (yet)."
  (condition-case err
      (nnmatrix-e2ee--fetch (concat base "SHA256SUMS"))
    (error
     (if (string-match-p (rx "returned error: 404") (error-message-string err))
         (user-error "Nnmatrix-e2ee: nnmatrix-e2ee %s has no release at %s yet; its binaries \
may still be building: try again in a few minutes, or build it with M-x nnmatrix-e2ee-install"
                     version base)
       (signal (car err) (cdr err))))))

(defun nnmatrix-e2ee--download (target version)
  "Download the release binary of VERSION for TARGET; return its path.
It goes where `nnmatrix-e2ee--managed-binary' says, and only once
its checksum matches the release's SHA256SUMS."
  (let* ((base (format nnmatrix-e2ee-release-url version))
         (asset (concat "nnmatrix-e2ee-" target))
         (binary (nnmatrix-e2ee--managed-binary version))
         (part (concat binary ".part"))
         (done nil))
    (unwind-protect
        (let ((expected (nnmatrix-e2ee--expected-sha256
                         (nnmatrix-e2ee--fetch-sums base version) asset)))
          (make-directory (file-name-directory binary) t)
          (message "Nnmatrix-e2ee: downloading %s..." asset)
          (when (file-exists-p part)
            (delete-file part))
          (nnmatrix-e2ee--fetch (concat base asset) part)
          (nnmatrix-e2ee--verify-sha256 part expected)
          (set-file-modes part #o755)
          (rename-file part binary t)
          (unless (equal (nnmatrix-e2ee--binary-version binary) version)
            (delete-file binary)
            (error "The downloaded nnmatrix-e2ee does not run as version %s" version))
          (setq done t)
          (message "Nnmatrix-e2ee: installed %s" binary)
          binary)
      (unless done
        (when (file-exists-p part)
          (delete-file part))))))

(defun nnmatrix-e2ee--cargo ()
  "Return the cargo executable, or nil if there is none."
  (or (executable-find "cargo")
      (let ((cargo (expand-file-name "~/.cargo/bin/cargo")))
        (and (file-executable-p cargo) cargo))
      ;; On Guix, the checkout's wrapper finds a toolchain.
      (when-let* (((executable-find "guix"))
                  (checkout (nnmatrix-e2ee--checkout))
                  (wrapper (expand-file-name "../scripts/cargo" checkout))
                  ((file-executable-p wrapper)))
        wrapper)))

(defun nnmatrix-e2ee--manifest-version (manifest)
  "Return the package version in the Cargo.toml MANIFEST."
  (with-temp-buffer
    (insert-file-contents manifest)
    (when (re-search-forward (rx bol "version" (* blank) "=" (* blank) "\""
                                 (group (+ (not (in "\"")))) "\"")
                             nil t)
      (match-string 1))))

(defun nnmatrix-e2ee--checkout ()
  "Return the proxy's source tree in this package, if it is of this version.
That is the e2ee/ directory of a package installed from Git
\(package-vc, straight, elpaca)."
  (when-let* ((library (locate-library "nnmatrix-e2ee.el"))
              (directory (expand-file-name
                          "e2ee/" (file-name-directory (file-truename library))))
              (manifest (expand-file-name "Cargo.toml" directory)))
    (and (file-readable-p manifest)
         (equal (nnmatrix-e2ee--manifest-version manifest) nnmatrix-e2ee-binary-version)
         directory)))

(defun nnmatrix-e2ee--build-command (cargo)
  "Return the shell command that builds the binary with CARGO."
  (let ((root (expand-file-name nnmatrix-e2ee-binary-version nnmatrix-e2ee-binary-directory))
        (checkout (nnmatrix-e2ee--checkout)))
    (mapconcat #'shell-quote-argument
               ;; For the wrapper: keeps what the binary links to from
               ;; Guix's garbage collector.
               `("env" ,(concat "NNMATRIX_GC_ROOT=" root "/.guix-root")
                 ,cargo "install" "--locked" "--root" ,root
                 ,@(if checkout
                       (list "--path" checkout)
                     (list "--git" nnmatrix-e2ee--repository
                           "--tag" (concat "v" nnmatrix-e2ee-binary-version)
                           ;; The repository's package of that name.
                           "nnmatrix-e2ee")))
               " ")))

(defun nnmatrix-e2ee--build (cargo)
  "Build the binary with CARGO, then continue `nnmatrix-e2ee-install'."
  (require 'compile)
  (let ((buffer (compilation-start (nnmatrix-e2ee--build-command cargo) nil
                                   (lambda (_mode) "*nnmatrix-e2ee build*"))))
    (with-current-buffer buffer
      (add-hook 'compilation-finish-functions #'nnmatrix-e2ee--build-finished nil t))
    (message "Nnmatrix-e2ee: building; the installation continues once that is done")))

(defun nnmatrix-e2ee--build-finished (_buffer outcome)
  "Continue `nnmatrix-e2ee-install' if the build's OUTCOME is success."
  (if (string-prefix-p "finished" outcome)
      ;; Out of the process sentinel: the rest may ask questions.
      (run-at-time 0 nil #'nnmatrix-e2ee-install)
    (message "Nnmatrix-e2ee: the build failed; see the *nnmatrix-e2ee build* buffer")))

(defun nnmatrix-e2ee--older-version ()
  "Return the newest installed nnmatrix-e2ee older than this package needs, or nil.
That is one `nnmatrix-e2ee-install' got, or one on variable `exec-path'."
  (let ((versions (cons (when-let* ((found (executable-find "nnmatrix-e2ee")))
                          (nnmatrix-e2ee--binary-version found))
                        (cl-loop for directory in (nnmatrix-e2ee--old-binary-directories)
                                 for version = (file-name-nondirectory directory)
                                 when (file-executable-p (nnmatrix-e2ee--managed-binary version))
                                 collect version))))
    (car (sort (cl-remove-if-not
                (lambda (version) (nnmatrix-e2ee--version< version nnmatrix-e2ee-binary-version))
                versions)
               (lambda (a b) (nnmatrix-e2ee--version< b a))))))

(defun nnmatrix-e2ee--obtain-question ()
  "Return the question `nnmatrix-e2ee--obtain-binary' asks."
  (let ((older (nnmatrix-e2ee--older-version)))
    (cond ((file-executable-p (nnmatrix-e2ee--managed-binary))
           (format "Get nnmatrix-e2ee %s again?" nnmatrix-e2ee-binary-version))
          (older
           (format "nnmatrix-e2ee.el now needs nnmatrix-e2ee %s (installed: %s).  Get it?"
                   nnmatrix-e2ee-binary-version older))
          (t
           (format "nnmatrix-e2ee %s is not installed.  Get it?" nnmatrix-e2ee-binary-version)))))

(defun nnmatrix-e2ee--obtain-binary (no-ask)
  "Download or build the binary, asking which unless NO-ASK.
Return the binary's path, or `building' while cargo builds it."
  (let* ((target (nnmatrix-e2ee--target))
         (cargo (nnmatrix-e2ee--cargo))
         (choices (append
                   (and target '((?d "download" "Download the release's prebuilt binary")))
                   (and cargo '((?b "build" "Build it with cargo install --locked")))
                   (and (not no-ask) '((?q "quit" "Do neither"))))))
    (unless (or target cargo)
      (user-error "Nnmatrix-e2ee: no prebuilt binary for %s, and no cargo to build one with"
                  system-configuration))
    (pcase (if no-ask
               (car choices)
             (read-multiple-choice (nnmatrix-e2ee--obtain-question) choices))
      (`(?d . ,_) (nnmatrix-e2ee--download target nnmatrix-e2ee-binary-version))
      (`(?b . ,_) (nnmatrix-e2ee--build cargo) 'building)
      (_ (user-error "Nnmatrix-e2ee: nothing installed")))))

(defun nnmatrix-e2ee--delete-superseded-binaries ()
  "Delete the binaries `nnmatrix-e2ee-install' got for older versions.
This package runs none of them, and a proxy of the version it
needs, once started, has marked the store as used by that
version: older ones refuse to start there."
  (when-let* ((old (nnmatrix-e2ee--old-binary-directories)))
    (condition-case err
        (progn
          (dolist (directory old)
            (delete-directory directory t))
          (nnmatrix-e2ee--log-note "deleted the binaries of nnmatrix-e2ee %s"
                                   (mapconcat #'file-name-nondirectory old ", ")))
      (error (nnmatrix-e2ee--log-note "could not delete older binaries: %s"
                                      (error-message-string err))))))

;;;; Configuration

(defun nnmatrix-e2ee--read-user-id ()
  "Read a Matrix user ID, offering the one nnmatrix knows."
  (let ((default (or (car (car nnmatrix-sessions))
                     (car nnmatrix-user-id-history))))
    (read-string (format-prompt "Matrix user ID" default)
                 nil 'nnmatrix-user-id-history default)))

(defun nnmatrix-e2ee--setup (program user-id force)
  "Run PROGRAM's setup for USER-ID, replacing the config if FORCE."
  (message "Nnmatrix-e2ee: setting up for %s..." user-id)
  (pcase-let ((`(,status . ,output)
               (apply #'nnmatrix-e2ee--call program "setup" "--user-id" user-id
                      (append (and force '("--force")) (nnmatrix-e2ee--config-args)))))
    (unless (eq status 0)
      (with-current-buffer (get-buffer-create "*nnmatrix-e2ee setup*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert output))
        (special-mode)
        (display-buffer (current-buffer)))
      (user-error "Nnmatrix-e2ee: setup failed: %s"
                  (car (last (split-string (string-trim output) "\n")))))))

;;;; Supervision

(defvar-local nnmatrix-e2ee--log-lines 0
  "Roughly how many lines the log buffer holds.")

(defun nnmatrix-e2ee--log-buffer ()
  "Return the log buffer, making it if need be.
The proxy process has no buffer: killing this one only discards
the log."
  (or (get-buffer nnmatrix-e2ee--log-buffer-name)
      (with-current-buffer (get-buffer-create nnmatrix-e2ee--log-buffer-name)
        (special-mode)
        (current-buffer))))

(defun nnmatrix-e2ee--log-insert (text)
  "Append TEXT to the log buffer, following it where point was at the end."
  (let ((buffer (nnmatrix-e2ee--log-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (at-end (= (point) (point-max)))
            (windows (cl-remove-if-not (lambda (window)
                                         (= (window-point window) (point-max)))
                                       (get-buffer-window-list buffer nil t))))
        (save-excursion
          (goto-char (point-max))
          (insert text)
          (cl-incf nnmatrix-e2ee--log-lines (cl-count ?\n text))
          ;; Trim in batches, not at every line.
          (when (> nnmatrix-e2ee--log-lines (* 1.1 nnmatrix-e2ee-log-max-lines))
            (forward-line (- nnmatrix-e2ee-log-max-lines))
            (delete-region (point-min) (line-beginning-position))
            (setq nnmatrix-e2ee--log-lines nnmatrix-e2ee-log-max-lines)))
        (when at-end
          (goto-char (point-max)))
        (dolist (window windows)
          (set-window-point window (point-max)))))))

(defun nnmatrix-e2ee--log-note (format-string &rest args)
  "Note in the log buffer what this package did: FORMAT-STRING with ARGS."
  (nnmatrix-e2ee--log-insert (format "[nnmatrix-e2ee.el %s] %s\n"
                                     (format-time-string "%F %T")
                                     (apply #'format format-string args))))

(defun nnmatrix-e2ee--log-tail (&optional lines)
  "Return the last LINES (default 10) lines of the log buffer."
  (if-let* ((buffer (get-buffer nnmatrix-e2ee--log-buffer-name)))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (skip-chars-backward "\n")
          (forward-line (- 1 (or lines 10)))
          (string-trim-right
           (buffer-substring-no-properties (line-beginning-position) (point-max)))))
    ""))

(defun nnmatrix-e2ee--filter (_process output)
  "Append a proxy process's OUTPUT to the log buffer."
  (nnmatrix-e2ee--log-insert output))

(defun nnmatrix-e2ee--spawn (program version supervised)
  "Start PROGRAM, of VERSION, as the proxy; return the process.
SUPERVISED means restart it when it dies; otherwise that only
starts once it has answered."
  (let* ((command `(,program "serve" "--exit-on-stdin-close"
                    ,@(nnmatrix-e2ee--config-args) ,@nnmatrix-e2ee-serve-arguments))
         ;; Standard input is a pipe nobody writes to: when Emacs ends,
         ;; however it ends, the proxy sees end of file and exits.
         (process (make-process :name "nnmatrix-e2ee" :buffer nil :command command
                                :connection-type 'pipe :noquery t
                                :coding 'utf-8-unix
                                :filter #'nnmatrix-e2ee--filter
                                :sentinel #'nnmatrix-e2ee--sentinel)))
    (process-put process 'started (float-time))
    (process-put process 'version version)
    (process-put process 'supervised supervised)
    (setq nnmatrix-e2ee--process process
          nnmatrix-e2ee--stopping nil
          nnmatrix-e2ee--adopted nil)
    (nnmatrix-e2ee--cancel-watchdog)
    (nnmatrix-e2ee--log-note "started %s (pid %d)"
                             (mapconcat #'shell-quote-argument command " ")
                             (process-id process))
    process))

(defun nnmatrix-e2ee--sentinel (process event)
  "Handle PROCESS's EVENT: restart the proxy if it died unexpectedly."
  (unless (process-live-p process)
    (nnmatrix-e2ee--log-note "proxy (pid %d) %s" (process-id process) (string-trim event))
    (when (eq process nnmatrix-e2ee--process)
      (setq nnmatrix-e2ee--process nil)
      (nnmatrix-e2ee--cancel-ready-timer)
      (cond (nnmatrix-e2ee--stopping
             (setq nnmatrix-e2ee--stopping nil)
             (message "Nnmatrix-e2ee: the proxy stopped"))
            ((process-get process 'supervised)
             (nnmatrix-e2ee--schedule-restart process))))))

(defun nnmatrix-e2ee--schedule-restart (process)
  "Restart the proxy after PROCESS died, backing off, or give up."
  (let ((uptime (- (float-time) (process-get process 'started))))
    (if (< uptime nnmatrix-e2ee--quick-death-seconds)
        (cl-incf nnmatrix-e2ee--quick-deaths)
      (setq nnmatrix-e2ee--quick-deaths 0))
    (when (>= uptime nnmatrix-e2ee--stable-seconds)
      (setq nnmatrix-e2ee--backoff 0))
    (if (>= nnmatrix-e2ee--quick-deaths nnmatrix-e2ee--max-quick-deaths)
        (nnmatrix-e2ee--give-up)
      (let ((delay (* nnmatrix-e2ee--backoff-unit
                      (min nnmatrix-e2ee--max-backoff (expt 2 nnmatrix-e2ee--backoff)))))
        (cl-incf nnmatrix-e2ee--backoff)
        (nnmatrix-e2ee--log-note "restarting in %s s" delay)
        (setq nnmatrix-e2ee--restart-timer
              (run-at-time delay nil #'nnmatrix-e2ee--restart-supervised))))))

(defun nnmatrix-e2ee--give-up ()
  "Stop restarting the proxy and say why it fails."
  (let* ((tail (nnmatrix-e2ee--log-tail 8))
         (newer (and (string-match (rx "install ≥ " (group (+ (in digit ".")))) tail)
                     (match-string 1 tail))))
    (setq nnmatrix-e2ee--quick-deaths 0
          nnmatrix-e2ee--backoff 0)
    (nnmatrix-e2ee--log-note "gave up restarting")
    (display-warning
     'nnmatrix-e2ee
     (concat (format "The proxy failed to start %d times in a row; gave up."
                     nnmatrix-e2ee--max-quick-deaths)
             (and newer
                  (format "  Its store was last used by nnmatrix-e2ee %s: \
update this package, then C-u M-x nnmatrix-e2ee-install for version %s or newer."
                          newer newer))
             "  Last lines of its log (M-x nnmatrix-e2ee-log):\n\n"
             tail)
     :error)))

(defun nnmatrix-e2ee--restart-supervised ()
  "Restart the proxy in the background, unless one is running."
  (setq nnmatrix-e2ee--restart-timer nil)
  (unless (process-live-p nnmatrix-e2ee--process)
    (condition-case err
        (nnmatrix-e2ee--start-async)
      (error
       (nnmatrix-e2ee--log-note "could not restart: %s" (error-message-string err))
       (display-warning 'nnmatrix-e2ee
                        (format "Could not restart the proxy: %s"
                                (error-message-string err))
                        :error)))))

(defun nnmatrix-e2ee--start-async ()
  "Start a supervised proxy.
Nnmatrix's syncs, retrying meanwhile, resume once it answers."
  (let* ((program (nnmatrix-e2ee--program))
         (info (nnmatrix-e2ee--info program))
         (url (alist-get 'url info))
         (process (nnmatrix-e2ee--spawn program (alist-get 'version info) t)))
    (setq nnmatrix-e2ee--url url
          nnmatrix-e2ee--token-file (alist-get 'admin_token_file info))
    (nnmatrix-e2ee--when-ready process url #'ignore)))

(defun nnmatrix-e2ee--nonce ()
  "Return 32 hex digits nobody else can guess."
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (and (file-readable-p "/dev/urandom")
                      (eq 0 (ignore-errors
                              (call-process "head" "/dev/urandom" t nil "-c" "16")))
                      (buffer-string)))))
    (if (= (length bytes) 16)
        (mapconcat (lambda (byte) (format "%02x" byte)) bytes "")
      ;; Emacs seeds `random' from the system's entropy when it starts.
      (substring (secure-hash 'sha256 (format "%S %S %S %S" (random) (random)
                                              (current-time) (emacs-pid)))
                 0 32))))

(defun nnmatrix-e2ee--hmac-sha256 (key message)
  "Return the HMAC-SHA256 (RFC 2104) of MESSAGE under KEY, in hex.
KEY and MESSAGE are strings of bytes: unibyte, or ASCII."
  (let* ((key (if (> (length key) 64) (secure-hash 'sha256 key nil nil t) key))
         (key (concat key (make-string (- 64 (length key)) 0)))
         (pad (lambda (byte)
                (apply #'unibyte-string (mapcar (lambda (c) (logxor c byte)) key)))))
    (secure-hash 'sha256
                 (concat (funcall pad #x5c)
                         (secure-hash 'sha256 (concat (funcall pad #x36) message)
                                      nil nil t)))))

(defun nnmatrix-e2ee--admin-token ()
  "Return the admin token the proxy wrote to `nnmatrix-e2ee--token-file', or nil."
  (when (and nnmatrix-e2ee--token-file (file-readable-p nnmatrix-e2ee--token-file))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally nnmatrix-e2ee--token-file)
      (string-trim (buffer-string)))))

(defun nnmatrix-e2ee--proof-valid-p (url nonce proof)
  "Whether PROOF is what the proxy at URL owes for NONCE.
That is the HMAC-SHA256, under the admin token in
`nnmatrix-e2ee--token-file', of the address it is reached at and
NONCE: what the proxy using this config's store directory, and
listening at URL itself, can compute and nothing else can."
  (let ((token (nnmatrix-e2ee--admin-token))
        (address (string-remove-suffix "/" (string-remove-prefix "http://" url))))
    (and (stringp proof) token (not (string-empty-p token))
         (string= proof (nnmatrix-e2ee--hmac-sha256
                         token (encode-coding-string
                                (format "nnmatrix-e2ee version %s %s" address nonce)
                                'utf-8))))))

(defun nnmatrix-e2ee--probe (url &optional timeout)
  "Ask what listens at URL, waiting at most TIMEOUT seconds (default 2).
Return (proxy . ALIST) for the nnmatrix-e2ee proxy of this config,
ALIST being its answer on the version route; `nothing' when
nothing answers; or \(other . DESCRIPTION) for anything else.

The proxy of this config is one that proves it can read the token
file in the config's store directory, which only its owner can:
anything else on the port, an nnmatrix-e2ee of another user or
config included, is something else.  It would see nnmatrix's
password and access tokens.

Nothing answers when the connection is refused, or when it times
out: with WSL2's mirrored networking, connecting to a loopback
port nobody listens on hangs instead of failing.  Something that
accepts connections and never answers counts as nothing too; a
proxy started on its port then fails, and says why."
  (let ((timeout (or timeout 2))
        (nonce (nnmatrix-e2ee--nonce)))
    (condition-case err
        (let* ((response (plz 'get (concat url "/_nnmatrix/version?nonce=" nonce)
                           :as 'response :then 'sync
                           ;; Loopback: a listener accepts at once.
                           :connect-timeout (min timeout 0.5) :timeout timeout))
               (body (nnmatrix-e2ee--json (plz-response-body response))))
          (cond ((not (equal (alist-get 'name body) "nnmatrix-e2ee"))
                 (cons 'other (format "it answers HTTP %s" (plz-response-status response))))
                ((nnmatrix-e2ee--proof-valid-p url nonce (alist-get 'proof body))
                 (cons 'proxy body))
                (t
                 (cons 'other
                       (format "an nnmatrix-e2ee %s (pid %s) that cannot show it is yours: \
an older one, one started with another config or by another user, or an \
impostor; stop it" (alist-get 'version body) (alist-get 'pid body))))))
      (plz-error
       (let* ((data (nth 2 err))
              (data (and (plz-error-p data) data))
              (response (and data (plz-error-response data)))
              (body (and response (plz-response-body response))))
         (pcase (and data (plz-error-curl-error data))
           (`(,(or 7 28) . ,_) 'nothing)
           (`(,code . ,message) (cons 'other (format "curl error %s: %s" code message)))
           (_ (cons 'other
                    (if (and body (string-search "unknown admin route" body))
                        "an nnmatrix-e2ee older than 0.18 runs there; stop it first"
                      (format "it answers HTTP %s"
                              (and response (plz-response-status response))))))))))))

(defun nnmatrix-e2ee--answering-p (process url)
  "Whether PROCESS is the proxy answering at URL."
  (pcase (nnmatrix-e2ee--probe url 1)
    (`(proxy . ,body) (eql (alist-get 'pid body) (process-id process)))))

(defun nnmatrix-e2ee--mark-ready (process)
  "Note that PROCESS answers, and supervise it from now on.
A proxy of the version this package needs makes the binaries of
older ones useless: delete them."
  (process-put process 'ready t)
  (process-put process 'supervised t)
  (nnmatrix-e2ee--log-note "answering on %s" nnmatrix-e2ee--url)
  (when (nnmatrix-e2ee--new-enough-p (process-get process 'version))
    (nnmatrix-e2ee--delete-superseded-binaries)))

(defun nnmatrix-e2ee--drain (process)
  "Read what PROCESS has still written."
  (while (accept-process-output process 0.05)))

(defun nnmatrix-e2ee--startup-failed (what)
  "Signal that the proxy did not start, WHAT happened and its last words."
  (when-let* ((buffer (get-buffer nnmatrix-e2ee--log-buffer-name)))
    (display-buffer buffer))
  (user-error "Nnmatrix-e2ee: %s:\n%s" what (nnmatrix-e2ee--log-tail 5)))

(defun nnmatrix-e2ee--wait-ready (process url)
  "Wait until PROCESS answers at URL, for `nnmatrix-e2ee-startup-timeout' at most."
  (let ((deadline (+ (float-time) nnmatrix-e2ee-startup-timeout)))
    (while (not (nnmatrix-e2ee--answering-p process url))
      (unless (process-live-p process)
        (nnmatrix-e2ee--drain process)
        (nnmatrix-e2ee--startup-failed "the proxy exited at start-up"))
      (when (> (float-time) deadline)
        (nnmatrix-e2ee--startup-failed
         (format "the proxy did not answer within %s seconds" nnmatrix-e2ee-startup-timeout)))
      (accept-process-output process 0.2))
    (nnmatrix-e2ee--mark-ready process)))

(defun nnmatrix-e2ee--when-ready (process url callback)
  "Call CALLBACK once PROCESS answers at URL, polling in the background."
  (nnmatrix-e2ee--cancel-ready-timer)
  (let ((deadline (+ (float-time) nnmatrix-e2ee-startup-timeout)))
    (cl-labels ((check ()
                  (setq nnmatrix-e2ee--ready-timer nil)
                  (cond ((not (process-live-p process)))
                        ((nnmatrix-e2ee--answering-p process url)
                         (nnmatrix-e2ee--mark-ready process)
                         (funcall callback))
                        ((> (float-time) deadline)
                         (display-warning
                          'nnmatrix-e2ee
                          (format "The proxy did not answer within %s seconds; see M-x nnmatrix-e2ee-log"
                                  nnmatrix-e2ee-startup-timeout)))
                        (t (setq nnmatrix-e2ee--ready-timer (run-at-time 0.2 nil #'check))))))
      (setq nnmatrix-e2ee--ready-timer (run-at-time 0.2 nil #'check)))))

(defun nnmatrix-e2ee--spawn-and-wait (program version url)
  "Start PROGRAM, of VERSION, and wait until it answers at URL."
  (setq nnmatrix-e2ee--quick-deaths 0
        nnmatrix-e2ee--backoff 0)
  (message "Nnmatrix-e2ee: starting the proxy...")
  (nnmatrix-e2ee--wait-ready (nnmatrix-e2ee--spawn program version nil) url)
  (message "Nnmatrix-e2ee: the proxy answers on %s" url))

(defun nnmatrix-e2ee--wait-gone (url)
  "Wait until nothing listens at URL any more."
  (let ((deadline (+ (float-time) 10)))
    (while (not (eq (nnmatrix-e2ee--probe url 1) 'nothing))
      (when (> (float-time) deadline)
        (user-error "Nnmatrix-e2ee: the proxy at %s did not stop within 10 seconds" url))
      (accept-process-output nil 0.2))))

(defun nnmatrix-e2ee--adopt (body program version url)
  "Use the proxy that answered BODY at URL, unless it is too old.
An old one is replaced by PROGRAM, of VERSION, if the user agrees."
  (let ((their-version (alist-get 'version body))
        (pid (alist-get 'pid body)))
    (if (and (not (nnmatrix-e2ee--new-enough-p their-version))
             (yes-or-no-p
              (format "The proxy at %s (pid %s) is nnmatrix-e2ee %s, older than %s.  Replace it? "
                      url pid their-version nnmatrix-e2ee-binary-version)))
        (progn
          (signal-process pid 'SIGTERM)
          (nnmatrix-e2ee--wait-gone url)
          (nnmatrix-e2ee--spawn-and-wait program version url))
      (setq nnmatrix-e2ee--adopted body)
      (nnmatrix-e2ee--start-watchdog))))

(defun nnmatrix-e2ee--ensure ()
  "Make sure a proxy is running and answering; return its URL.
Use the one this Emacs started, else one that is already running,
else start one."
  (let* ((program (nnmatrix-e2ee--program))
         (info (nnmatrix-e2ee--info program))
         (url (alist-get 'url info))
         (version (alist-get 'version info)))
    (setq nnmatrix-e2ee--url url
          nnmatrix-e2ee--token-file (alist-get 'admin_token_file info))
    ;; A restart about to happen in the background happens here instead.
    (when (timerp nnmatrix-e2ee--restart-timer)
      (cancel-timer nnmatrix-e2ee--restart-timer)
      (setq nnmatrix-e2ee--restart-timer nil))
    (cond
     ((process-live-p nnmatrix-e2ee--process)
      (cond ((not (nnmatrix-e2ee--new-enough-p (process-get nnmatrix-e2ee--process 'version)))
             (message "Nnmatrix-e2ee: restarting the proxy, which is older than %s"
                      nnmatrix-e2ee-binary-version)
             (nnmatrix-e2ee--stop-and-wait)
             (nnmatrix-e2ee--spawn-and-wait program version url))
            ((not (process-get nnmatrix-e2ee--process 'ready))
             (nnmatrix-e2ee--wait-ready nnmatrix-e2ee--process url))))
     (t
      (pcase (nnmatrix-e2ee--probe url)
        (`(proxy . ,body) (nnmatrix-e2ee--adopt body program version url))
        ('nothing
         ;; Timers run while the probe waits; one may have started a proxy.
         (if (process-live-p nnmatrix-e2ee--process)
             (nnmatrix-e2ee--wait-ready nnmatrix-e2ee--process url)
           (nnmatrix-e2ee--spawn-and-wait program version url)))
        (`(other . ,what)
         (user-error "Nnmatrix-e2ee: %s is in use by something else (%s)" url what)))))
    url))

(defun nnmatrix-e2ee--cancel-ready-timer ()
  "Stop waiting for a proxy started in the background."
  (when (timerp nnmatrix-e2ee--ready-timer)
    (cancel-timer nnmatrix-e2ee--ready-timer))
  (setq nnmatrix-e2ee--ready-timer nil))

(defun nnmatrix-e2ee--start-watchdog ()
  "Check on the adopted proxy from time to time."
  (unless (timerp nnmatrix-e2ee--watchdog-timer)
    (setq nnmatrix-e2ee--watchdog-timer
          (run-at-time nnmatrix-e2ee--watchdog-interval nnmatrix-e2ee--watchdog-interval
                       #'nnmatrix-e2ee--watchdog))))

(defun nnmatrix-e2ee--cancel-watchdog ()
  "Stop checking on an adopted proxy."
  (when (timerp nnmatrix-e2ee--watchdog-timer)
    (cancel-timer nnmatrix-e2ee--watchdog-timer))
  (setq nnmatrix-e2ee--watchdog-timer nil))

(defun nnmatrix-e2ee--cancel-timers ()
  "Cancel every pending restart, wait and check."
  (when (timerp nnmatrix-e2ee--restart-timer)
    (cancel-timer nnmatrix-e2ee--restart-timer))
  (setq nnmatrix-e2ee--restart-timer nil)
  (nnmatrix-e2ee--cancel-ready-timer)
  (nnmatrix-e2ee--cancel-watchdog))

(defun nnmatrix-e2ee--watchdog ()
  "Replace an adopted proxy that has gone, while nnmatrix needs one."
  (when (and nnmatrix-e2ee--adopted nnmatrix-e2ee--url)
    (pcase (nnmatrix-e2ee--probe nnmatrix-e2ee--url)
      ('nothing
       (setq nnmatrix-e2ee--adopted nil)
       (nnmatrix-e2ee--cancel-watchdog)
       (when (nnmatrix-e2ee--sessions)
         (nnmatrix-e2ee--log-note "the proxy found running is gone; starting one")
         (condition-case err
             (nnmatrix-e2ee--start-async)
           (error (display-warning 'nnmatrix-e2ee
                                   (format "Could not start the proxy: %s"
                                           (error-message-string err))
                                   :error)))))
      (`(proxy . ,body) (setq nnmatrix-e2ee--adopted body)))))

(defun nnmatrix-e2ee--stop-and-wait ()
  "Stop the proxy this Emacs started, and wait until it has exited."
  (let ((process nnmatrix-e2ee--process)
        (deadline (+ (float-time) 10)))
    (nnmatrix-e2ee-stop)
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.1))
    (when (process-live-p process)
      (user-error "Nnmatrix-e2ee: the proxy did not stop within 10 seconds"))))

;;;; nnmatrix integration

(defun nnmatrix-e2ee--sessions ()
  "Return nnmatrix's connected sessions, all of which use the proxy."
  (cl-loop for (_ . session) in nnmatrix-sessions
           when (nnmatrix-session-connected-p session) collect session))

(defun nnmatrix-e2ee--prepare ()
  "Get the proxy running and answering; return its URL.
Get the binary first if need be, as `nnmatrix-e2ee-auto-install' says."
  (unless (nnmatrix-e2ee--locate-binary)
    (pcase nnmatrix-e2ee-auto-install
      ('nil (user-error "Nnmatrix-e2ee: the proxy is not installed; \
M-x nnmatrix-e2ee-install installs it"))
      (mode (unless (stringp (nnmatrix-e2ee--obtain-binary (eq mode t)))
              (user-error "Nnmatrix-e2ee: building the proxy; \
connect again once that is done")))))
  (nnmatrix-e2ee--ensure))

(defun nnmatrix-e2ee--admin-request (method path &optional data)
  "Make a METHOD request to the proxy's admin API at PATH, with JSON DATA.
Return the parsed JSON response, or signal an error."
  (let ((token (or (nnmatrix-e2ee--admin-token)
                   (user-error "Nnmatrix-e2ee: cannot read the proxy's admin token (%s)"
                               nnmatrix-e2ee--token-file))))
    (condition-case err
        (nnmatrix-e2ee--json
         (plz method (concat nnmatrix-e2ee--url "/_nnmatrix/" path)
           :headers `(("Authorization" . ,(concat "Bearer " token))
                      ("Content-Type" . "application/json"))
           :body (and data (json-encode data))
           :as 'string :connect-timeout 5 :timeout 30 :noquery t))
      (plz-error
       (let* ((response (plz-error-response (caddr err)))
              (body (and response (nnmatrix-e2ee--json (plz-response-body response)))))
         (user-error "Nnmatrix-e2ee: %s %s failed: %s" method path
                     (or (alist-get 'error body)
                         (and response (plz-response-status response))
                         (plz-error-message (caddr err)))))))))

(defun nnmatrix-e2ee--allow-homeserver (homeserver)
  "Have the proxy serve requests for HOMESERVER, a base URL."
  (nnmatrix-e2ee--admin-request 'post "homeservers" `((homeserver . ,homeserver))))

(defun nnmatrix-e2ee-prepare-session (session)
  "Get the proxy ready for SESSION's requests.
Start it if need be (getting the binary first, as
`nnmatrix-e2ee-auto-install' says), and have it serve SESSION's
homeserver."
  (nnmatrix-e2ee--prepare)
  (nnmatrix-e2ee--allow-homeserver
   (nnmatrix-session-homeserver session)))

(defun nnmatrix-e2ee--on-disconnect ()
  "Stop the proxy when no session needs it, per `nnmatrix-e2ee-stop-on-disconnect'."
  (unless (nnmatrix-e2ee--sessions)
    ;; One found running is not this Emacs's to stop, or to watch now.
    (nnmatrix-e2ee--cancel-watchdog)
    (setq nnmatrix-e2ee--adopted nil)
    (when (and nnmatrix-e2ee-stop-on-disconnect
               (process-live-p nnmatrix-e2ee--process))
      (nnmatrix-e2ee-stop))))

;;;; Commands

;;;###autoload
(defun nnmatrix-e2ee-install (&optional force)
  "Get the nnmatrix-e2ee proxy binary.
Download or build it if there is none (with prefix argument
FORCE, even if there is).  `nnmatrix-connect' does so too, when
needed, as `nnmatrix-e2ee-auto-install' says.  Safe to run again."
  (interactive "P")
  (when (stringp (or (and (not force) (nnmatrix-e2ee--locate-binary))
                     (nnmatrix-e2ee--obtain-binary nil)))
    (message "Nnmatrix-e2ee: ready; M-x nnmatrix-connect starts the proxy")))

;;;###autoload
(defun nnmatrix-e2ee-setup (user-id)
  "Write the proxy's config afresh, for the account USER-ID.
The homeserver is found from the user ID and written as the
proxy's default one, for clients that do not name one; an
existing config is replaced.  Nnmatrix does not need a config."
  (interactive (list (nnmatrix-e2ee--read-user-id)))
  (nnmatrix-e2ee--setup (nnmatrix-e2ee--program) user-id t)
  (message "Nnmatrix-e2ee: wrote the config for %s" user-id)
  (when (and (process-live-p nnmatrix-e2ee--process)
             (y-or-n-p "Restart the proxy with the new config? "))
    (nnmatrix-e2ee-restart)))

(defun nnmatrix-e2ee-start ()
  "Start the proxy, unless one is running already."
  (interactive)
  (message "Nnmatrix-e2ee: the proxy answers on %s" (nnmatrix-e2ee--ensure)))

(defun nnmatrix-e2ee-stop ()
  "Stop the proxy.
It finishes the requests in flight first, for three seconds at
most.  A proxy this Emacs did not start is stopped only when
called interactively, after asking."
  (interactive)
  (nnmatrix-e2ee--cancel-timers)
  (cond
   ((process-live-p nnmatrix-e2ee--process)
    (setq nnmatrix-e2ee--stopping t)
    (signal-process nnmatrix-e2ee--process 'SIGTERM)
    (message "Nnmatrix-e2ee: stopping the proxy"))
   (nnmatrix-e2ee--adopted
    (let ((pid (alist-get 'pid nnmatrix-e2ee--adopted)))
      (when (and (called-interactively-p 'interactive)
                 (yes-or-no-p (format "The proxy (pid %s) was started outside this Emacs.  \
Stop it anyway? " pid)))
        (signal-process pid 'SIGTERM)
        (setq nnmatrix-e2ee--adopted nil))))
   ((called-interactively-p 'interactive)
    (message "Nnmatrix-e2ee: no proxy runs here"))))

(defun nnmatrix-e2ee-restart ()
  "Restart the proxy.  Nnmatrix's syncs resume through it by themselves."
  (interactive)
  (cond ((process-live-p nnmatrix-e2ee--process)
         (nnmatrix-e2ee--stop-and-wait))
        (nnmatrix-e2ee--adopted
         (signal-process (alist-get 'pid nnmatrix-e2ee--adopted) 'SIGTERM)
         (setq nnmatrix-e2ee--adopted nil)
         (nnmatrix-e2ee--cancel-watchdog)
         (nnmatrix-e2ee--wait-gone nnmatrix-e2ee--url)))
  (nnmatrix-e2ee--ensure))

(defun nnmatrix-e2ee-delete-old-binaries ()
  "Delete the binaries `nnmatrix-e2ee-install' got for older versions.
Starting a proxy of the version this package needs does so too."
  (interactive)
  (let ((old (nnmatrix-e2ee--old-binary-directories)))
    (cond ((null old)
           (message "Nnmatrix-e2ee: no old binaries"))
          ((yes-or-no-p (format "Delete nnmatrix-e2ee %s? "
                                (mapconcat #'file-name-nondirectory old ", ")))
           (dolist (directory old)
             (delete-directory directory t))
           (message "Nnmatrix-e2ee: deleted %d old version(s)" (length old))))))

;;;; ctl

(defun nnmatrix-e2ee--ctl-args (args)
  "Return the command line arguments for \"nnmatrix-e2ee ctl ARGS\"."
  `("ctl" ,@(nnmatrix-e2ee--config-args) ,@args))

(defun nnmatrix-e2ee--ctl-async (args callback &optional input)
  "Run \"nnmatrix-e2ee ctl ARGS\" and call CALLBACK with its exit status and output.
Write INPUT, if any, to its standard input, then close it.  Never
wait for ctl: it has no timeout of its own."
  (let* ((buffer (generate-new-buffer " *nnmatrix-e2ee ctl*" t))
         (process (make-process
                   :name "nnmatrix-e2ee-ctl" :buffer buffer
                   :command (cons (nnmatrix-e2ee--program) (nnmatrix-e2ee--ctl-args args))
                   :connection-type 'pipe :noquery t :coding 'utf-8-unix
                   :sentinel (lambda (process _event)
                               (unless (process-live-p process)
                                 (let ((output (with-current-buffer buffer
                                                 (buffer-string))))
                                   (kill-buffer buffer)
                                   (funcall callback (process-exit-status process)
                                            output)))))))
    (when input
      (process-send-string process input))
    (process-send-eof process)
    process))

(define-derived-mode nnmatrix-e2ee-output-mode special-mode "nnmatrix-e2ee"
  "Major mode for what an nnmatrix-e2ee command printed.
\\<nnmatrix-e2ee-output-mode-map>\\[revert-buffer] runs the command again."
  (setq-local revert-buffer-function #'nnmatrix-e2ee--rerun))

(defvar-local nnmatrix-e2ee--output-args nil
  "The ctl arguments whose output this buffer shows.")

(defun nnmatrix-e2ee--rerun (&rest _)
  "Run again the ctl command whose output is in this buffer."
  (nnmatrix-e2ee--ctl-to-buffer nnmatrix-e2ee--output-args (buffer-name)))

(defun nnmatrix-e2ee--ctl-to-buffer (args buffer-name &optional input)
  "Run \"nnmatrix-e2ee ctl ARGS\" with INPUT and show its output in BUFFER-NAME."
  (message "Nnmatrix-e2ee: running ctl %s..." (car args))
  (nnmatrix-e2ee--ctl-async
   args
   (lambda (status output)
     (with-current-buffer (get-buffer-create buffer-name)
       (let ((inhibit-read-only t))
         (erase-buffer)
         (nnmatrix-e2ee-output-mode)
         (setq nnmatrix-e2ee--output-args args)
         (insert output)
         (goto-char (point-min)))
       (display-buffer (current-buffer))
       (message "Nnmatrix-e2ee: ctl %s %s" (car args)
                (if (eq status 0) "done" (format "exited with status %s" status)))))
   input))

(defun nnmatrix-e2ee--read-session-user-id ()
  "Return the user ID of the session to act on, or nil if there is one only."
  (let ((user-ids (mapcar #'nnmatrix-session-user-id (nnmatrix-e2ee--sessions))))
    (if (cdr user-ids)
        (completing-read "Session: " user-ids nil t)
      (car user-ids))))

(defun nnmatrix-e2ee--user-id-args (user-id)
  "Return the ctl arguments that pick USER-ID's session."
  (and user-id (list "--user-id" user-id)))

(defun nnmatrix-e2ee-status ()
  "Show the proxy's sessions, their cross-signing and key backup."
  (interactive)
  (nnmatrix-e2ee--ctl-to-buffer '("status") "*nnmatrix-e2ee status*"))

(defun nnmatrix-e2ee-check ()
  "Check everything from the homeserver to nnmatrix's syncing, with remedies."
  (interactive)
  (nnmatrix-e2ee--ctl-to-buffer '("debug" "check") "*nnmatrix-e2ee check*"))

(defun nnmatrix-e2ee-log ()
  "Show the proxy's log.
That is the output of the proxy this Emacs runs or ran, or else,
for one started elsewhere, the lines that proxy keeps in memory."
  (interactive)
  (let ((buffer (get-buffer nnmatrix-e2ee--log-buffer-name)))
    (if (and buffer (or (process-live-p nnmatrix-e2ee--process)
                        (not nnmatrix-e2ee--adopted)))
        (pop-to-buffer buffer)
      (nnmatrix-e2ee--ctl-to-buffer '("debug" "logs") "*nnmatrix-e2ee logs*"))))

(defun nnmatrix-e2ee-bootstrap (user-id)
  "Join your encrypted identity, with the recovery key, as USER-ID's device.
Import the cross-signing keys from secret storage, sign this
device and restore the room keys from the key backup."
  (interactive (list (nnmatrix-e2ee--read-session-user-id)))
  (let ((key (read-passwd "Recovery key (or passphrase): ")))
    (unwind-protect
        (nnmatrix-e2ee--ctl-to-buffer
         `("bootstrap" "--recovery-key-file" "/dev/stdin"
           ,@(nnmatrix-e2ee--user-id-args user-id))
         "*nnmatrix-e2ee bootstrap*" key)
      (clear-string key))))

(defun nnmatrix-e2ee-verify (user-id &optional device)
  "Emoji-verify USER-ID's device against another device of yours.
Without DEVICE, wait for a verification started on the other
device; with it, start one with that device ID.  nnmatrix has to
keep syncing meanwhile."
  (interactive
   (list (nnmatrix-e2ee--read-session-user-id)
         (let ((device (read-string "Start with device ID (empty: wait for the other device): ")))
           (and (not (string-empty-p device)) device))))
  (pop-to-buffer
   (apply #'make-comint-in-buffer "nnmatrix-e2ee-verify" "*nnmatrix-e2ee verify*"
          (nnmatrix-e2ee--program) nil
          (nnmatrix-e2ee--ctl-args `("verify" ,@(and device (list "--device" device))
                                     ,@(nnmatrix-e2ee--user-id-args user-id))))))

;; Customize can set the mode variable before this file is loaded (as
;; `nnmatrix-e2ee-install' offers); then nothing has turned the mode on.

(provide 'nnmatrix-e2ee)

;;; nnmatrix-e2ee.el ends here
