;;; nnmatrix-e2ee-test.el --- Tests for nnmatrix-e2ee.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run in batch mode, with the parent directory, nnmatrix, plz and nnmatrix's
;; other dependencies on `load-path': load this file, then call
;; `ert-run-tests-batch-and-exit'.  The README has the command line.
;;
;; The tests that run a real proxy need NNMATRIX_E2EE_TEST_PROGRAM, e.g.
;; target/debug/nnmatrix-e2ee after `cargo build'; without it they are
;; skipped.  None of them needs a network or a Matrix account.

;;; Code:

(require 'ert)
(require 'nnmatrix-sync)
(require 'nnmatrix-e2ee)
(require 'nnmatrix-recovery)

(defconst nnmatrix-e2ee-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defvar nnmatrix-e2ee-test--program
  (when-let* ((program (getenv "NNMATRIX_E2EE_TEST_PROGRAM")))
    (expand-file-name program))
  "The real nnmatrix-e2ee binary to run, if any.")

;;;; Helpers

(defmacro nnmatrix-e2ee-test--with-temp-dir (var &rest body)
  "Bind VAR to a new temporary directory while running BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "nnmatrix-e2ee-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro nnmatrix-e2ee-test--with-state (&rest body)
  "Run BODY with this package's state fresh, and clean up after it."
  (declare (indent 0))
  `(let ((nnmatrix-e2ee--process nil)
         (nnmatrix-e2ee--adopted nil)
         (nnmatrix-e2ee--url nil)
         (nnmatrix-e2ee--token-file nil)
         (nnmatrix-e2ee--stopping nil)
         (nnmatrix-e2ee--backoff 0)
         (nnmatrix-e2ee--quick-deaths 0)
         (nnmatrix-e2ee--restart-timer nil)
         (nnmatrix-e2ee--ready-timer nil)
         (nnmatrix-e2ee--watchdog-timer nil)
         (nnmatrix-e2ee--backoff-unit 0.05)
         (nnmatrix-sessions nil))
     (unwind-protect (progn ,@body)
       ;; `delete-process' runs the sentinel at once: no restart, please.
       (setq nnmatrix-e2ee--stopping t)
       (dolist (process (process-list))
         (when (string-prefix-p "nnmatrix-e2ee" (process-name process))
           (delete-process process)))
       (nnmatrix-e2ee--cancel-timers)
       (when-let* ((buffer (get-buffer nnmatrix-e2ee--log-buffer-name)))
         (kill-buffer buffer)))))

(defun nnmatrix-e2ee-test--fake-binary (file version)
  "Write to FILE a script claiming to be nnmatrix-e2ee VERSION; return FILE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert (format "#!/bin/sh\necho 'nnmatrix-e2ee %s'\n" version)))
  (set-file-modes file #o755)
  file)

(defun nnmatrix-e2ee-test--free-port ()
  "Return a local port nothing listens on (released just now)."
  (let* ((server (make-network-process :name "nnmatrix-e2ee-test-port" :server t
                                       :host "127.0.0.1" :service t :family 'ipv4
                                       :noquery t))
         (port (process-contact server :service)))
    (delete-process server)
    port))

(defun nnmatrix-e2ee-test--write-config (directory port &optional extra)
  "Write a proxy config into DIRECTORY for PORT, with EXTRA lines; return it.
Its homeserver is a port where nothing answers."
  (let ((config (expand-file-name "config.toml" directory)))
    (with-temp-file config
      (insert (format "listen = \"127.0.0.1:%d\"\nhomeserver = \"http://127.0.0.1:%d\"\n\
store_dir = \"%s\"\n%s\n"
                      port (nnmatrix-e2ee-test--free-port)
                      (expand-file-name "store" directory)
                      (or extra ""))))
    config))

(defun nnmatrix-e2ee-test--wait-for (predicate seconds)
  "Wait until PREDICATE yields non-nil, for SECONDS at most; return that."
  (let ((deadline (+ (float-time) seconds))
        value)
    (while (and (not (setq value (funcall predicate)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun nnmatrix-e2ee-test--log ()
  "Return the contents of the log buffer."
  (with-current-buffer nnmatrix-e2ee--log-buffer-name
    (buffer-string)))

(defun nnmatrix-e2ee-test--session (user-id homeserver)
  "Return a session of USER-ID on HOMESERVER."
  (make-nnmatrix-session
   :user-id user-id :homeserver homeserver :token "token" :device-id "DEVICE"))

;;;; Versions and targets

(ert-deftest nnmatrix-e2ee-test-version-parsing ()
  (should (equal (nnmatrix-e2ee--parse-version "nnmatrix-e2ee 0.18.0\n") "0.18.0"))
  (should (equal (nnmatrix-e2ee--parse-version "nnmatrix-e2ee 0.19.0-rc.1\n") "0.19.0-rc.1"))
  (should (equal (nnmatrix-e2ee--parse-version "nnmatrix-e2ee 0.19.0+build.7\n") "0.19.0+build.7"))
  (dolist (output '("" "nnmatrix-e2ee\n" "something 0.18.0\n" "nnmatrix-e2ee banana\n"
                    "nnmatrix-e2ee 0.18.0 extra\n" "nnmatrix-e2ee v0.18.0\n"))
    (should-not (nnmatrix-e2ee--parse-version output))))

(ert-deftest nnmatrix-e2ee-test-version-comparison ()
  (let ((nnmatrix-e2ee-binary-version "0.18.0"))
    (dolist (version '("0.18.0" "0.18.1" "0.19.0" "1.0.0" "0.18.10"))
      (should (nnmatrix-e2ee--new-enough-p version)))
    ;; A pre-release comes before its release.
    (dolist (version '("0.17.9" "0.1.0" "0.18.0-rc.1" "garbage" "" nil))
      (should-not (nnmatrix-e2ee--new-enough-p version)))
    (should (nnmatrix-e2ee--new-enough-p "0.18.1-rc.1"))
    (should (nnmatrix-e2ee--new-enough-p "0.18.0+build.7")))
  (should (nnmatrix-e2ee--version< "0.9.0" "0.18.0"))
  (should-not (nnmatrix-e2ee--version< "0.18.0" "0.18.0"))
  (should-not (nnmatrix-e2ee--version< "garbage" "0.18.0")))

(ert-deftest nnmatrix-e2ee-test-target ()
  (cl-flet ((target (configuration type)
              (let ((system-configuration configuration)
                    (system-type type))
                (nnmatrix-e2ee--target))))
    (should (equal (target "x86_64-pc-linux-gnu" 'gnu/linux) "x86_64-unknown-linux-musl"))
    (should (equal (target "aarch64-unknown-linux-gnu" 'gnu/linux) "aarch64-unknown-linux-musl"))
    (should (equal (target "aarch64-apple-darwin23.1.0" 'darwin) "aarch64-apple-darwin"))
    (should (equal (target "arm64-apple-darwin22.6.0" 'darwin) "aarch64-apple-darwin"))
    ;; No prebuilt binary: Intel macOS, other systems, other CPUs.
    (should-not (target "x86_64-apple-darwin21.6.0" 'darwin))
    (should-not (target "x86_64-w64-mingw32" 'windows-nt))
    (should-not (target "amd64-unknown-freebsd14.0" 'berkeley-unix))
    (should-not (target "riscv64-unknown-linux-gnu" 'gnu/linux))))

;;;; Resolution

(ert-deftest nnmatrix-e2ee-test-resolution-order ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let* ((on-path (expand-file-name "path/nnmatrix-e2ee" dir))
           (exec-path (list (file-name-directory on-path)))
           (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (nnmatrix-e2ee-binary-version "0.18.0")
           (managed (nnmatrix-e2ee--managed-binary))
           (nnmatrix-e2ee-program nil))
      (should (equal managed (expand-file-name "managed/0.18.0/bin/nnmatrix-e2ee" dir)))
      (should-not (nnmatrix-e2ee--locate-binary))
      (should-error (nnmatrix-e2ee--program) :type 'user-error)
      (nnmatrix-e2ee-test--fake-binary managed "0.18.0")
      (should (equal (nnmatrix-e2ee--locate-binary) managed))
      ;; A stale binary on PATH (an old `cargo install') is passed over ...
      (nnmatrix-e2ee-test--fake-binary on-path "0.1.0")
      (should (equal (nnmatrix-e2ee--locate-binary) managed))
      (nnmatrix-e2ee-test--fake-binary on-path "nonsense")
      (should (equal (nnmatrix-e2ee--locate-binary) managed))
      ;; ... a new enough one wins.
      (nnmatrix-e2ee-test--fake-binary on-path "0.18.1")
      (should (equal (nnmatrix-e2ee--locate-binary) on-path))
      ;; The user's choice comes first, but has to be new enough too.
      (let ((nnmatrix-e2ee-program
             (nnmatrix-e2ee-test--fake-binary (expand-file-name "mine/nnmatrix-e2ee" dir) "0.19.0")))
        (should (equal (nnmatrix-e2ee--locate-binary) nnmatrix-e2ee-program)))
      (let ((nnmatrix-e2ee-program
             (nnmatrix-e2ee-test--fake-binary (expand-file-name "old/nnmatrix-e2ee" dir) "0.17.0")))
        (should-error (nnmatrix-e2ee--locate-binary) :type 'user-error))
      (let ((nnmatrix-e2ee-program (expand-file-name "missing/nnmatrix-e2ee" dir)))
        (should-error (nnmatrix-e2ee--locate-binary) :type 'user-error)))))

(ert-deftest nnmatrix-e2ee-test-old-binaries ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let* ((nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (nnmatrix-e2ee-binary-version "0.18.0")
           (exec-path nil)
           (managed (lambda (version) (nnmatrix-e2ee--managed-binary version))))
      (should-not (nnmatrix-e2ee--old-binary-directories))
      (should-not (nnmatrix-e2ee--older-version))
      ;; Downloaded; built by cargo; a download that failed half-way.
      (nnmatrix-e2ee-test--fake-binary (funcall managed "0.17.0") "0.17.0")
      (nnmatrix-e2ee-test--fake-binary (funcall managed "0.17.1") "0.17.1")
      (dolist (record '(".crates.toml" ".crates2.json"))
        (write-region "" nil (expand-file-name (concat "0.17.1/" record)
                                               nnmatrix-e2ee-binary-directory)))
      (make-directory (expand-file-name "0.16.0/bin" nnmatrix-e2ee-binary-directory) t)
      (write-region "" nil (concat (funcall managed "0.16.0") ".part"))
      ;; Not old, or not this package's.
      (nnmatrix-e2ee-test--fake-binary (funcall managed "0.18.0") "0.18.0")
      (nnmatrix-e2ee-test--fake-binary (funcall managed "0.19.0") "0.19.0")
      (make-directory (expand-file-name "0.17.5" nnmatrix-e2ee-binary-directory) t)
      (write-region "" nil (expand-file-name "0.17.5/notes.txt" nnmatrix-e2ee-binary-directory))
      (should (equal (mapcar #'file-name-nondirectory (nnmatrix-e2ee--old-binary-directories))
                     '("0.16.0" "0.17.0" "0.17.1")))
      (should (equal (nnmatrix-e2ee--older-version) "0.17.1"))
      ;; An older one on PATH counts too, a new enough one does not.
      (let ((exec-path (list (expand-file-name "path/" dir))))
        (nnmatrix-e2ee-test--fake-binary (expand-file-name "path/nnmatrix-e2ee" dir) "0.17.9")
        (should (equal (nnmatrix-e2ee--older-version) "0.17.9"))
        (nnmatrix-e2ee-test--fake-binary (expand-file-name "path/nnmatrix-e2ee" dir) "0.18.1")
        (should (equal (nnmatrix-e2ee--older-version) "0.17.1")))
      (nnmatrix-e2ee--delete-superseded-binaries)
      (should (equal (directory-files nnmatrix-e2ee-binary-directory nil (rx bos digit))
                     '("0.17.5" "0.18.0" "0.19.0")))
      (should (file-exists-p (expand-file-name "0.17.5/notes.txt" nnmatrix-e2ee-binary-directory))))))

(ert-deftest nnmatrix-e2ee-test-obtain-question ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let ((nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
          (nnmatrix-e2ee-binary-version "0.18.0")
          (exec-path nil))
      (should (equal (nnmatrix-e2ee--obtain-question)
                     "nnmatrix-e2ee 0.18.0 is not installed.  Get it?"))
      ;; After an upgrade of this package.
      (nnmatrix-e2ee-test--fake-binary (nnmatrix-e2ee--managed-binary "0.17.0") "0.17.0")
      (should (equal (nnmatrix-e2ee--obtain-question)
                     "nnmatrix-e2ee.el now needs nnmatrix-e2ee 0.18.0 (installed: 0.17.0).  Get it?"))
      ;; C-u M-x nnmatrix-e2ee-install.
      (nnmatrix-e2ee-test--fake-binary (nnmatrix-e2ee--managed-binary) "0.18.0")
      (should (equal (nnmatrix-e2ee--obtain-question) "Get nnmatrix-e2ee 0.18.0 again?")))))

(ert-deftest nnmatrix-e2ee-test-install-gets-the-binary-only ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let ((nnmatrix-e2ee-program
           (nnmatrix-e2ee-test--fake-binary (expand-file-name "nnmatrix-e2ee" dir) "0.18.0"))
          (nnmatrix-e2ee-binary-version "0.18.0"))
      (cl-letf (((symbol-function 'nnmatrix-e2ee--obtain-binary)
                 (lambda (&rest _) (error "Obtained a binary when there is one")))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked"))))
        (nnmatrix-e2ee-install)))))

;;;; Download

(defconst nnmatrix-e2ee-test--target "x86_64-unknown-linux-musl"
  "The target the download tests use.")

(defun nnmatrix-e2ee-test--release (dir version &optional sums)
  "Make a release of VERSION in DIR and return its URL format.
It has a fake binary for `nnmatrix-e2ee-test--target' and SHA256SUMS,
whose text is SUMS if given."
  (let* ((release (expand-file-name (format "releases/v%s/" version) dir))
         (asset (concat "nnmatrix-e2ee-" nnmatrix-e2ee-test--target))
         (binary (nnmatrix-e2ee-test--fake-binary (expand-file-name asset release) version)))
    (with-temp-file (expand-file-name "SHA256SUMS" release)
      (insert (or sums
                  (format "%s  nnmatrix-e2ee-aarch64-apple-darwin\n%s  %s\n"
                          (make-string 64 ?0)
                          (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally binary)
                            (secure-hash 'sha256 (current-buffer)))
                          asset))))
    (concat "file://" (expand-file-name "releases/v%s/" dir))))

(ert-deftest nnmatrix-e2ee-test-download ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let* ((nnmatrix-e2ee-release-url (nnmatrix-e2ee-test--release dir "0.18.0"))
           (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "0.18.0")))
      (should (equal binary (nnmatrix-e2ee--managed-binary "0.18.0")))
      (should (file-executable-p binary))
      (should (equal (nnmatrix-e2ee--binary-version binary) "0.18.0"))
      (should-not (file-exists-p (concat binary ".part")))
      ;; Again (C-u M-x nnmatrix-e2ee-install): replaced in place.
      (should (equal (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "0.18.0") binary)))))

(ert-deftest nnmatrix-e2ee-test-download-with-a-bad-checksum-leaves-nothing ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let* ((nnmatrix-e2ee-release-url
            (nnmatrix-e2ee-test--release
             dir "0.18.0"
             (format "%s *nnmatrix-e2ee-%s\n" (make-string 64 ?a) nnmatrix-e2ee-test--target)))
           (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (nnmatrix-e2ee--managed-binary "0.18.0")))
      (should (string-match-p "Checksum mismatch"
                              (cadr (should-error (nnmatrix-e2ee--download
                                                   nnmatrix-e2ee-test--target "0.18.0")))))
      (should-not (file-exists-p binary))
      (should-not (file-exists-p (concat binary ".part"))))))

(ert-deftest nnmatrix-e2ee-test-download-of-a-missing-file-leaves-nothing ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let* ((nnmatrix-e2ee-release-url (nnmatrix-e2ee-test--release dir "0.18.0"))
           (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
           (binary (nnmatrix-e2ee--managed-binary "0.18.0")))
      ;; Listed, but not there (a 404, over HTTP).
      (delete-file (expand-file-name (concat "releases/v0.18.0/nnmatrix-e2ee-" nnmatrix-e2ee-test--target)
                                     dir))
      (should (string-match-p "Could not fetch"
                              (cadr (should-error (nnmatrix-e2ee--download
                                                   nnmatrix-e2ee-test--target "0.18.0")))))
      (should-not (file-exists-p binary))
      (should-not (file-exists-p (concat binary ".part")))
      ;; Not even listed; no release at all.
      (should (string-match-p "lists no nnmatrix-e2ee-riscv64"
                              (cadr (should-error (nnmatrix-e2ee--download
                                                   "riscv64-unknown-linux-musl" "0.18.0")))))
      (should-error (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "9.9.9")))))

(ert-deftest nnmatrix-e2ee-test-download-of-the-wrong-version-is-rejected ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    ;; A release whose binary says it is another version.
    (let* ((nnmatrix-e2ee-release-url (nnmatrix-e2ee-test--release dir "0.18.0"))
           (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir)))
      (rename-file (expand-file-name "releases/v0.18.0" dir)
                   (expand-file-name "releases/v0.18.1" dir))
      (should-error (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "0.18.1"))
      (should-not (file-exists-p (nnmatrix-e2ee--managed-binary "0.18.1"))))))

(ert-deftest nnmatrix-e2ee-test-download-of-an-unpublished-release-says-so ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (let ((nnmatrix-e2ee-binary-directory (expand-file-name "managed/" dir))
          (curl-error "curl: (22) The requested URL returned error: 404"))
      ;; What GitHub answers for a release that is not there (yet).
      (cl-letf (((symbol-function 'nnmatrix-e2ee--fetch)
                 (lambda (url &rest _) (error "Could not fetch %s: %s" url curl-error))))
        (let ((error (should-error (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "0.18.1")
                                   :type 'user-error)))
          (should (string-match-p "nnmatrix-e2ee 0.18.1 has no release at .* yet" (cadr error))))
        ;; Any other failure is passed on as it is.
        (setq curl-error "curl: (6) Could not resolve host: github.com")
        (let ((error (should-error (nnmatrix-e2ee--download nnmatrix-e2ee-test--target "0.18.1"))))
          (should (string-match-p "Could not resolve host" (cadr error)))))
      ;; Not even an empty directory for that version.
      (should-not (file-exists-p (expand-file-name "0.18.1" nnmatrix-e2ee-binary-directory))))))

;;;; Build

(ert-deftest nnmatrix-e2ee-test-build-command ()
  (let ((nnmatrix-e2ee-binary-directory "/managed/")
        (nnmatrix-e2ee-binary-version "0.18.0"))
    (cl-letf (((symbol-function 'nnmatrix-e2ee--checkout) (lambda () "/src/my nnmatrix-e2ee/")))
      (should (equal (split-string-shell-command (nnmatrix-e2ee--build-command "/bin/cargo"))
                     '("env" "NNMATRIX_GC_ROOT=/managed/0.18.0/.guix-root"
                       "/bin/cargo" "install" "--locked" "--root" "/managed/0.18.0"
                       "--path" "/src/my nnmatrix-e2ee/"))))
    (cl-letf (((symbol-function 'nnmatrix-e2ee--checkout) #'ignore))
      (should (equal (split-string-shell-command (nnmatrix-e2ee--build-command "/bin/cargo"))
                     '("env" "NNMATRIX_GC_ROOT=/managed/0.18.0/.guix-root"
                       "/bin/cargo" "install" "--locked" "--root" "/managed/0.18.0"
                       "--git" "https://github.com/bhwdev/nnmatrix" "--tag" "v0.18.0"
                       "nnmatrix-e2ee"))))))

(ert-deftest nnmatrix-e2ee-test-checkout-must-match-the-version ()
  ;; This repository is a checkout; whether it counts depends on its
  ;; e2ee/Cargo.toml, which carries the same version as the package.
  (let ((manifest (expand-file-name "../e2ee/Cargo.toml" nnmatrix-e2ee-test--directory)))
    (skip-unless (file-exists-p manifest))
    (should (equal (nnmatrix-e2ee--manifest-version manifest) nnmatrix-e2ee-binary-version))
    (should (nnmatrix-e2ee--checkout))
    (let ((nnmatrix-e2ee-binary-version "0.0.1"))
      (should-not (nnmatrix-e2ee--checkout)))))

;;;; Log buffer

(ert-deftest nnmatrix-e2ee-test-log-is-bounded ()
  (nnmatrix-e2ee-test--with-state
    (let ((nnmatrix-e2ee-log-max-lines 10))
      (nnmatrix-e2ee--log-buffer)
      (dotimes (i 50)
        (nnmatrix-e2ee--log-insert (format "line %d\n" i)))
      (with-current-buffer nnmatrix-e2ee--log-buffer-name
        (should (<= (count-lines (point-min) (point-max)) 11))
        (should (string-suffix-p "line 49\n" (buffer-string))))
      (should (equal (nnmatrix-e2ee--log-tail 2) "line 48\nline 49")))))

;;;; Probing

(ert-deftest nnmatrix-e2ee-test-probe-tells-what-listens ()
  (let ((port (nnmatrix-e2ee-test--free-port)))
    (should (eq (nnmatrix-e2ee--probe (format "http://127.0.0.1:%d" port)) 'nothing)))
  ;; Something that accepts and never answers (and, for curl, a loopback
  ;; port that WSL2's mirrored networking leaves hanging): a timeout.
  (let* ((server (make-network-process
                  :name "nnmatrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                  :family 'ipv4 :noquery t :filter #'ignore))
         (url (format "http://127.0.0.1:%d" (process-contact server :service)))
         (start (float-time)))
    (unwind-protect
        (should (eq (nnmatrix-e2ee--probe url 1) 'nothing))
      (delete-process server))
    (should (< (- (float-time) start) 3)))
  ;; Some other web server.
  (let* ((server (make-network-process
                  :name "nnmatrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                  :family 'ipv4 :noquery t
                  :filter (lambda (connection _)
                            (process-send-string
                             connection
                             "HTTP/1.1 404 Not Found\r\nContent-Length: 2\r\nConnection: close\r\n\r\nno")
                            (process-send-eof connection))))
         (url (format "http://127.0.0.1:%d" (process-contact server :service))))
    (unwind-protect
        (pcase (nnmatrix-e2ee--probe url)
          (`(other . ,what) (should (string-match-p "HTTP 404" what)))
          (result (ert-fail (list "not classified as something else" result))))
      (delete-process server))))

(ert-deftest nnmatrix-e2ee-test-hmac-sha256 ()
  ;; RFC 4231, test cases 1, 2 and 6 (a key longer than a block).
  (should (equal (nnmatrix-e2ee--hmac-sha256 (make-string 20 #x0b) "Hi There")
                 "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"))
  (should (equal (nnmatrix-e2ee--hmac-sha256 "Jefe" "what do ya want for nothing?")
                 "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"))
  (should (equal (nnmatrix-e2ee--hmac-sha256
                  (apply #'unibyte-string (make-list 131 #xaa))
                  "Test Using Larger Than Block-Size Key - Hash Key First")
                 "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54")))

(ert-deftest nnmatrix-e2ee-test-proof-matches-the-proxys ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (let ((nonce "00112233445566778899aabbccddeeff")
            ;; What src/secret.rs computes for these.
            (proof "6e4bdf9b4feb34d76860849301b9ede7cd2d5995420bca7907a414c1ca7bbea9"))
        (setq nnmatrix-e2ee--token-file (expand-file-name ".admin-token" dir))
        ;; No token file: nothing can prove anything.
        (should-not (nnmatrix-e2ee--proof-valid-p "http://127.0.0.1:8010" nonce proof))
        (with-temp-file nnmatrix-e2ee--token-file
          (insert "s3cret\n"))
        (should (nnmatrix-e2ee--proof-valid-p "http://127.0.0.1:8010" nonce proof))
        ;; Another address (a proxy relayed from elsewhere), another nonce.
        (should-not (nnmatrix-e2ee--proof-valid-p "http://127.0.0.1:8011" nonce proof))
        (should-not (nnmatrix-e2ee--proof-valid-p
                     "http://127.0.0.1:8010" "00112233445566778899aabbccddeef0" proof))
        (should-not (nnmatrix-e2ee--proof-valid-p "http://127.0.0.1:8010" nonce nil))))))

(ert-deftest nnmatrix-e2ee-test-nonces-differ ()
  (let ((nonces (cl-loop repeat 20 collect (nnmatrix-e2ee--nonce))))
    (should (cl-every (lambda (nonce) (string-match-p (rx bos (= 32 hex) eos) nonce)) nonces))
    (should (= (length (delete-dups (copy-sequence nonces))) 20))))

(ert-deftest nnmatrix-e2ee-test-probe-unmasks-an-impostor ()
  ;; Something that says it is nnmatrix-e2ee, and cannot prove it.
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (setq nnmatrix-e2ee--token-file (expand-file-name ".admin-token" dir))
      (with-temp-file nnmatrix-e2ee--token-file
        (insert "s3cret\n"))
      (let* ((answer "{\"name\":\"nnmatrix-e2ee\",\"version\":\"99.0.0\",\"pid\":1,\"proof\":\"00\"}")
             (server (make-network-process
                      :name "nnmatrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                      :family 'ipv4 :noquery t
                      :filter (lambda (connection _)
                                (process-send-string
                                 connection
                                 (format "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\
Content-Length: %d\r\nConnection: close\r\n\r\n%s"
                                         (length answer) answer))
                                (process-send-eof connection))))
             (url (format "http://127.0.0.1:%d" (process-contact server :service))))
        (unwind-protect
            (pcase (nnmatrix-e2ee--probe url)
              (`(other . ,what) (should (string-match-p "cannot show it is yours" what))
               (should (string-match-p "pid 1" what)))
              (result (ert-fail (list "an impostor was taken for the proxy" result))))
          (delete-process server))))))

;;;; nnmatrix integration

;;;; Sessions

(ert-deftest nnmatrix-e2ee-test-connect-prepares-the-proxy ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (let* ((nnmatrix-directory dir)
             (nnmatrix-sessions-file (expand-file-name "sessions.eld" dir))
             (session (nnmatrix-e2ee-test--session "@me:example.org" "https://matrix.example.org"))
             (nnmatrix-sessions (list (cons "@me:example.org" session)))
             allowed synced)
        (cl-letf (((symbol-function 'nnmatrix-e2ee--prepare) #'ignore)
                  ((symbol-function 'nnmatrix-e2ee--allow-homeserver)
                   (lambda (homeserver) (setq allowed homeserver)))
                  ((symbol-function 'nnmatrix-sync) (lambda (session) (setq synced session))))
          (nnmatrix-connect "@me:example.org"))
        (should (eq synced session))
        (should (equal allowed "https://matrix.example.org"))
        (nnmatrix-store-close (nnmatrix-session-store session))))))

(ert-deftest nnmatrix-e2ee-test-connect-without-the-proxy-fails ()
  ;; End-to-end encryption is not optional: no proxy, no connection.
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (let* ((nnmatrix-directory dir)
             (nnmatrix-sessions-file (expand-file-name "sessions.eld" dir))
             (session (nnmatrix-e2ee-test--session "@me:example.org" "https://matrix.example.org"))
             (nnmatrix-sessions (list (cons "@me:example.org" session)))
             (nnmatrix-e2ee-auto-install nil))
        (cl-letf (((symbol-function 'nnmatrix-e2ee--locate-binary) #'ignore)
                  ((symbol-function 'nnmatrix-sync)
                   (lambda (&rest _) (error "Synced without the proxy"))))
          (should-error (nnmatrix-connect "@me:example.org") :type 'user-error))
        (should-not (nnmatrix-session-connected-p session))
        (nnmatrix-store-close (nnmatrix-session-store session))))))

(ert-deftest nnmatrix-e2ee-test-requests-go-through-the-proxy ()
  (nnmatrix-e2ee-test--with-state
    (let ((nnmatrix-e2ee--url "http://127.0.0.1:9999")
          (session (nnmatrix-e2ee-test--session "@me:example.org" "https://matrix.example.org"))
          url)
      (cl-letf (((symbol-function 'plz) (lambda (_method u &rest _) (setq url u))))
        (nnmatrix-api session "sync" :params '(("since" "s1"))))
      (should (equal url (concat "http://127.0.0.1:9999/_nnmatrix/hs/"
                                 (base64url-encode-string "https://matrix.example.org" t)
                                 "/_matrix/client/v3/sync?since=s1"))))))

(ert-deftest nnmatrix-e2ee-test-no-request-without-the-proxy ()
  (nnmatrix-e2ee-test--with-state
    (let ((session (nnmatrix-e2ee-test--session "@me:example.org" "https://matrix.example.org")))
      (cl-letf (((symbol-function 'plz) (lambda (&rest _) (error "Requested without the proxy"))))
        (should-error (nnmatrix-api session "sync") :type 'nnmatrix-proxy-not-running)))))

(ert-deftest nnmatrix-e2ee-test-allow-homeserver-uses-the-admin-api ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (let ((nnmatrix-e2ee--url "http://127.0.0.1:9999")
            (nnmatrix-e2ee--token-file (expand-file-name "token" dir))
            request)
        (with-temp-file nnmatrix-e2ee--token-file (insert "s3cret\n"))
        (cl-letf (((symbol-function 'plz)
                   (lambda (method url &rest args)
                     (setq request (list method url (plist-get args :headers)
                                         (plist-get args :body)))
                     "{\"homeservers\": [\"https://matrix.example.org/\"]}")))
          (nnmatrix-e2ee--allow-homeserver "https://matrix.example.org"))
        (pcase-let ((`(,method ,url ,headers ,body) request))
          (should (eq method 'post))
          (should (equal url "http://127.0.0.1:9999/_nnmatrix/homeservers"))
          (should (equal (alist-get "Authorization" headers nil nil #'equal) "Bearer s3cret"))
          (should (equal (json-parse-string body :object-type 'alist)
                         '((homeserver . "https://matrix.example.org")))))))))



(defmacro nnmatrix-e2ee-test--with-proxy (config-var port-var extra &rest body)
  "Run BODY with a config for a real proxy, in fresh state.
CONFIG-VAR is bound to its file, PORT-VAR to its port; EXTRA is
more config."
  (declare (indent 3))
  (let ((dir (make-symbol "dir")))
    `(progn
       (skip-unless nnmatrix-e2ee-test--program)
       (nnmatrix-e2ee-test--with-temp-dir ,dir
         (nnmatrix-e2ee-test--with-state
           (let* ((,port-var (nnmatrix-e2ee-test--free-port))
                  (,config-var (nnmatrix-e2ee-test--write-config ,dir ,port-var ,extra))
                  (nnmatrix-e2ee-program nnmatrix-e2ee-test--program)
                  (nnmatrix-e2ee-config-file ,config-var)
                  ;; A started proxy deletes older binaries here.
                  (nnmatrix-e2ee-binary-directory (expand-file-name "managed/" ,dir))
                  (nnmatrix-e2ee-binary-version (nnmatrix-e2ee--binary-version
                                              nnmatrix-e2ee-test--program)))
             ,@body))))))

(ert-deftest nnmatrix-e2ee-test-recovery-request ()
  "The recovery requests reach a real proxy, and its refusals are answers."
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (nnmatrix-e2ee--ensure)
    (unwind-protect
        (pcase-let ((`(,status . ,body) (nnmatrix-recovery--request 'get "recovery" "@nobody:example.org")))
          ;; No such session: refused, with why.
          (should (memq status '(404 409)))
          (should (stringp (alist-get 'error body))))
      (nnmatrix-e2ee-stop))))

(ert-deftest nnmatrix-e2ee-test-proxy-lifecycle ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config)
    (let* ((url (nnmatrix-e2ee--ensure))
           (process nnmatrix-e2ee--process))
      ;; Started, and answering.
      (should (equal url (format "http://127.0.0.1:%d" port)))
      (should (process-live-p process))
      (should (process-get process 'ready))
      (should (string-match-p "--exit-on-stdin-close"
                              (mapconcat #'identity (process-command process) " ")))
      ;; Asked again, it is the same.
      (should (equal (nnmatrix-e2ee--ensure) url))
      (should (eq nnmatrix-e2ee--process process))
      ;; Another Emacs finds it running and uses it.
      (let ((nnmatrix-e2ee--process nil))
        (should (equal (nnmatrix-e2ee--ensure) url))
        (should-not nnmatrix-e2ee--process)
        (should (eql (alist-get 'pid nnmatrix-e2ee--adopted) (process-id process)))
        (should (timerp nnmatrix-e2ee--watchdog-timer))
        (nnmatrix-e2ee--cancel-watchdog)
        (setq nnmatrix-e2ee--adopted nil))
      ;; The last session gone, it stops: SIGTERM, a clean exit.
      (nnmatrix-e2ee--on-disconnect)
      (should (nnmatrix-e2ee-test--wait-for (lambda () (not (process-live-p process))) 10))
      (nnmatrix-e2ee--drain process)
      (should (eq (process-exit-status process) 0))
      (should (string-match-p "terminated; shutting down" (nnmatrix-e2ee-test--log)))
      (should-not nnmatrix-e2ee--process)
      (should-not (timerp nnmatrix-e2ee--restart-timer))
      (should (eq (nnmatrix-e2ee--probe url) 'nothing)))))

(ert-deftest nnmatrix-e2ee-test-proxy-serves-the-homeservers-it-is-told ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (nnmatrix-e2ee--ensure)
    (let ((answer (nnmatrix-e2ee--allow-homeserver "https://matrix.example.org")))
      (should (member "https://matrix.example.org/"
                      (append (alist-get 'homeservers answer) nil))))
    ;; Telling it again is harmless.
    (nnmatrix-e2ee--allow-homeserver "https://matrix.example.org")
    ;; One in the clear is refused, with the proxy's reason.
    (should (string-match-p "https"
                            (cadr (should-error
                                   (nnmatrix-e2ee--allow-homeserver "http://matrix.example.org")
                                   :type 'user-error))))))

(ert-deftest nnmatrix-e2ee-test-proxy-of-another-store-is-not-ours ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((url (nnmatrix-e2ee--ensure)))
      (should (eq (car (nnmatrix-e2ee--probe url)) 'proxy))
      ;; As if this config's store were another: that proxy is not ours.
      (let ((nnmatrix-e2ee--token-file (make-temp-file "nnmatrix-e2ee-test-token" nil nil "x\n")))
        (unwind-protect
            (should (eq (car (nnmatrix-e2ee--probe url)) 'other))
          (delete-file nnmatrix-e2ee--token-file))))))

(ert-deftest nnmatrix-e2ee-test-proxy-older-than-needed-is-replaced ()
  ;; This package was upgraded, and reloaded, while its proxy ran.
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let* ((url (nnmatrix-e2ee--ensure))
           (old nnmatrix-e2ee--process))
      (process-put old 'version "0.0.1")
      (should (equal (nnmatrix-e2ee--ensure) url))
      (should-not (process-live-p old))
      (should (process-live-p nnmatrix-e2ee--process))
      (should-not (eq nnmatrix-e2ee--process old))
      (should (process-get nnmatrix-e2ee--process 'ready))
      (should (eq (car (nnmatrix-e2ee--probe url)) 'proxy)))))

(ert-deftest nnmatrix-e2ee-test-proxy-start-deletes-older-binaries ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((old (nnmatrix-e2ee-test--fake-binary (nnmatrix-e2ee--managed-binary "0.0.1") "0.0.1"))
          (newer (nnmatrix-e2ee-test--fake-binary (nnmatrix-e2ee--managed-binary "99.0.0") "99.0.0")))
      (nnmatrix-e2ee--ensure)
      (should-not (file-exists-p (file-name-directory (directory-file-name
                                                       (file-name-directory old)))))
      (should (file-exists-p newer))
      (should (string-match-p "deleted the binaries of nnmatrix-e2ee 0.0.1"
                              (nnmatrix-e2ee-test--log))))))

(ert-deftest nnmatrix-e2ee-test-proxy-is-restarted-after-kill ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let* ((url (nnmatrix-e2ee--ensure))
           (first nnmatrix-e2ee--process))
      (signal-process first 'SIGKILL)
      (should (nnmatrix-e2ee-test--wait-for
               (lambda () (and nnmatrix-e2ee--process
                               (not (eq nnmatrix-e2ee--process first))
                               (process-get nnmatrix-e2ee--process 'ready)))
               20))
      (should (string-match-p "restarting in" (nnmatrix-e2ee-test--log)))
      (should (eq (car (nnmatrix-e2ee--probe url)) 'proxy))
      ;; A restarted proxy is supervised as well.
      (should (process-get nnmatrix-e2ee--process 'supervised)))))

(ert-deftest nnmatrix-e2ee-test-proxy-connecting-during-a-pending-restart ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (nnmatrix-e2ee--ensure)
    (let ((nnmatrix-e2ee--backoff-unit 0.5))
      (signal-process nnmatrix-e2ee--process 'SIGKILL)
      (should (nnmatrix-e2ee-test--wait-for (lambda () (timerp nnmatrix-e2ee--restart-timer)) 5))
      ;; nnmatrix-connect now: it starts the proxy itself, and only it does.
      (nnmatrix-e2ee--ensure)
      (should-not (timerp nnmatrix-e2ee--restart-timer))
      (nnmatrix-e2ee-test--wait-for #'ignore 1)
      (should (process-live-p nnmatrix-e2ee--process))
      (let ((log (nnmatrix-e2ee-test--log)))
        (should-not (string-match-p "in use by" log))
        (should (= (cl-count-if (lambda (line) (string-match-p "\\] started " line))
                                (split-string log "\n"))
                   2))))))

(ert-deftest nnmatrix-e2ee-test-proxy-started-by-a-timer-during-the-probe ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((probe (symbol-function 'nnmatrix-e2ee--probe))
          (fired nil))
      ;; A supervised restart fires while ensure waits for its probe.
      (cl-letf (((symbol-function 'nnmatrix-e2ee--probe)
                 (lambda (url &optional timeout)
                   (prog1 (funcall probe url timeout)
                     (unless fired
                       (setq fired t)
                       (nnmatrix-e2ee--restart-supervised))))))
        (nnmatrix-e2ee--ensure))
      (should fired)
      (should (process-live-p nnmatrix-e2ee--process))
      (should (process-get nnmatrix-e2ee--process 'ready))
      (let ((log (nnmatrix-e2ee-test--log)))
        (should-not (string-match-p "in use by" log))
        (should (= (cl-count-if (lambda (line) (string-match-p "\\] started " line))
                                (split-string log "\n"))
                   1))))))

(ert-deftest nnmatrix-e2ee-test-proxy-outlives-its-log-buffer ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore config port)
    (let ((url (nnmatrix-e2ee--ensure))
          (process nnmatrix-e2ee--process))
      (should (get-buffer nnmatrix-e2ee--log-buffer-name))
      (kill-buffer nnmatrix-e2ee--log-buffer-name)
      (nnmatrix-e2ee-test--wait-for #'ignore 1)
      (should (process-live-p process))
      (should (eq nnmatrix-e2ee--process process))
      (should (eq (car (nnmatrix-e2ee--probe url)) 'proxy))
      ;; The log starts again where it left off.
      (nnmatrix-e2ee-stop)
      (should (nnmatrix-e2ee-test--wait-for (lambda () (not (process-live-p process))) 10))
      (nnmatrix-e2ee--drain process)
      (should (string-match-p "terminated; shutting down" (nnmatrix-e2ee-test--log))))))

(ert-deftest nnmatrix-e2ee-test-proxy-supervision-gives-up ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore port)
    (nnmatrix-e2ee--ensure)
    (let (warning)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (setq warning message))))
        ;; The config breaks, then the proxy dies: every restart fails.
        (with-temp-buffer
          (insert-file-contents config)
          (goto-char (point-max))
          (insert "store_passphrase_command = \"exit 3\"\n")
          (write-region nil nil config))
        (signal-process nnmatrix-e2ee--process 'SIGKILL)
        (should (nnmatrix-e2ee-test--wait-for (lambda () warning) 30)))
      (should (string-match-p "failed to start 4 times" warning))
      (should (string-match-p "store_passphrase_command failed" warning))
      (should-not nnmatrix-e2ee--process)
      (should-not (timerp nnmatrix-e2ee--restart-timer)))))

(ert-deftest nnmatrix-e2ee-test-proxy-start-up-failure-is-reported ()
  (nnmatrix-e2ee-test--with-proxy config port "store_passphrase_command = \"exit 3\""
    (ignore config port)
    (let ((error (should-error (nnmatrix-e2ee--ensure) :type 'user-error)))
      (should (string-match-p "exited at start-up" (cadr error)))
      (should (string-match-p "store_passphrase_command failed" (cadr error))))
    ;; Not supervised before it ever answered: nothing restarts it.
    (should-not nnmatrix-e2ee--process)
    (should-not (timerp nnmatrix-e2ee--restart-timer))))

(ert-deftest nnmatrix-e2ee-test-proxy-downgrade-is-named ()
  (nnmatrix-e2ee-test--with-proxy config port nil
    (ignore port)
    (let ((store (expand-file-name "store" (file-name-directory config))))
      (make-directory store t)
      (with-temp-file (expand-file-name ".version" store)
        (insert "99.0.0\n")))
    (let ((error (should-error (nnmatrix-e2ee--ensure) :type 'user-error)))
      (should (string-match-p "newer than this" (cadr error)))
      (should (string-match-p "install ≥ 99.0.0" (cadr error))))))

(ert-deftest nnmatrix-e2ee-test-proxy-port-taken-by-something-else ()
  (nnmatrix-e2ee-test--with-temp-dir dir
    (nnmatrix-e2ee-test--with-state
      (skip-unless nnmatrix-e2ee-test--program)
      (let* ((server (make-network-process
                      :name "nnmatrix-e2ee-test-server" :server t :host "127.0.0.1" :service t
                      :family 'ipv4 :noquery t
                      :filter (lambda (connection _)
                                (process-send-string
                                 connection
                                 "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nhi")
                                (process-send-eof connection))))
             (port (process-contact server :service))
             (nnmatrix-e2ee-program nnmatrix-e2ee-test--program)
             (nnmatrix-e2ee-config-file (nnmatrix-e2ee-test--write-config dir port))
             (nnmatrix-e2ee-binary-version (nnmatrix-e2ee--binary-version nnmatrix-e2ee-test--program)))
        (unwind-protect
            (should (string-match-p "in use by something else"
                                    (cadr (should-error (nnmatrix-e2ee--ensure)
                                                        :type 'user-error))))
          (delete-process server))
        (should-not nnmatrix-e2ee--process)))))

(provide 'nnmatrix-e2ee-test)

;;; nnmatrix-e2ee-test.el ends here
