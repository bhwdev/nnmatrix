;;; Register the link named on the command line, to a store item, as a root
;;; of Guix's garbage collector.  See scripts/cargo.
(use-modules (guix store))
(with-store store
  (add-indirect-root store (cadr (command-line))))
