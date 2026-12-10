(use-package gbible
  :load-path (lambda ()
               (expand-file-name "gbible" minimal-emacs-lisp-directory))
  ;; :custom (gbible-db-path "~/.emacs.d/gbible.db")
  :commands (gbible-open gbible-open-at gbible-build-db))
