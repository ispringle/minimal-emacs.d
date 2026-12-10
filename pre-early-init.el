;;; pre-early-init.el --- Pre-early initialization configuration -*- no-byte-compile: t; lexical-binding: t; -*-
;;; Commentary:
;; This file runs before early-init.el.
;; Contains basic configuration and directory setup for minimal-emacs.d.

;;; Code:

(setq debug-on-error t)

(setq minimal-emacs-user-directory "~/.config/minimal-emacs.d/")

;; Fix macOS Homebrew libgccjit path issues for native compilation
(when (eq system-type 'darwin)
  (let* ((homebrew-gcc-dir (cond ((file-directory-p "/opt/homebrew/Cellar/gcc") "/opt/homebrew/Cellar/gcc")
                                 ((file-directory-p "/opt/homebrew/lib/gcc") "/opt/homebrew/lib/gcc")
                                 (t nil)))
         (target-file (when homebrew-gcc-dir
                        (car (directory-files-recursively homebrew-gcc-dir "libemutls_w\\.a$" t)))))
    (when target-file
      (let* ((lib-dir (file-name-directory target-file))
             (base-lib "/opt/homebrew/lib")
             (new-paths (if (file-directory-p base-lib)
                            (concat lib-dir ":" base-lib)
                          lib-dir)))
        (setenv "LIBRARY_PATH"
                (if (getenv "LIBRARY_PATH")
                    (concat new-paths ":" (getenv "LIBRARY_PATH"))
                  new-paths))))))

;; Toggle benchmarking on/off by commenting/uncommenting the line below:
;; (defvar my-enable-benchmark t)

(when (and (not noninteractive)
           (or (boundp 'my-enable-benchmark)
               init-file-debug
               (member "--debug-init" command-line-args)
               (member "--debug" command-line-args)))
  (let ((benchmark-path (expand-file-name "var/elpaca/builds/benchmark-init" minimal-emacs-user-directory)))
    (when (file-directory-p benchmark-path)
      (add-to-list 'load-path benchmark-path)
      (condition-case err
          (when (require 'benchmark-init nil t)
            (benchmark-init/activate))
        ((error native-compiler-error)
         (message "Warning: Could not activate benchmark-init: %s"
                  (error-message-string err)))))))

;; Add Homebrew and local bin to exec-path
(add-to-list 'exec-path "/opt/homebrew/bin")
(add-to-list 'exec-path (expand-file-name "~/.local/bin"))

(defun display-startup-time ()
  "Display the startup time and number of garbage collections."
  (message "Emacs init loaded in %.2f seconds (Full emacs-startup: %.2fs) with %d garbage collections."
           (float-time (time-subtract after-init-time before-init-time))
           (time-to-seconds (time-since before-init-time))
           gcs-done))
(add-hook 'emacs-startup-hook #'display-startup-time 100)

;; Redirect clutter to var/
(setq user-emacs-directory (expand-file-name "var/" minimal-emacs-user-directory))
(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))

;; Elpaca replaces the built-in package manager
(setq minimal-emacs-package-initialize-and-refresh nil)

;;; pre-early-init.el ends here
