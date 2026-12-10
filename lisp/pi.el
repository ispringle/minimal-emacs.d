;;; pi.el --- Pi coding agent integration -*- lexical-binding: t; -*-
;;; Commentary:
;; Pilish - Native Emacs interface for the Pi coding agent.
;; Connects directly to `pi --mode rpc` over JSON-RPC.

;;; Code:

;; Dependencies authored by dnouri required by pilish
(use-package md-ts-mode
  :ensure (:host github :repo "dnouri/md-ts-mode"))

(use-package markdown-table-wrap
  :ensure (:host github :repo "dnouri/markdown-table-wrap"))

(use-package pilish
  :ensure (:host github :repo "dnouri/pilish")
  :after (md-ts-mode markdown-table-wrap)
  :commands (pilish pilish-toggle pilish-session-browser)
  :general
  (:prefix "C-c a"
           "a" #'pilish
           "p" #'pilish
           "t" #'pilish-toggle
           "s" #'pilish-session-browser)
  :config
  (defalias 'pi 'pilish)
  (defalias 'pi-coding-agent 'pilish))

;;; pi.el ends here
