;;; terminal.el --- Terminal emulator configuration -*- lexical-binding: t; -*-
;;; Commentary:
;; Terminal emulator using ghostel (powered by libghostty-vt).

;;; Code:

(use-package ghostel
  :ensure (:host github :repo "dakra/ghostel")
  :commands (ghostel ghostel-popup ghostel-here)
  :preface
  (defun ghostel-popup ()
    "Open ghostel in a popup at the bottom."
    (interactive)
    (let ((ghostel-buffer (get-buffer "*ghostel*")))
      (if (and ghostel-buffer (get-buffer-window ghostel-buffer))
          (delete-window (get-buffer-window ghostel-buffer))
        (ghostel))))
  (defun ghostel-here ()
    "Open ghostel in the current window."
    (interactive)
    (let ((display-buffer-alist nil))
      (ghostel)))
  :general
  (:prefix "C-c t"
           "T" #'ghostel-here
           "t" #'ghostel-popup)
  :config
  (add-to-list 'display-buffer-alist
               '("\\*ghostel.*\\*"
                 (display-buffer-reuse-window
                  display-buffer-in-side-window)
                 (side . bottom)
                 (slot . 0)
                 (window-height . 0.33)
                 (reusable-frames . visible))))

;;; terminal.el ends here
