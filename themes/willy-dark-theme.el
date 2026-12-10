;;; willy-dark-theme.el --- Authentic Acme-inspired nocturnal dark theme -*- lexical-binding: t; no-byte-compile: t; -*-

;; Copyright (C) 2026 Ian S. Pringle
;; Author: Ian S. Pringle
;; Keywords: faces, themes
;; URL: https://github.com/ispringle/minimal-emacs.d

;;; Commentary:
;; Willy Dark — The nocturnal companion to Willy Light.
;; Preserves the Acme philosophy with deep slate and dark-teal window tags.

;;; Code:

(deftheme willy-dark
  "Authentic Acme-inspired dark theme with ink-on-paper typography.")

(let ((class '((class color) (min-colors 89)))
      ;; Palette
      (bg              "#1e2022")  ; Deep slate canvas
      (bg-alt          "#26292d")  ; Gutter / inactive background
      (bg-subtle       "#31353a")  ; Subtle row highlight / borders
      (bg-selection    "#3c442c")  ; Nocturnal Button-2 action highlight (olive-khaki)
      (bg-plumb        "#223c4a")  ; Nocturnal Button-3 plumb highlight (teal-slate)
      (bg-match        "#2d5568")  ; Vibrant match highlight

      ;; Modeline / Window Tags
      (tag-bg          "#233338")  ; Acme night window tag
      (tag-fg          "#d4f4fa")  ; Icy aqua text
      (tag-border      "#3a4e54")  ; Tag border
      (tag-inact-bg    "#222426")  ; Inactive window tag
      (tag-inact-fg    "#788286")  ; Inactive tag text

      ;; Text & Inks
      (fg              "#eae8dc")  ; Warm bone parchment
      (fg-muted        "#98988a")  ; Muted pencil
      (fg-faint        "#66665c")  ; Faint margin text
      (ink-navy        "#9cc8ec")  ; Soft celestial blue (functions)
      (ink-green       "#8ec48e")  ; Pale sage green (strings)
      (ink-clay        "#e6a87c")  ; Terracotta sand (constants, numbers)
      (ink-steel       "#a4c2d4")  ; Soft steel (types, classes)
      (ink-crimson     "#e67878")  ; Coral crimson (errors)

      ;; Diffs
      (diff-add-bg     "#18301c")
      (diff-add-fg     "#8ec48e")
      (diff-del-bg     "#361818")
      (diff-del-fg     "#e67878")
      (diff-change-bg  "#1c2c3e")
      (diff-change-fg  "#9cc8ec"))

  (custom-theme-set-faces
   'willy-dark

   ;; --- Core UI ---
   `(default ((,class (:background ,bg :foreground ,fg))))
   `(cursor ((,class (:background ,fg :foreground ,bg))))
   `(fringe ((,class (:background ,bg :foreground ,fg-faint))))
   `(region ((,class (:background ,bg-selection :foreground ,fg :extend t))))
   `(highlight ((,class (:background ,bg-plumb :foreground ,fg))))
   `(secondary-selection ((,class (:background ,bg-selection :extend t))))
   `(shadow ((,class (:foreground ,fg-muted))))
   `(minibuffer-prompt ((,class (:foreground ,ink-navy :weight bold))))
   `(link ((,class (:foreground ,ink-navy :underline t))))
   `(link-visited ((,class (:foreground ,ink-steel :underline t))))
   `(button ((,class (:inherit link :weight bold))))
   `(escape-glyph ((,class (:foreground ,ink-clay))))
   `(homoglyph ((,class (:foreground ,ink-clay))))
   `(error ((,class (:foreground ,ink-crimson :weight bold))))
   `(warning ((,class (:foreground ,ink-clay :weight bold))))
   `(success ((,class (:foreground ,ink-green :weight bold))))

   ;; --- Window Divider & Borders ---
   `(window-divider ((,class (:foreground ,tag-border))))
   `(window-divider-first-pixel ((,class (:foreground ,tag-border))))
   `(window-divider-last-pixel ((,class (:foreground ,tag-border))))
   `(vertical-border ((,class (:foreground ,tag-border))))

   ;; --- Acme Window Tag (Modeline) ---
   `(mode-line ((,class (:background ,tag-bg :foreground ,tag-fg
                         :box (:line-width -1 :color ,tag-border)
                         :weight normal))))
   `(mode-line-inactive ((,class (:background ,tag-inact-bg :foreground ,tag-inact-fg
                                  :box (:line-width -1 :color ,bg-subtle)
                                  :weight normal))))
   `(mode-line-buffer-id ((,class (:foreground ,tag-fg :weight bold))))
   `(mode-line-emphasis ((,class (:foreground ,ink-navy :weight bold))))
   `(mode-line-highlight ((,class (:background ,bg-match :foreground ,tag-fg))))
   `(header-line ((,class (:background ,tag-bg :foreground ,tag-fg
                           :box (:line-width -1 :color ,tag-border)))))

   ;; --- Line Numbers ---
   `(line-number ((,class (:background ,bg-alt :foreground ,fg-faint))))
   `(line-number-current-line ((,class (:background ,bg :foreground ,fg :weight bold))))

   ;; --- Search ---
   `(isearch ((,class (:background ,bg-match :foreground ,fg :weight bold))))
   `(isearch-fail ((,class (:background ,diff-del-bg :foreground ,diff-del-fg))))
   `(lazy-highlight ((,class (:background ,bg-plumb :foreground ,fg))))
   `(match ((,class (:background ,bg-match :foreground ,fg :weight bold))))

   ;; --- Font-Lock ---
   `(font-lock-comment-face ((,class (:foreground ,fg-muted :slant italic))))
   `(font-lock-comment-delimiter-face ((,class (:foreground ,fg-faint :slant italic))))
   `(font-lock-doc-face ((,class (:foreground ,fg-muted :slant italic))))
   `(font-lock-string-face ((,class (:foreground ,ink-green))))
   `(font-lock-keyword-face ((,class (:foreground ,fg :weight bold))))
   `(font-lock-builtin-face ((,class (:foreground ,ink-navy :weight bold))))
   `(font-lock-function-name-face ((,class (:foreground ,ink-navy :weight bold))))
   `(font-lock-variable-name-face ((,class (:foreground ,fg))))
   `(font-lock-constant-face ((,class (:foreground ,ink-clay))))
   `(font-lock-type-face ((,class (:foreground ,ink-steel))))
   `(font-lock-preprocessor-face ((,class (:foreground ,ink-clay :weight bold))))
   `(font-lock-warning-face ((,class (:inherit warning))))
   `(font-lock-negation-char-face ((,class (:weight bold))))

   ;; --- Tree-Sitter ---
   `(treesit-font-lock-keyword-face ((,class (:inherit font-lock-keyword-face))))
   `(treesit-font-lock-function-face ((,class (:inherit font-lock-function-name-face))))
   `(treesit-font-lock-string-face ((,class (:inherit font-lock-string-face))))
   `(treesit-font-lock-type-face ((,class (:inherit font-lock-type-face))))
   `(treesit-font-lock-property-face ((,class (:foreground ,fg))))
   `(treesit-font-lock-variable-face ((,class (:foreground ,fg))))

   ;; --- Vertico & Consult ---
   `(vertico-current ((,class (:background ,tag-bg :foreground ,tag-fg :weight bold :extend t))))
   `(vertico-group-title ((,class (:foreground ,fg-muted :slant italic :weight bold))))
   `(vertico-group-separator ((,class (:foreground ,bg-subtle))))
   `(orderless-match-face-0 ((,class (:foreground ,ink-navy :weight bold :underline t))))
   `(orderless-match-face-1 ((,class (:foreground ,ink-clay :weight bold))))
   `(orderless-match-face-2 ((,class (:foreground ,ink-green :weight bold))))
   `(orderless-match-face-3 ((,class (:foreground ,ink-steel :weight bold))))
   `(consult-preview-line ((,class (:background ,bg-selection :extend t))))
   `(consult-preview-match ((,class (:inherit isearch))))

   ;; --- Corfu ---
   `(corfu-default ((,class (:background ,bg-alt :foreground ,fg
                             :box (:line-width 1 :color ,tag-border)))))
   `(corfu-current ((,class (:background ,tag-bg :foreground ,tag-fg :weight bold))))
   `(corfu-bar ((,class (:background ,fg-faint))))
   `(corfu-border ((,class (:background ,tag-border))))

   ;; --- Marginalia ---
   `(marginalia-documentation ((,class (:foreground ,fg-muted :slant italic))))
   `(marginalia-key ((,class (:foreground ,ink-clay :weight bold))))
   `(marginalia-type ((,class (:foreground ,ink-steel))))
   `(marginalia-value ((,class (:foreground ,fg-muted))))
   `(marginalia-file-name ((,class (:foreground ,fg))))
   `(marginalia-file-owner ((,class (:foreground ,fg-faint))))

   ;; --- Magit & Diffs ---
   `(diff-added ((,class (:background ,diff-add-bg :foreground ,diff-add-fg :extend t))))
   `(diff-removed ((,class (:background ,diff-del-bg :foreground ,diff-del-fg :extend t))))
   `(diff-changed ((,class (:background ,diff-change-bg :foreground ,diff-change-fg :extend t))))
   `(diff-refine-added ((,class (:background "#204626" :foreground ,diff-add-fg :weight bold))))
   `(diff-refine-removed ((,class (:background "#4e2424" :foreground ,diff-del-fg :weight bold))))
   `(diff-header ((,class (:background ,tag-bg :foreground ,tag-fg :weight bold))))
   `(diff-file-header ((,class (:background ,bg-alt :foreground ,ink-navy :weight bold))))
   `(diff-hunk-header ((,class (:background ,bg-subtle :foreground ,fg-muted :slant italic))))
   `(magit-section-highlight ((,class (:background ,bg-alt :extend t))))
   `(magit-section-heading ((,class (:foreground ,fg :weight bold))))
   `(magit-branch-local ((,class (:foreground ,ink-navy :weight bold))))
   `(magit-branch-remote ((,class (:foreground ,ink-green :slant italic))))
   `(magit-tag ((,class (:foreground ,ink-clay :weight bold))))
   `(magit-hash ((,class (:foreground ,fg-muted))))

   ;; --- Diff-hl ---
   `(diff-hl-insert ((,class (:background ,ink-green :foreground ,ink-green))))
   `(diff-hl-delete ((,class (:background ,ink-crimson :foreground ,ink-crimson))))
   `(diff-hl-change ((,class (:background ,ink-steel :foreground ,ink-steel))))

   ;; --- Eglot & Eldoc-Box ---
   `(flymake-error ((,class (:underline (:style wave :color ,ink-crimson)))))
   `(flymake-warning ((,class (:underline (:style wave :color ,ink-clay)))))
   `(flymake-note ((,class (:underline (:style wave :color ,ink-steel)))))
   `(eldoc-box-body ((,class (:background ,bg-alt :foreground ,fg
                              :box (:line-width 1 :color ,tag-border)))))
   `(eldoc-box-border ((,class (:background ,tag-border))))

   ;; --- Terminal (Ghostel / ANSI Colors) ---
   `(ansi-color-black ((,class (:background ,bg-alt :foreground ,bg-alt))))
   `(ansi-color-red ((,class (:background ,ink-crimson :foreground ,ink-crimson))))
   `(ansi-color-green ((,class (:background ,ink-green :foreground ,ink-green))))
   `(ansi-color-yellow ((,class (:background ,ink-clay :foreground ,ink-clay))))
   `(ansi-color-blue ((,class (:background ,ink-navy :foreground ,ink-navy))))
   `(ansi-color-magenta ((,class (:background ,ink-steel :foreground ,ink-steel))))
   `(ansi-color-cyan ((,class (:background "#56a0ae" :foreground "#56a0ae"))))
   `(ansi-color-white ((,class (:background ,fg :foreground ,fg))))
   `(ansi-color-bright-black ((,class (:background ,fg-muted :foreground ,fg-muted))))
   `(ansi-color-bright-white ((,class (:background ,fg :foreground ,fg))))

   ;; --- Pilish & Markdown ---
   `(markdown-header-face-1 ((,class (:foreground ,fg :weight bold :underline t))))
   `(markdown-header-face-2 ((,class (:foreground ,ink-navy :weight bold))))
   `(markdown-header-face-3 ((,class (:foreground ,ink-steel :weight bold))))
   `(markdown-code-face ((,class (:background ,bg-alt :extend t))))
   `(markdown-pre-face ((,class (:background ,bg-alt :extend t))))
   `(markdown-inline-code-face ((,class (:background ,bg-alt :foreground ,ink-clay))))
   `(markdown-blockquote-face ((,class (:foreground ,fg-muted :slant italic))))
   `(markdown-table-face ((,class (:foreground ,fg))))

   ;; --- Org Mode ---
   `(org-level-1 ((,class (:foreground ,fg :weight bold :underline t))))
   `(org-level-2 ((,class (:foreground ,ink-navy :weight bold))))
   `(org-level-3 ((,class (:foreground ,ink-steel :weight bold))))
   `(org-block ((,class (:background ,bg-alt :extend t))))
   `(org-code ((,class (:background ,bg-alt :foreground ,ink-clay))))
   `(org-table ((,class (:foreground ,fg))))
   `(org-document-title ((,class (:foreground ,fg :weight bold :height 1.2))))
   `(org-document-info ((,class (:foreground ,fg-muted))))
   `(org-todo ((,class (:foreground ,ink-crimson :weight bold))))
   `(org-done ((,class (:foreground ,ink-green :weight bold))))

   ;; --- Which-Key ---
   `(which-key-key-face ((,class (:foreground ,ink-clay :weight bold))))
   `(which-key-separator-face ((,class (:foreground ,fg-faint))))
   `(which-key-command-description-face ((,class (:foreground ,fg))))
   `(which-key-group-description-face ((,class (:foreground ,ink-navy :slant italic))))))

(when (and (boundp 'custom-theme-load-path) load-file-name)
  (add-to-list 'custom-theme-load-path
               (file-name-as-directory (file-name-directory load-file-name))))

(provide-theme 'willy-dark)
;;; willy-dark-theme.el ends here
