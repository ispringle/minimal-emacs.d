;;; willy-light-theme.el --- Authentic Acme-inspired light theme -*- lexical-binding: t; no-byte-compile: t; -*-

;; Copyright (C) 2026 Ian S. Pringle
;; Author: Ian S. Pringle
;; Keywords: faces, themes
;; URL: https://github.com/ispringle/minimal-emacs.d

;;; Commentary:
;; Willy Light — A loving nod to Rob Pike's Plan 9 Acme editor.
;; Named after Wile E. Coyote and his affinity for ACME products.
;;
;; Design Philosophy:
;; - Authentic palette: Parchment yellow (#ffffea), pale aqua window tags (#eaffff),
;;   and khaki/plumb action highlights (#eeee9e / #bfefff).
;; - "Ink on Paper" typography: Restrained, literary syntax coloring rather than
;;   the garish neon syntax of modern IDEs.
;; - Full modern coverage: Tailored for Emacs 29/30 tree-sitter, Vertico, Corfu,
;;   Orderless, Magit, Eglot, Ghostel, and Pilish.

;;; Code:

(deftheme willy-light
  "Authentic Acme-inspired light theme with ink-on-paper typography.")

(let ((class '((class color) (min-colors 89)))
      ;; Palette
      (bg              "#ffffea")  ; Acme canvas parchment
      (bg-alt          "#f6f6dc")  ; Gutter / inactive background
      (bg-subtle       "#eeeece")  ; Subtle row highlight / borders
      (bg-selection    "#eeee9e")  ; Acme Button-2 action highlight (khaki)
      (bg-plumb        "#bfefff")  ; Acme Button-3 plumb / search highlight (aqua sky)
      (bg-match        "#9eeeee")  ; Vibrant match highlight

      ;; Modeline / Window Tags
      (tag-bg          "#eaffff")  ; Acme window tag aqua
      (tag-fg          "#001824")  ; Dark tag text
      (tag-border      "#99aaaa")  ; Tag underline border
      (tag-inact-bg    "#f0f0dc")  ; Inactive window tag
      (tag-inact-fg    "#777766")  ; Inactive tag text

      ;; Text & Inks
      (fg              "#111111")  ; Charcoal black ink
      (fg-muted        "#6c6c68")  ; Neutral pencil graphite (comments, zero olive tint)
      (fg-faint        "#999988")  ; Faint margin text
      (ink-navy        "#0b2545")  ; Prussian navy ink (functions)
      (ink-string      "#4a321e")  ; Warm walnut / espresso ink (strings, zero green clash)
      (ink-clay        "#853800")  ; Terracotta / amber ink (constants, numbers)
      (ink-steel       "#1c3b57")  ; Steel ink (types, classes)
      (ink-crimson     "#9e1a1a")  ; Deep crimson ink (errors, warnings)

      ;; Diffs
      (diff-add-bg     "#e2f4e2")
      (diff-add-fg     "#165016")
      (diff-del-bg     "#fce4e4")
      (diff-del-fg     "#8a1212")
      (diff-change-bg  "#eef4ff")
      (diff-change-fg  "#0b3560"))

  (custom-theme-set-faces
   'willy-light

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
   `(success ((,class (:foreground ,diff-add-fg :weight bold))))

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

   ;; --- Line Numbers (Parchment Gutter) ---
   `(line-number ((,class (:background ,bg-alt :foreground ,fg-faint))))
   `(line-number-current-line ((,class (:background ,bg :foreground ,fg :weight bold))))

   ;; --- Search (Acme Plumb Highlighting) ---
   `(isearch ((,class (:background ,bg-match :foreground ,fg :weight bold))))
   `(isearch-fail ((,class (:background ,diff-del-bg :foreground ,diff-del-fg))))
   `(lazy-highlight ((,class (:background ,bg-plumb :foreground ,fg))))
   `(match ((,class (:background ,bg-match :foreground ,fg :weight bold))))

   ;; --- "Ink on Paper" Syntax (Font-Lock) ---
   `(font-lock-comment-face ((,class (:foreground ,fg-muted :slant italic))))
   `(font-lock-comment-delimiter-face ((,class (:foreground ,fg-faint :slant italic))))
   `(font-lock-doc-face ((,class (:foreground ,fg-muted :slant italic))))
   `(font-lock-string-face ((,class (:foreground ,ink-string))))
   `(font-lock-keyword-face ((,class (:foreground ,fg :weight bold))))
   `(font-lock-builtin-face ((,class (:foreground ,ink-navy :weight bold))))
   `(font-lock-function-name-face ((,class (:foreground ,ink-navy :weight bold))))
   `(font-lock-variable-name-face ((,class (:foreground ,fg))))
   `(font-lock-constant-face ((,class (:foreground ,ink-clay))))
   `(font-lock-type-face ((,class (:foreground ,ink-steel))))
   `(font-lock-preprocessor-face ((,class (:foreground ,ink-clay :weight bold))))
   `(font-lock-warning-face ((,class (:inherit warning))))
   `(font-lock-negation-char-face ((,class (:weight bold))))

   ;; --- Tree-Sitter Specific Faces (Emacs 29+) ---
   `(treesit-font-lock-keyword-face ((,class (:inherit font-lock-keyword-face))))
   `(treesit-font-lock-function-face ((,class (:inherit font-lock-function-name-face))))
   `(treesit-font-lock-string-face ((,class (:inherit font-lock-string-face))))
   `(treesit-font-lock-type-face ((,class (:inherit font-lock-type-face))))
   `(treesit-font-lock-property-face ((,class (:foreground ,fg))))
   `(treesit-font-lock-variable-face ((,class (:foreground ,fg))))

   ;; --- Vertico & Consult (Mini-buffer Completions) ---
   `(vertico-current ((,class (:background ,tag-bg :foreground ,tag-fg :weight bold :extend t))))
   `(vertico-group-title ((,class (:foreground ,fg-muted :slant italic :weight bold))))
   `(vertico-group-separator ((,class (:foreground ,bg-subtle))))
   `(orderless-match-face-0 ((,class (:foreground ,ink-navy :weight bold :underline t))))
   `(orderless-match-face-1 ((,class (:foreground ,ink-clay :weight bold))))
   `(orderless-match-face-2 ((,class (:foreground ,ink-string :weight bold))))
   `(orderless-match-face-3 ((,class (:foreground ,ink-steel :weight bold))))
   `(consult-preview-line ((,class (:background ,bg-selection :extend t))))
   `(consult-preview-match ((,class (:inherit isearch))))

   ;; --- Corfu (In-buffer Completion Popup) ---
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
   `(diff-refine-added ((,class (:background "#c8ecc8" :foreground ,diff-add-fg :weight bold))))
   `(diff-refine-removed ((,class (:background "#f8cccc" :foreground ,diff-del-fg :weight bold))))
   `(diff-header ((,class (:background ,tag-bg :foreground ,tag-fg :weight bold))))
   `(diff-file-header ((,class (:background ,bg-alt :foreground ,ink-navy :weight bold))))
   `(diff-hunk-header ((,class (:background ,bg-subtle :foreground ,fg-muted :slant italic))))
   `(magit-section-highlight ((,class (:background ,bg-alt :extend t))))
   `(magit-section-heading ((,class (:foreground ,fg :weight bold))))
   `(magit-branch-local ((,class (:foreground ,ink-navy :weight bold))))
   `(magit-branch-remote ((,class (:foreground ,diff-add-fg :slant italic))))
   `(magit-tag ((,class (:foreground ,ink-clay :weight bold))))
   `(magit-hash ((,class (:foreground ,fg-muted))))

   ;; --- Diff-hl (Fringe Indicators) ---
   `(diff-hl-insert ((,class (:background ,diff-add-fg :foreground ,diff-add-fg))))
   `(diff-hl-delete ((,class (:background ,ink-crimson :foreground ,ink-crimson))))
   `(diff-hl-change ((,class (:background ,ink-steel :foreground ,ink-steel))))

   ;; --- Eglot, Flymake & Eldoc-Box ---
   `(flymake-error ((,class (:underline (:style wave :color ,ink-crimson)))))
   `(flymake-warning ((,class (:underline (:style wave :color ,ink-clay)))))
   `(flymake-note ((,class (:underline (:style wave :color ,ink-steel)))))
   `(eldoc-box-body ((,class (:background ,bg-alt :foreground ,fg
                              :box (:line-width 1 :color ,tag-border)))))
   `(eldoc-box-border ((,class (:background ,tag-border))))

   ;; --- Terminal (Ghostel / ANSI Colors) ---
   `(ansi-color-black ((,class (:background ,fg :foreground ,fg))))
   `(ansi-color-red ((,class (:background ,ink-crimson :foreground ,ink-crimson))))
   `(ansi-color-green ((,class (:background ,diff-add-fg :foreground ,diff-add-fg))))
   `(ansi-color-yellow ((,class (:background ,ink-clay :foreground ,ink-clay))))
   `(ansi-color-blue ((,class (:background ,ink-navy :foreground ,ink-navy))))
   `(ansi-color-magenta ((,class (:background ,ink-steel :foreground ,ink-steel))))
   `(ansi-color-cyan ((,class (:background "#006677" :foreground "#006677"))))
   `(ansi-color-white ((,class (:background ,bg-alt :foreground ,bg-alt))))
   `(ansi-color-bright-black ((,class (:background ,fg-muted :foreground ,fg-muted))))
   `(ansi-color-bright-white ((,class (:background ,bg :foreground ,bg))))

   ;; --- Pilish & Markdown (AI Assistant) ---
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
   `(org-done ((,class (:foreground ,diff-add-fg :weight bold))))

   ;; --- Which-Key ---
   `(which-key-key-face ((,class (:foreground ,ink-clay :weight bold))))
   `(which-key-separator-face ((,class (:foreground ,fg-faint))))
   `(which-key-command-description-face ((,class (:foreground ,fg))))
   `(which-key-group-description-face ((,class (:foreground ,ink-navy :slant italic))))))

(when (and (boundp 'custom-theme-load-path) load-file-name)
  (add-to-list 'custom-theme-load-path
               (file-name-as-directory (file-name-directory load-file-name))))

(provide-theme 'willy-light)
;;; willy-light-theme.el ends here
