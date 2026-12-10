;;; gbible.el --- Greek/English Bible study tool with interlinear overlays -*- lexical-binding: t -*-

;; Author: you
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: greek, bible, interlinear, languages
;; URL: https://github.com/yourname/gbible

;;; Commentary:
;;
;; gbible is an Emacs package for studying the Greek New Testament with
;; morphological data, Strong's lexicon, and toggle-able interlinear overlays.
;;
;; Quick start:
;;   1. Build the database: python3 build-db-offline.py   (or build-db.py for full data)
;;   2. (setq gbible-db-path "/path/to/gbible.db")
;;   3. M-x gbible-open
;;
;; Key bindings in gbible-mode:
;;   SPC / n     next verse
;;   p           previous verse
;;   i           toggle interlinear overlay (gloss above each word)
;;   l           toggle lemma overlay
;;   m           toggle morphology overlay
;;   s           lookup Strong's entry for word at point
;;   x           show cross-references for word at point (by lemma)
;;   g           go to reference (prompts book chapter:verse)
;;   q           quit / bury buffer
;;   ?           show help

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xref)

;;;; ── Customisation ────────────────────────────────────────────────────────

(defgroup gbible nil
  "Greek New Testament study tool."
  :group 'applications
  :prefix "gbible-")

(defcustom gbible-db-path
  (expand-file-name "gbible.db" (file-name-directory (or load-file-name buffer-file-name ".")))
  "Path to the gbible SQLite database built by build-db.py."
  :type 'file
  :group 'gbible)

(defcustom gbible-gloss-face 'gbible-gloss-face
  "Face used for interlinear gloss overlays."
  :type 'face
  :group 'gbible)

(defcustom gbible-lemma-face 'gbible-lemma-face
  "Face used for lemma overlays."
  :type 'face
  :group 'gbible)

(defcustom gbible-morph-face 'gbible-morph-face
  "Face used for morphology overlays."
  :type 'face
  :group 'gbible)

(defcustom gbible-verse-num-face 'gbible-verse-num-face
  "Face for verse numbers."
  :type 'face
  :group 'gbible)

(defcustom gbible-word-face 'gbible-word-face
  "Face for Greek words."
  :type 'face
  :group 'gbible)

(defcustom gbible-highlight-face 'gbible-highlight-face
  "Face for the word at point."
  :type 'face
  :group 'gbible)

;;;; ── Faces ────────────────────────────────────────────────────────────────

(defface gbible-gloss-face
  '((t :foreground "#7aa2f7" :height 0.75 :slant italic))
  "Face for English gloss above Greek words.")

(defface gbible-lemma-face
  '((t :foreground "#9ece6a" :height 0.75))
  "Face for lemma overlays.")

(defface gbible-morph-face
  '((t :foreground "#e0af68" :height 0.7 :slant italic))
  "Face for morphology overlays.")

(defface gbible-verse-num-face
  '((t :foreground "#565f89" :weight bold))
  "Face for verse numbers.")

(defface gbible-word-face
  '((t :foreground "#c0caf5"))
  "Face for Greek words in the buffer.")

(defface gbible-highlight-face
  '((t :background "#2d3f76" :weight bold))
  "Face for the word currently at point.")

(defface gbible-strongs-num-face
  '((t :foreground "#bb9af7" :height 0.7))
  "Face for Strong's numbers.")

;;;; ── State ────────────────────────────────────────────────────────────────

(defvar-local gbible--book    64  "Current book number.")
(defvar-local gbible--chapter  1  "Current chapter.")
(defvar-local gbible--verse    1  "Current verse.")
(defvar-local gbible--overlay-gloss  nil "Gloss overlays active?")
(defvar-local gbible--overlay-lemma  nil "Lemma overlays active?")
(defvar-local gbible--overlay-morph  nil "Morph overlays active?")
(defvar-local gbible--highlight-ov   nil "Current word highlight overlay.")

;;;; ── SQLite abstraction ───────────────────────────────────────────────────

(defvar gbible--db nil "SQLite database connection (Emacs 29+ built-in).")

(defun gbible--db ()
  "Return the open database connection, opening it if necessary."
  (unless (and gbible--db (sqlitep gbible--db))
    (unless (file-readable-p gbible-db-path)
      (error "gbible: database not found at %s. Run build-db.py first" gbible-db-path))
    (setq gbible--db (sqlite-open gbible-db-path)))
  gbible--db)

(defun gbible--query (sql &rest args)
  "Run SQL with ARGS against the gbible database, return list of rows."
  (sqlite-select (gbible--db) sql args))

(defun gbible--query1 (sql &rest args)
  "Like `gbible--query' but return only the first row."
  (car (apply #'gbible--query sql args)))

;;;; ── Data access ─────────────────────────────────────────────────────────

(defun gbible-books ()
  "Return alist of (name . book_num) for all books."
  (mapcar (lambda (r) (cons (car r) (cadr r)))
          (gbible--query "SELECT name, book_num FROM books ORDER BY book_num")))

(defun gbible-verse-words (book chapter verse)
  "Return list of word plists for BOOK CHAPTER VERSE."
  (mapcar (lambda (r)
            (list :word_form   (nth 0 r)
                  :lemma       (nth 1 r)
                  :pos_code    (nth 2 r)
                  :parsing     (nth 3 r)
                  :morph_short (nth 4 r)
                  :gloss       (nth 5 r)
                  :strongs_num (nth 6 r)
                  :word_pos    (nth 7 r)))
          (gbible--query
           "SELECT word_form, lemma, pos_code, parsing, morph_short,
                   gloss, strongs_num, word_pos
            FROM greek_words
            WHERE book_num=? AND chapter=? AND verse=?
            ORDER BY word_pos"
           book chapter verse)))

(defun gbible-strongs (num)
  "Return plist for Strong's number NUM."
  (when-let ((r (gbible--query1
                 "SELECT strongs_num, lemma, translit, pronunciation,
                         definition, kjv_usage, derivation
                  FROM strongs_greek WHERE strongs_num=?" num)))
    (list :num          (nth 0 r)
          :lemma        (nth 1 r)
          :translit     (nth 2 r)
          :pronunciation (nth 3 r)
          :definition   (nth 4 r)
          :kjv_usage    (nth 5 r)
          :derivation   (nth 6 r))))

(defun gbible-crossrefs (lemma)
  "Return list of (book_abbrev chapter verse word_form morph_short) for LEMMA."
  (gbible--query
   "SELECT book_abbrev, chapter, verse, word_form, morph_short
    FROM crossrefs WHERE lemma=?
    ORDER BY book_num, chapter, verse"
   lemma))

(defun gbible-max-chapter (book)
  "Return the highest chapter number for BOOK."
  (or (caar (gbible--query
             "SELECT MAX(chapter) FROM greek_words WHERE book_num=?" book))
      1))

(defun gbible-max-verse (book chapter)
  "Return the highest verse number for BOOK CHAPTER."
  (or (caar (gbible--query
             "SELECT MAX(verse) FROM greek_words WHERE book_num=? AND chapter=?"
             book chapter))
      1))

(defun gbible-book-name (book-num)
  (or (caar (gbible--query "SELECT name FROM books WHERE book_num=?" book-num))
      (number-to-string book-num)))

;;;; ── Buffer rendering ────────────────────────────────────────────────────

(defun gbible--render-verse (book chapter verse)
  "Render BOOK CHAPTER VERSE into the current buffer.
Words are written space-separated.  Annotation overlays (after-string)
are applied by `gbible--apply-overlays' and appear below each word."
  (let ((words (gbible-verse-words book chapter verse))
        (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "%s %d:%d\n\n" (gbible-book-name book) chapter verse)
                        'face 'gbible-verse-num-face
                        'gbible-header t))
    (dolist (word words)
      (insert (propertize (plist-get word :word_form)
                          'face      'gbible-word-face
                          'gbible-word word))
      (insert " "))
    (insert "\n\n")
    (insert (propertize
             "[i]nterlinear  [l]emma  [m]orph  [s]trong's  [x]refs  [g]oto  [?]help"
             'face '(:foreground "#565f89" :height 0.8)
             'gbible-status t))
    (goto-char (or (text-property-any (point-min) (point-max) 'gbible-word t)
                   (point-min)))))

(defun gbible--refresh ()
  "Re-render current verse and restore any active annotation overlays."
  (gbible--render-verse gbible--book gbible--chapter gbible--verse)
  (when gbible--overlay-gloss (gbible--apply-overlays :gloss      'gbible-gloss-face))
  (when gbible--overlay-lemma (gbible--apply-overlays :lemma      'gbible-lemma-face))
  (when gbible--overlay-morph (gbible--apply-overlays :morph_short 'gbible-morph-face)))

;;;; ── Overlay machinery ───────────────────────────────────────────────────
;; Each word gets an `after-string' overlay built from all active layers,
;; so annotations appear directly below the Greek word in reading order.

(defun gbible--build-after-string (word)
  "Return the after-string for WORD combining all active annotation layers."
  (let (lines)
    (when gbible--overlay-gloss
      (when-let ((v (plist-get word :gloss)))
        (push (propertize v 'face 'gbible-gloss-face) lines)))
    (when gbible--overlay-lemma
      (when-let ((v (plist-get word :lemma)))
        (push (propertize v 'face 'gbible-lemma-face) lines)))
    (when gbible--overlay-morph
      (when-let ((v (plist-get word :morph_short)))
        (push (propertize v 'face 'gbible-morph-face) lines)))
    (when lines
      (concat "\n" (string-join (nreverse lines) "\n") " "))))

(defun gbible--apply-overlays (&rest _)
  "Add per-word after-string overlays for all currently active layers."
  (save-excursion
    (goto-char (point-min))
    (while (< (point) (point-max))
      (when-let* ((word (get-text-property (point) 'gbible-word))
                  (end  (next-single-property-change (point) 'gbible-word nil (point-max)))
                  (ann  (gbible--build-after-string word)))
        (let ((ov (make-overlay (1- end) end)))
          (overlay-put ov 'gbible-annotation t)
          (overlay-put ov 'after-string ann)))
      (goto-char (or (next-single-property-change (point) 'gbible-word nil (point-max))
                     (point-max))))))

(defun gbible--remove-overlays (&rest _)
  "Remove all gbible annotation overlays."
  (remove-overlays (point-min) (point-max) 'gbible-annotation t))

(defun gbible--toggle-layer (layer _prop _face)
  "Toggle annotation layer LAYER and rebuild overlays."
  (let ((var (intern (format "gbible--overlay-%s" layer))))
    (set var (not (symbol-value var)))
    (gbible--remove-overlays)
    (when (or gbible--overlay-gloss gbible--overlay-lemma gbible--overlay-morph)
      (gbible--apply-overlays))
    (message "gbible: %s %s" layer (if (symbol-value var) "on" "off"))))

(defun gbible--overlay-tag (&rest _) nil)



;;;; ── Word-at-point ───────────────────────────────────────────────────────

(defun gbible--word-at-point ()
  "Return the gbible word plist for the word at point, or nil."
  (get-text-property (point) 'gbible-word))

(defun gbible--highlight-word-at-point ()
  "Highlight the word at point."
  (when gbible--highlight-ov
    (delete-overlay gbible--highlight-ov)
    (setq gbible--highlight-ov nil))
  (when-let* ((word (gbible--word-at-point))
              (start (point))
              (end   (or (next-single-property-change start 'gbible-word)
                         (point-max))))
    (setq gbible--highlight-ov (make-overlay start end))
    (overlay-put gbible--highlight-ov 'face 'gbible-highlight-face)))

;;;; ── Word navigation ────────────────────────────────────────────────────

(defun gbible--word-start-at-or-after (pos)
  "Return position of the gbible-word property at or after POS, or nil."
  (if (get-text-property pos 'gbible-word)
      pos
    (text-property-any pos (point-max) 'gbible-word t)))

(defun gbible-forward-word ()
  "Move point to the next Greek word."
  (interactive)
  ;; If on a word, skip to its end first; then find the next word start.
  (let* ((here (point))
         (end  (if (get-text-property here 'gbible-word)
                   (next-single-property-change here 'gbible-word nil (point-max))
                 here))
         (next (text-property-any end (point-max) 'gbible-word t)))
    (if next (goto-char next)
      (message "gbible: last word"))))

(defun gbible-backward-word ()
  "Move point to the previous Greek word."
  (interactive)
  (let* ((here  (point))
         ;; Step to before current word (or before point if already between words)
         (limit (if (get-text-property here 'gbible-word)
                    (previous-single-property-change here 'gbible-word nil (point-min))
                  here))
         ;; Find the end of the previous word region, then its start
         (prev-end   (when (> limit (point-min))
                       (previous-single-property-change limit 'gbible-word nil (point-min))))
         (prev-start (when prev-end
                       (if (get-text-property prev-end 'gbible-word)
                           prev-end
                         (and (> prev-end (point-min))
                              (previous-single-property-change
                               prev-end 'gbible-word nil (point-min)))))))
    (if (and prev-start (get-text-property prev-start 'gbible-word))
        (goto-char prev-start)
      (message "gbible: first word"))))

(defun gbible--snap-to-word ()
  "If point is not on a gbible-word, move forward to the nearest one."
  (unless (get-text-property (point) 'gbible-word)
    (when-let ((next (text-property-any (point) (point-max) 'gbible-word t)))
      (goto-char next))))



(defun gbible--eldoc-function (cb)
  "Eldoc backend: show morphology + gloss for word at point."
  (when-let ((word (gbible--word-at-point)))
    (let* ((form   (plist-get word :word_form))
           (lemma  (plist-get word :lemma))
           (morph  (plist-get word :morph_short))
           (gloss  (plist-get word :gloss))
           (snum   (plist-get word :strongs_num))
           (msg    (concat
                    (propertize form 'face 'gbible-word-face)
                    "  "
                    (propertize (or lemma "") 'face 'gbible-lemma-face)
                    "  "
                    (propertize (or morph "") 'face 'gbible-morph-face)
                    (when gloss (concat "  "" gloss """))
                    (when snum
                      (propertize (format "  G%d" snum)
                                  'face 'gbible-strongs-num-face)))))
      (funcall cb msg)))
  ;; returning nil falls through to other backends
  nil)

;;;; ── Interactive commands ────────────────────────────────────────────────

(defun gbible-next-verse ()
  "Move to the next verse."
  (interactive)
  (let* ((max-v (gbible-max-verse gbible--book gbible--chapter))
         (max-c (gbible-max-chapter gbible--book)))
    (cond
     ((< gbible--verse max-v)
      (cl-incf gbible--verse))
     ((< gbible--chapter max-c)
      (cl-incf gbible--chapter)
      (setq gbible--verse 1))
     (t (message "gbible: end of book"))))
  (gbible--refresh))

(defun gbible-prev-verse ()
  "Move to the previous verse."
  (interactive)
  (cond
   ((> gbible--verse 1)
    (cl-decf gbible--verse))
   ((> gbible--chapter 1)
    (cl-decf gbible--chapter)
    (setq gbible--verse (gbible-max-verse gbible--book gbible--chapter)))
   (t (message "gbible: beginning of book")))
  (gbible--refresh))

(defun gbible-toggle-gloss ()
  "Toggle English gloss interlinear overlay."
  (interactive)
  (gbible--toggle-layer "gloss" :gloss gbible-gloss-face))

(defun gbible-toggle-lemma ()
  "Toggle lemma overlay."
  (interactive)
  (gbible--toggle-layer "lemma" :lemma gbible-lemma-face))

(defun gbible-toggle-morph ()
  "Toggle morphology overlay."
  (interactive)
  (gbible--toggle-layer "morph" :morph_short gbible-morph-face))

(defun gbible-lookup-strongs ()
  "Show Strong's entry for the word at point."
  (interactive)
  (if-let* ((word (gbible--word-at-point))
            (snum (plist-get word :strongs_num))
            (entry (gbible-strongs snum)))
      (gbible--show-strongs entry)
    (message "gbible: no Strong's number for word at point")))

(defun gbible--show-strongs (entry)
  "Display ENTRY in a dedicated help buffer."
  (let ((buf (get-buffer-create "*gbible Strong's*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "G%d — %s  (%s)  /%s/\n\n"
                                    (plist-get entry :num)
                                    (plist-get entry :lemma)
                                    (or (plist-get entry :translit) "")
                                    (or (plist-get entry :pronunciation) ""))
                            'face '(:weight bold :height 1.1)))
        (when-let ((def (plist-get entry :definition)))
          (insert (propertize "Definition\n" 'face '(:weight bold)))
          (insert def "\n\n"))
        (when-let ((kjv (plist-get entry :kjv_usage)))
          (insert (propertize "KJV usage\n" 'face '(:weight bold)))
          (insert kjv "\n\n"))
        (when-let ((deriv (plist-get entry :derivation)))
          (insert (propertize "Derivation\n" 'face '(:weight bold)))
          (insert deriv "\n"))
        (special-mode)))
    (display-buffer buf '(display-buffer-below-selected
                          (window-height . 12)))))

(defun gbible-crossrefs-at-point ()
  "Show all occurrences of the lemma at point."
  (interactive)
  (if-let* ((word  (gbible--word-at-point))
            (lemma (plist-get word :lemma))
            (refs  (gbible-crossrefs lemma)))
      (gbible--show-crossrefs lemma refs)
    (message "gbible: no cross-references found")))

(defun gbible--show-crossrefs (lemma refs)
  "Display REFS for LEMMA in a cross-reference buffer."
  (let ((buf (get-buffer-create "*gbible Cross-refs*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "Cross-references for: %s  (%d occurrences)\n\n"
                                    lemma (length refs))
                            'face '(:weight bold)))
        (dolist (ref refs)
          (cl-destructuring-bind (abbrev ch vs form morph) ref
            (let ((ref-str (format "%s %d:%d" abbrev ch vs))
                  (bnum (caar (gbible--query "SELECT book_num FROM books WHERE abbrev=?" abbrev))))
              (insert-button
               ref-str
               'action (lambda (_b)
                         (gbible-goto-reference bnum ch vs))
               'face 'link
               'follow-link t)
              (insert (format "  %s  %s\n" form (or morph ""))))))
        (special-mode)
        (goto-char (point-min))))
    (display-buffer buf '(display-buffer-below-selected
                          (window-height . 15)))))

(defun gbible-goto-reference (book chapter verse)
  "Navigate the gbible buffer to BOOK CHAPTER VERSE."
  (setq gbible--book book
        gbible--chapter chapter
        gbible--verse verse)
  (gbible--refresh)
  (pop-to-buffer (current-buffer)))

(defun gbible-goto ()
  "Interactively navigate to a reference (e.g. \"John 1:1\")."
  (interactive)
  (let* ((books (gbible-books))
         (book-name (completing-read "Book: " (mapcar #'car books) nil t))
         (book-num  (cdr (assoc book-name books)))
         (ref-str   (read-string (format "%s chapter:verse: " book-name)))
         (parts     (split-string ref-str "[: ]"))
         (ch        (string-to-number (or (nth 0 parts) "1")))
         (vs        (string-to-number (or (nth 1 parts) "1"))))
    (gbible-goto-reference book-num ch vs)))

(defun gbible-help ()
  "Show gbible key binding help."
  (interactive)
  (message (concat "gbible keys: "
                   "SPC/n=next  p=prev  "
                   "i=gloss  l=lemma  m=morph  "
                   "s=Strong's  x=xrefs  g=goto  q=quit")))

;;;; ── Mode definition ─────────────────────────────────────────────────────

(defvar gbible-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC")   #'gbible-next-verse)
    (define-key map (kbd "n")     #'gbible-next-verse)
    (define-key map (kbd "p")     #'gbible-prev-verse)
    (define-key map (kbd "i")     #'gbible-toggle-gloss)
    (define-key map (kbd "l")     #'gbible-toggle-lemma)
    (define-key map (kbd "m")     #'gbible-toggle-morph)
    (define-key map (kbd "s")     #'gbible-lookup-strongs)
    (define-key map (kbd "x")     #'gbible-crossrefs-at-point)
    (define-key map (kbd "g")     #'gbible-goto)
    (define-key map (kbd "q")     #'bury-buffer)
    (define-key map (kbd "?")     #'gbible-help)
    (define-key map (kbd "f")         #'gbible-forward-word)
    (define-key map (kbd "b")         #'gbible-backward-word)
    (define-key map (kbd "<right>")   #'gbible-forward-word)
    (define-key map (kbd "<left>")    #'gbible-backward-word)
    map)
  "Keymap for `gbible-mode'.")

(define-derived-mode gbible-mode special-mode "gbible"
  "Major mode for reading the Greek New Testament with interlinear overlays.

\\{gbible-mode-map}"
  ;; Make buffer read-only (overlays and text-props are applied programmatically)
  (setq buffer-read-only t)
  (setq-local word-wrap nil)
  ;; Eldoc
  (add-hook 'eldoc-documentation-functions #'gbible--eldoc-function nil t)
  (eldoc-mode 1)
  ;; Snap to nearest word and highlight on any motion
  (add-hook 'post-command-hook #'gbible--snap-to-word nil t)
  (add-hook 'post-command-hook #'gbible--highlight-word-at-point nil t)
  ;; Visual line mode for long verses
  (visual-line-mode 1))

;;;; ── Entry point ─────────────────────────────────────────────────────────

;;;###autoload
(defun gbible-open (&optional book chapter verse)
  "Open the gbible buffer at BOOK CHAPTER VERSE (defaults to John 1:1)."
  (interactive)
  (let ((buf (get-buffer-create "*gbible*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'gbible-mode)
        (gbible-mode))
      (setq gbible--book    (or book    64)
            gbible--chapter (or chapter  1)
            gbible--verse   (or verse    1))
      (gbible--refresh))
    (switch-to-buffer buf)))

;;;###autoload
(defun gbible-open-at (reference)
  "Open gbible at REFERENCE string like \"John 1:1\" or \"Ro 1:1\"."
  (interactive "sOpen at (e.g. John 1:1): ")
  ;; Try to parse "Book Ch:Vs" or "Book Ch Vs"
  (let* ((parts   (split-string (string-trim reference) "[ :]"))
         (book-str (car parts))
         (ch       (string-to-number (or (nth 1 parts) "1")))
         (vs       (string-to-number (or (nth 2 parts) "1")))
         (books    (gbible-books))
         ;; Match full name or abbreviation (case-insensitive)
         (book-num (or (cdr (cl-find-if
                             (lambda (cell)
                               (string-match-p
                                (regexp-quote book-str)
                                (car cell)))
                             books))
                       (caar (gbible--query
                              "SELECT book_num FROM books WHERE abbrev=?"
                              book-str))
                       64)))
    (gbible-open book-num ch vs)))

(provide 'gbible)

;; Load the database builder so M-x gbible-build-db is available after
;; a single (require 'gbible).  The nil t args make this a soft require —
;; gbible.el still loads fine if gbible-build.el is absent.
(require 'gbible-build nil t)

;;; gbible.el ends here
