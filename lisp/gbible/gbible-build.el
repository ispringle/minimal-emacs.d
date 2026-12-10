;;; gbible-build.el --- Build the gbible SQLite database from MorphGNT + Strong's -*- lexical-binding: t -*-

;; Part of the gbible package.  Load gbible.el first (it defines the
;; `gbible' customisation group and `gbible-db-path').

;;; Commentary:
;;
;; Fetches MorphGNT and the Strong's Greek lexicon asynchronously and builds
;; gbible.db entirely from within Emacs — no Python, no external tools.
;;
;; All 27 NT book files are fetched in parallel; each is parsed and inserted
;; into the DB as it arrives.  Strong's + lemma-matching run once all books
;; are done.  Emacs remains responsive throughout.
;;
;; Entry points:
;;
;;   M-x gbible-build-db          fetch everything and build
;;   M-x gbible-build-db-resume   skip books already present in the DB
;;   M-x gbible-build-db-status   quick summary of current DB contents
;;
;; Progress is logged to *gbible-build*.
;;
;; Data sources (open licences):
;;   MorphGNT SBLGNT  https://github.com/morphgnt/sblgnt  (CC BY-SA 3.0)
;;   Open Scriptures Strong's  https://github.com/openscriptures/strongs  (CC BY 4.0)

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'json)
(require 'gbible)

;;;; ── Constants ────────────────────────────────────────────────────────────

(defconst gbible-build--raw-base
  "https://raw.githubusercontent.com/morphgnt/sblgnt/refs/heads/master/"
  "Base URL for MorphGNT raw text files on GitHub.")

(defconst gbible-build--strongs-url
  "https://raw.githubusercontent.com/openscriptures/strongs/refs/heads/master/greek/strongs-greek-dictionary.js"
  "URL for the Open Scriptures Strong's Greek dictionary (JS/JSON format).")

(defconst gbible-build--books
  '((61 "Mt"  "61-Mt-morphgnt.txt")
    (62 "Mk"  "62-Mk-morphgnt.txt")
    (63 "Lk"  "63-Lk-morphgnt.txt")
    (64 "Jn"  "64-Jn-morphgnt.txt")
    (65 "Ac"  "65-Ac-morphgnt.txt")
    (66 "Ro"  "66-Ro-morphgnt.txt")
    (67 "1Co" "67-1Co-morphgnt.txt")
    (68 "2Co" "68-2Co-morphgnt.txt")
    (69 "Ga"  "69-Ga-morphgnt.txt")
    (70 "Eph" "70-Eph-morphgnt.txt")
    (71 "Php" "71-Php-morphgnt.txt")
    (72 "Col" "72-Col-morphgnt.txt")
    (73 "1Th" "73-1Th-morphgnt.txt")
    (74 "2Th" "74-2Th-morphgnt.txt")
    (75 "1Ti" "75-1Ti-morphgnt.txt")
    (76 "2Ti" "76-2Ti-morphgnt.txt")
    (77 "Tit" "77-Tit-morphgnt.txt")
    (78 "Phm" "78-Phm-morphgnt.txt")
    (79 "Heb" "79-Heb-morphgnt.txt")
    (80 "Jas" "80-Jas-morphgnt.txt")
    (81 "1Pe" "81-1Pe-morphgnt.txt")
    (82 "2Pe" "82-2Pe-morphgnt.txt")
    (83 "1Jn" "83-1Jn-morphgnt.txt")
    (84 "2Jn" "84-2Jn-morphgnt.txt")
    (85 "3Jn" "85-3Jn-morphgnt.txt")
    (86 "Jud" "86-Jud-morphgnt.txt")
    (87 "Re"  "87-Re-morphgnt.txt"))
  "List of (book-num abbrev morphgnt-filename) for all NT books.")

(defconst gbible-build--book-names
  '((61 . "Matthew")       (62 . "Mark")          (63 . "Luke")
    (64 . "John")          (65 . "Acts")           (66 . "Romans")
    (67 . "1 Corinthians") (68 . "2 Corinthians")  (69 . "Galatians")
    (70 . "Ephesians")     (71 . "Philippians")    (72 . "Colossians")
    (73 . "1 Thessalonians") (74 . "2 Thessalonians") (75 . "1 Timothy")
    (76 . "2 Timothy")     (77 . "Titus")          (78 . "Philemon")
    (79 . "Hebrews")       (80 . "James")          (81 . "1 Peter")
    (82 . "2 Peter")       (83 . "1 John")         (84 . "2 John")
    (85 . "3 John")        (86 . "Jude")           (87 . "Revelation"))
  "Alist of (book-num . full-name).")

;;;; ── Morphology tables ────────────────────────────────────────────────────

(defconst gbible-build--pos-labels
  '(("N-" . "Noun") ("V-" . "Verb") ("RA" . "Art")  ("RD" . "Dem")
    ("RI" . "Interr") ("RP" . "Pron") ("RR" . "Rel") ("A-" . "Adj")
    ("C-" . "Conj") ("X-" . "Ptcl") ("I-" . "Interj")
    ("P-" . "Prep") ("D-" . "Adv")  ("T-" . "Art")))

(defconst gbible-build--case-map
  '(("N" . "nom") ("G" . "gen") ("D" . "dat") ("A" . "acc") ("V" . "voc")))
(defconst gbible-build--number-map '(("S" . "sg") ("P" . "pl")))
(defconst gbible-build--gender-map '(("M" . "masc") ("F" . "fem") ("N" . "neut")))
(defconst gbible-build--tense-map
  '(("P" . "pres") ("I" . "impf") ("F" . "fut") ("A" . "aor") ("X" . "perf") ("Y" . "plup")))
(defconst gbible-build--voice-map
  '(("A" . "act") ("M" . "mid") ("P" . "pass") ("E" . "mid/pass")))
(defconst gbible-build--mood-map
  '(("I" . "ind") ("D" . "imp") ("S" . "subj") ("O" . "opt") ("N" . "inf") ("P" . "ptc")))
(defconst gbible-build--person-map '(("1" . "1st") ("2" . "2nd") ("3" . "3rd")))

;;;; ── Schema ───────────────────────────────────────────────────────────────

(defconst gbible-build--schema
  "CREATE TABLE IF NOT EXISTS books (
       book_num INTEGER PRIMARY KEY,
       name     TEXT NOT NULL,
       abbrev   TEXT NOT NULL
   );
   CREATE TABLE IF NOT EXISTS greek_words (
       id          INTEGER PRIMARY KEY AUTOINCREMENT,
       book_num    INTEGER NOT NULL,
       chapter     INTEGER NOT NULL,
       verse       INTEGER NOT NULL,
       word_pos    INTEGER NOT NULL,
       word_form   TEXT NOT NULL,
       lemma       TEXT NOT NULL,
       pos_code    TEXT NOT NULL,
       parsing     TEXT NOT NULL,
       morph_short TEXT NOT NULL,
       gloss       TEXT,
       strongs_num INTEGER,
       UNIQUE(book_num, chapter, verse, word_pos)
   );
   CREATE TABLE IF NOT EXISTS strongs_greek (
       strongs_num  INTEGER PRIMARY KEY,
       lemma        TEXT NOT NULL,
       translit     TEXT,
       pronunciation TEXT,
       definition   TEXT,
       kjv_usage    TEXT,
       derivation   TEXT
   );
   CREATE TABLE IF NOT EXISTS verses (
       book_num   INTEGER NOT NULL,
       chapter    INTEGER NOT NULL,
       verse      INTEGER NOT NULL,
       greek_text TEXT NOT NULL,
       PRIMARY KEY (book_num, chapter, verse)
   );
   CREATE INDEX IF NOT EXISTS idx_gw_lemma   ON greek_words(lemma);
   CREATE INDEX IF NOT EXISTS idx_gw_bcv     ON greek_words(book_num, chapter, verse);
   CREATE INDEX IF NOT EXISTS idx_gw_strongs ON greek_words(strongs_num);"
  "SQL DDL for the gbible schema.")

(defconst gbible-build--crossref-view
  "CREATE VIEW IF NOT EXISTS crossrefs AS
       SELECT gw.lemma, gw.strongs_num, gw.book_num,
              b.name   AS book_name,
              b.abbrev AS book_abbrev,
              gw.chapter, gw.verse, gw.word_form, gw.morph_short
       FROM greek_words gw
       JOIN books b ON b.book_num = gw.book_num
       ORDER BY gw.book_num, gw.chapter, gw.verse;"
  "SQL for the cross-reference convenience view.")

;;;; ── Logging ──────────────────────────────────────────────────────────────

(defvar gbible-build--log-buffer "*gbible-build*"
  "Name of the build log buffer.")

(defun gbible-build--log (fmt &rest args)
  "Append a formatted message to the build log buffer and echo area."
  (let ((msg (apply #'format fmt args)))
    (with-current-buffer (get-buffer-create gbible-build--log-buffer)
      (goto-char (point-max))
      (insert msg "\n"))
    (message "gbible: %s" msg)))

(defun gbible-build--log-section (fmt &rest args)
  (apply #'gbible-build--log (concat "\n══ " fmt " ══") args))

;;;; ── Morphology ───────────────────────────────────────────────────────────

(defun gbible-build--lookup (table key)
  (or (cdr (assoc key table)) ""))

(defun gbible-build--morph-short (pos parsing)
  "Return a human-readable morphology string from POS and PARSING codes."
  (let* ((p2    (substring pos 0 (min 2 (length pos))))
         (pc    (concat parsing (make-string (max 0 (- 8 (length parsing))) ?-)))
         (label (gbible-build--lookup gbible-build--pos-labels p2))
         (parts (list label)))
    (if (string-prefix-p "V" pos)
        (progn
          (dolist (pair (list (cons (substring pc 0 1) gbible-build--person-map)
                              (cons (substring pc 1 2) gbible-build--tense-map)
                              (cons (substring pc 2 3) gbible-build--voice-map)
                              (cons (substring pc 3 4) gbible-build--mood-map)))
            (let ((v (gbible-build--lookup (cdr pair) (car pair))))
              (unless (string-empty-p v) (push v parts))))
          (when (equal (substring pc 3 4) "P")
            (dolist (pair (list (cons (substring pc 4 5) gbible-build--case-map)
                                (cons (substring pc 5 6) gbible-build--number-map)
                                (cons (substring pc 6 7) gbible-build--gender-map)))
              (let ((v (gbible-build--lookup (cdr pair) (car pair))))
                (unless (string-empty-p v) (push v parts))))))
      (dolist (pair (list (cons (substring pc 4 5) gbible-build--case-map)
                          (cons (substring pc 5 6) gbible-build--number-map)
                          (cons (substring pc 6 7) gbible-build--gender-map)))
        (let ((v (gbible-build--lookup (cdr pair) (car pair))))
          (unless (string-empty-p v) (push v parts)))))
    (string-join (nreverse (cl-remove-if #'string-empty-p parts)) " ")))

;;;; ── HTTP body extraction ─────────────────────────────────────────────────

(defun gbible-build--response-body (url)
  "Extract and decode the body from the current url response buffer.
The current buffer must be the one passed to a `url-retrieve' callback.
URL is used only for error messages.  Returns a string or nil."
  (goto-char (point-min))
  (let ((status (url-http-parse-response)))
    (cond
     ((/= status 200)
      (gbible-build--log "HTTP %d for %s" status url)
      nil)
     ((re-search-forward "\r?\n\r?\n" nil t)
      (decode-coding-string
       (buffer-substring-no-properties (point) (point-max))
       'utf-8))
     (t
      (gbible-build--log "No header boundary found for %s" url)
      nil))))

;;;; ── MorphGNT parsing ─────────────────────────────────────────────────────

(defun gbible-build--parse-morphgnt-line (line)
  "Parse one MorphGNT line into a plist, or return nil.

Format: BBCCVV POS PARSING word-form word normalized lemma
BB = 1-based book index (ignored — caller supplies book-num).
CC = chapter, VV = verse, both zero-padded to 2 digits."
  (let ((parts (split-string (string-trim line) " " t)))
    (when (>= (length parts) 7)
      (let ((bcvv (nth 0 parts)))
        (when (>= (length bcvv) 6)
          (list :chapter (string-to-number (substring bcvv 2 4))
                :verse   (string-to-number (substring bcvv 4 6))
                :pos     (nth 1 parts)
                :parsing (nth 2 parts)
                :form    (nth 3 parts)
                :lemma   (nth 6 parts)))))))

(defun gbible-build--load-morphgnt-book (db book-num body)
  "Parse MorphGNT BODY text and INSERT words/verses for BOOK-NUM into DB.
Returns (words-inserted verses-inserted)."
  (let ((word-rows   nil)
        (verse-acc   (make-hash-table :test #'equal))
        (pos-tracker (make-hash-table :test #'equal))
        (words-n 0)
        (verses-n 0))
    (dolist (line (split-string body "\n" t))
      (when-let ((p (gbible-build--parse-morphgnt-line line)))
        (let* ((ch    (plist-get p :chapter))
               (vs    (plist-get p :verse))
               (bcv   (list book-num ch vs))
               (wpos  (1+ (or (gethash bcv pos-tracker) 0)))
               (pos   (plist-get p :pos))
               (parse (plist-get p :parsing))
               (form  (plist-get p :form))
               (lemma (plist-get p :lemma))
               (morph (gbible-build--morph-short pos parse)))
          (puthash bcv wpos pos-tracker)
          (puthash bcv (append (gethash bcv verse-acc) (list form)) verse-acc)
          (push (list book-num ch vs wpos form lemma pos parse morph nil nil)
                word-rows))))
    (dolist (row (nreverse word-rows))
      (condition-case _
          (sqlite-execute
           db
           "INSERT OR IGNORE INTO greek_words
            (book_num,chapter,verse,word_pos,word_form,lemma,
             pos_code,parsing,morph_short,gloss,strongs_num)
            VALUES (?,?,?,?,?,?,?,?,?,?,?)"
           row)
        (error nil))
      (cl-incf words-n))
    (maphash
     (lambda (bcv forms)
       (condition-case _
           (sqlite-execute
            db
            "INSERT OR IGNORE INTO verses (book_num,chapter,verse,greek_text) VALUES (?,?,?,?)"
            (list (nth 0 bcv) (nth 1 bcv) (nth 2 bcv) (string-join forms " ")))
         (error nil))
       (cl-incf verses-n))
     verse-acc)
    (list words-n verses-n)))

;;;; ── Strong's ─────────────────────────────────────────────────────────────

(defun gbible-build--parse-strongs-num (key)
  (when (string-match "^G0*\\([0-9]+\\)$" key)
    (string-to-number (match-string 1 key))))

(defun gbible-build--load-strongs (db body)
  "Parse Strong's JSON BODY and INSERT entries into DB. Returns count inserted.
The .js file from openscriptures is wrapped in a JS variable assignment;
we strip that to get pure JSON before parsing."
  ;; Strip JS wrapper: slice from first { to last } (inclusive)
  (let* ((start    (cl-position ?{ body))
         (end      (1+ (cl-position ?} body :from-end t)))
         (json-str (substring body start end))
         (table (json-parse-string json-str
                                   :object-type 'hash-table
                                   :null-object nil
                                   :false-object nil))
         (n 0))
    (maphash
     (lambda (key entry)
       (when-let ((num (gbible-build--parse-strongs-num key)))
         (condition-case _
             (progn
               (sqlite-execute
                db
                "INSERT OR IGNORE INTO strongs_greek
                 (strongs_num,lemma,translit,pronunciation,definition,kjv_usage,derivation)
                 VALUES (?,?,?,?,?,?,?)"
                (list num
                      (or (gethash "lemma"       entry) "")
                      (or (gethash "translit"    entry) "")
                      (or (gethash "pronounce"   entry) "")
                      (or (gethash "strongs_def" entry) (gethash "kjv_def" entry) "")
                      (or (gethash "kjv_def"     entry) "")
                      (or (gethash "derivation"  entry) "")))
               (cl-incf n))
           (error nil))))
     table)
    n))

(defun gbible-build--match-strongs (db)
  "Match greek_words lemmas to strongs_greek by lemma text. Returns match count."
  (let ((lemma->num (make-hash-table :test #'equal))
        (matched 0))
    (dolist (row (sqlite-select db "SELECT strongs_num, lemma FROM strongs_greek"))
      (let ((num (car row)) (lemma (cadr row)))
        (when (and lemma (not (string-empty-p lemma)))
          (puthash lemma num lemma->num))))
    (dolist (row (sqlite-select db "SELECT DISTINCT lemma FROM greek_words WHERE strongs_num IS NULL"))
      (when-let ((num (gethash (car row) lemma->num)))
        (sqlite-execute db "UPDATE greek_words SET strongs_num=? WHERE lemma=?"
                        (list num (car row)))
        (cl-incf matched)))
    matched))

(defun gbible-build--books-present (db)
  "Return list of book_num values already having words in DB."
  (mapcar #'car (sqlite-select db "SELECT DISTINCT book_num FROM greek_words")))

;;;; ── Schema initialisation ────────────────────────────────────────────────

(defun gbible-build--init-db (db)
  "Create schema and populate the books table in DB."
  (sqlite-execute db "PRAGMA journal_mode=WAL")
  (sqlite-execute db "PRAGMA synchronous=NORMAL")
  (dolist (stmt (split-string gbible-build--schema ";"))
    (let ((s (string-trim stmt)))
      (unless (string-empty-p s)
        (sqlite-execute db (concat s ";")))))
  (dolist (cell gbible-build--book-names)
    (let* ((num    (car cell))
           (name   (cdr cell))
           (abbrev (nth 1 (assq num (mapcar (lambda (b) (list (car b) (cadr b)))
                                            gbible-build--books)))))
      (when abbrev
        (sqlite-execute db "INSERT OR IGNORE INTO books VALUES (?,?,?)"
                        (list num name abbrev))))))

;;;; ── Async build state ────────────────────────────────────────────────────

(defvar gbible-build--state nil
  "Plist tracking an in-progress async build, or nil when idle.
Keys: :db :db-path :start :pending :failed :total-words :total-verses")

;;;; ── Finish phase (runs after all book callbacks complete) ───────────────

(defun gbible-build--finish (state)
  "Fetch Strong's then finalise the DB.  Runs when :pending reaches 0."
  (let ((db (plist-get state :db)))
    (gbible-build--log-section "Strong's Greek Lexicon")
    (url-retrieve
     gbible-build--strongs-url
     (lambda (status)
       (unwind-protect
           (if (plist-get status :error)
               (gbible-build--log "WARNING: Could not fetch Strong's: %s"
                                  (plist-get status :error))
             (when-let ((body (gbible-build--response-body gbible-build--strongs-url)))
               (gbible-build--log "Inserted %d Strong's entries"
                                  (gbible-build--load-strongs db body))))
         (kill-buffer (current-buffer)))
       ;; --- everything below runs synchronously in the callback ---
       (gbible-build--log-section "Lemma matching")
       (gbible-build--log "Matched %d distinct lemmas to Strong's numbers"
                          (gbible-build--match-strongs db))

       (gbible-build--log-section "Cross-reference view")
       (condition-case _ (sqlite-execute db "DROP VIEW IF EXISTS crossrefs") (error nil))
       (sqlite-execute db gbible-build--crossref-view)
       (gbible-build--log "Created crossrefs view")

       (gbible-build--log-section "Statistics")
       (dolist (tbl '("books" "greek_words" "strongs_greek" "verses"))
         (gbible-build--log "  %-20s %7d rows" tbl
                            (caar (sqlite-select db (format "SELECT COUNT(*) FROM %s" tbl)))))
       (let* ((m   (caar (sqlite-select db "SELECT COUNT(*) FROM greek_words WHERE strongs_num IS NOT NULL")))
              (tot (caar (sqlite-select db "SELECT COUNT(*) FROM greek_words")))
              (pct (if (> tot 0) (/ (* 100 m) tot) 0)))
         (gbible-build--log "  Strong's coverage    %d/%d (%d%%)" m tot pct))

       ;; Invalidate open gbible connection so it re-opens against the new DB
       (when (boundp 'gbible--db)
         (ignore-errors (sqlite-close gbible--db))
         (setq gbible--db nil))

       (sqlite-close db)

       (gbible-build--log "\nDone in %.1fs  —  %s  (%.1f MB)"
                          (float-time (time-subtract (current-time)
                                                     (plist-get state :start)))
                          (plist-get state :db-path)
                          (/ (float (file-attribute-size
                                     (file-attributes (plist-get state :db-path))))
                             (* 1024 1024)))
       (when (plist-get state :failed)
         (gbible-build--log "\nFailed books (run M-x gbible-build-db-resume to retry):")
         (dolist (f (plist-get state :failed))
           (gbible-build--log "  %s" f)))

       (setq gbible-build--state nil))
     nil t t)))

;;;; ── Per-book async callback ─────────────────────────────────────────────

(defun gbible-build--book-callback (status book-num filename db state)
  "url-retrieve callback for one MorphGNT book.
Parses and inserts the book, then decrements the pending counter.
When pending reaches 0, triggers `gbible-build--finish'."
  (unwind-protect
      (if (plist-get status :error)
          (progn
            (gbible-build--log "  FAIL %s: %s" filename (plist-get status :error))
            (plist-put state :failed (cons filename (plist-get state :failed))))
        (when-let ((body (gbible-build--response-body
                          (concat gbible-build--raw-base filename))))
          (cl-destructuring-bind (w v)
              (gbible-build--load-morphgnt-book db book-num body)
            (plist-put state :total-words  (+ (plist-get state :total-words)  w))
            (plist-put state :total-verses (+ (plist-get state :total-verses) v))
            (gbible-build--log "  ok   %-20s %5d words  %4d verses" filename w v))))
    (kill-buffer (current-buffer)))
  (plist-put state :pending (1- (plist-get state :pending)))
  (when (= 0 (plist-get state :pending))
    (gbible-build--finish state)))

;;;; ── Core entry point ────────────────────────────────────────────────────

(cl-defun gbible-build--run (&key resume)
  "Fire async fetches for all NT books.  Returns immediately."
  (when gbible-build--state
    (user-error "A gbible build is already in progress — see *gbible-build*"))

  (let* ((db-path (if (boundp 'gbible-db-path) gbible-db-path
                    (expand-file-name "gbible.db" user-emacs-directory)))
         (db-dir  (file-name-directory db-path)))

    (unless (file-directory-p db-dir)
      (make-directory db-dir t))

    (with-current-buffer (get-buffer-create gbible-build--log-buffer) (erase-buffer))
    (display-buffer gbible-build--log-buffer)
    (gbible-build--log "gbible-build starting — %s" (format-time-string "%F %T"))
    (gbible-build--log "Database: %s" db-path)
    (gbible-build--log "Mode: %s" (if resume "resume" "full rebuild"))

    (unless resume
      (when (file-exists-p db-path)
        (delete-file db-path)
        (gbible-build--log "Deleted existing database")))

    (let* ((db       (sqlite-open db-path))
           (_        (gbible-build--init-db db))
           (present  (when resume (gbible-build--books-present db)))
           (to-fetch (cl-remove-if (lambda (b) (and resume (memq (car b) present)))
                                   gbible-build--books))
           (state    (list :db           db
                           :db-path      db-path
                           :start        (current-time)
                           :pending      (length to-fetch)
                           :failed       nil
                           :total-words  0
                           :total-verses 0)))

      (setq gbible-build--state state)
      (gbible-build--log "Schema initialised")

      (when resume
        (dolist (b gbible-build--books)
          (when (memq (car b) present)
            (gbible-build--log "  skip %s (already in DB)" (nth 2 b)))))

      (if (null to-fetch)
          (progn
            (gbible-build--log "All books present — running finish phase only")
            (gbible-build--finish state))
        (gbible-build--log-section "MorphGNT  (%d books)" (length to-fetch))
        (dolist (book to-fetch)
          (let* ((book-num (nth 0 book))
                 (filename (nth 2 book))
                 (url      (concat gbible-build--raw-base filename)))
            (url-retrieve url
                          (lambda (status)
                            (gbible-build--book-callback
                             status book-num filename db state))
                          nil t t)))
        (gbible-build--log "Fetching %d books in parallel…" (length to-fetch))))))

;;;; ── Interactive commands ────────────────────────────────────────────────

(defun gbible-build-db ()
  "Fetch MorphGNT + Strong's asynchronously and build gbible.db.

All 27 NT books are fetched in parallel.  Emacs remains fully responsive.
Progress is logged to *gbible-build*.  The database is written to
`gbible-db-path'."
  (interactive)
  (unless (fboundp 'sqlite-open)
    (user-error "gbible-build requires Emacs 29+ with built-in SQLite support"))
  (let ((db-path (if (boundp 'gbible-db-path) gbible-db-path
                   (expand-file-name "gbible.db" user-emacs-directory))))
    (when (and (file-exists-p db-path)
               (not (yes-or-no-p
                     (format "gbible.db already exists at %s.  Rebuild? " db-path))))
      (user-error "Cancelled")))
  (gbible-build--run :resume nil))

(defun gbible-build-db-resume ()
  "Like `gbible-build-db' but skip books already present in the database."
  (interactive)
  (unless (fboundp 'sqlite-open)
    (user-error "gbible-build requires Emacs 29+ with built-in SQLite support"))
  (gbible-build--run :resume t))

(defun gbible-build-db-status ()
  "Show a summary of the current gbible database in the echo area."
  (interactive)
  (let ((db-path (if (boundp 'gbible-db-path) gbible-db-path
                   (expand-file-name "gbible.db" user-emacs-directory))))
    (unless (file-exists-p db-path)
      (user-error "No database at %s — run M-x gbible-build-db first" db-path))
    (let ((db (sqlite-open db-path)))
      (unwind-protect
          (message "gbible DB: %d words, %d verses, %d books, %d Strong's, %d lemmas matched"
                   (caar (sqlite-select db "SELECT COUNT(*) FROM greek_words"))
                   (caar (sqlite-select db "SELECT COUNT(*) FROM verses"))
                   (caar (sqlite-select db "SELECT COUNT(*) FROM books"))
                   (caar (sqlite-select db "SELECT COUNT(*) FROM strongs_greek"))
                   (caar (sqlite-select db "SELECT COUNT(DISTINCT lemma) FROM greek_words WHERE strongs_num IS NOT NULL")))
        (sqlite-close db)))))

(provide 'gbible-build)
;;; gbible-build.el ends here
