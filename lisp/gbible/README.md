# gbible.el

A Greek New Testament study tool for Emacs with:

- **Interlinear overlays** — toggle English gloss, lemma, or morphology above each Greek word
- **Strong's lexicon** — full definition, transliteration, KJV usage, derivation
- **Cross-references** — every occurrence of a lemma across the NT, as clickable links
- **Eldoc integration** — word morphology and gloss appear in the echo area as you move the cursor
- **Verse navigation** — step forward/backward through the text

---

## Requirements

- Emacs 29+ (uses the built-in `sqlite` support)
- Python 3.8+ (for the one-time database build step)

---

## Installation

### 1. Clone / copy the files

```
gbible/
  gbible.el
  build-db.py           ← full build, requires internet access
  build-db-offline.py   ← demo build with John 1, Matthew 1, Romans 1
```

### 2. Build the database

**Full data (recommended):**
Download these files first — they're public domain / CC BY:

- MorphGNT: https://github.com/morphgnt/sblgnt/tree/master/data
  (copy all `XX-Book-morphgnt.txt` files into the same directory as `build-db.py`)
- Strong's Greek: https://github.com/openscriptures/strongs/blob/master/greek/strongs-greek-dictionary.json

Then:
```sh
python3 build-db.py
```

**Demo data (no downloads):**
```sh
python3 build-db-offline.py
# Produces gbible.db with John 1:1–4, John 1:14, Matthew 1:1–3, Romans 1:1
```

### 3. Load in Emacs

**Manual:**
```elisp
(add-to-list 'load-path "/path/to/gbible/")
(require 'gbible)
(setq gbible-db-path "/path/to/gbible/gbible.db")
```

**use-package:**
```elisp
(use-package gbible
  :load-path "~/src/gbible/"
  :custom (gbible-db-path "~/src/gbible/gbible.db")
  :commands (gbible-open gbible-open-at))
```

---

## Usage

```
M-x gbible-open          opens at John 1:1
M-x gbible-open-at RET John 3:16 RET
```

### Key bindings

| Key       | Action                                      |
|-----------|---------------------------------------------|
| `SPC`, `n`| Next verse                                  |
| `p`       | Previous verse                              |
| `i`       | Toggle **interlinear gloss** overlay        |
| `l`       | Toggle **lemma** overlay                    |
| `m`       | Toggle **morphology** overlay               |
| `s`       | Strong's lexicon entry for word at point    |
| `x`       | Cross-references for lemma at point         |
| `g`       | Go to reference (prompts book + ch:vs)      |
| `q`       | Bury buffer                                 |
| `?`       | Show quick help                             |

Move point over any Greek word and:
- The **echo area** (eldoc) shows: `word_form  lemma  morphology  "gloss"  G####`
- Press `s` for the full Strong's entry in a side window
- Press `x` for all cross-references as a clickable list

---

## Overlay modes

Three overlays can be toggled independently and combine freely:

**Gloss** (`i`) — English rendering above each word, e.g.:
```
in         the beginning  was    the   Word
Ἐν         ἀρχῇ           ἦν     ὁ     λόγος
```

**Lemma** (`l`) — dictionary form above each inflected word:
```
ἐν         ἀρχή           εἰμί   ὁ     λόγος
Ἐν         ἀρχῇ           ἦν     ὁ     λόγος
```

**Morph** (`m`) — morphological parsing code:
```
Prep       Noun dat sg f  Verb 3rd ...
Ἐν         ἀρχῇ           ἦν     ὁ     λόγος
```

---

## Data sources

| Source | License | What it provides |
|--------|---------|-----------------|
| [MorphGNT SBLGNT](https://github.com/morphgnt/sblgnt) | CC BY-SA 3.0 | Greek text + full morphology |
| [Open Scriptures Strong's](https://github.com/openscriptures/strongs) | CC BY 4.0 | Strong's definitions |

The demo database (`build-db-offline.py`) embeds a small hand-curated subset.
The full database covers the entire Greek NT (~138,000 words).

---

## Architecture notes

```
gbible.el
├── SQLite layer       gbible--db / gbible--query / gbible--query1
├── Data access        gbible-verse-words, gbible-strongs, gbible-crossrefs
├── Buffer rendering   gbible--render-verse  →  text-properties per word
├── Overlay machinery  gbible--apply-overlays / gbible--remove-overlays
├── Eldoc backend      gbible--eldoc-function
└── Major mode         gbible-mode  (derived from special-mode)
```

Each Greek word in the buffer carries a `gbible-word` text property containing
its full data plist. Overlays read these properties; they never modify buffer
text — toggling any overlay is O(n) in verse length and instant.

---

## Extending

**Add an English translation:**
Load a USFM or OSIS source, add an `english_words` table keyed by
`(book_num, chapter, verse, word_pos)`, and add a new toggle command
following the pattern of `gbible-toggle-gloss`.

**Keyboard-driven lexicon drill:**
Add `gbible-drill-mode` that hides glosses and reveals them on `RET`,
tracking a score with `gbible-score.db`.

**Export a passage:**
`gbible-export-passage` — walk the buffer, collect word plists, produce
LaTeX interlinear output.
