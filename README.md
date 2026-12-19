# Yogi

A configurable GTK4 File Manager in Common Lisp.

> **Status:** early development, API subject to change...

<p align="center">
  <img src="docs/images/file-manager.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

<p align="center">
  <img src="docs/images/lisp-editor.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

## Features

- Directory listing, one pane or two side by side
- Dired keys: mark, copy, move, trash, delete
- Optional doas: file operations as root, after a password
- List or thumbnail grid (images, PDFs, videos)
- Branching history tree, with fuzzy search
- Address bar with completion and breadcrumbs; `M-x` palette
- Search in the sidebar: text or regex in files, with replace, or
  file names
- Text editor with Emacs keys; Lisp colors, eval and completion
- Projects, a scratch buffer and a messages buffer
- Sidebar rail of baskets: places, search, buffers, project, extensions
- Echelon (echo line): the status bar, with segments and a bell
- Nord colors; state kept between runs
- Config file in Lisp: `define-key` and `define-theme`

## How it works

Yogi is split in three. `code/core` holds everything that is not
drawing: paths, directory listings, history, file operations, keymaps.
`code/view` holds what any window needs, and `code/view/gtk` draws it
with GTK4 and libadwaita through cl-gtk4. See
[docs/architecture.md](docs/architecture.md).

## Dependencies

- SBCL
- GTK4, GLib, gobject-introspection, libadwaita
- ffmpeg, ffmpegthumbnailer, poppler (thumbnails)
- Lisp libraries pinned in `ocicl.csv`

`manifest.scm` lists the system packages for Guix.

## Install

Not packaged yet. Run it from a checkout.

## Quick start

```sh
guix shell -m manifest.scm
export LD_LIBRARY_PATH="$GUIX_ENVIRONMENT/lib:$LD_LIBRARY_PATH"
sbcl
```

```lisp
(asdf:load-system :yogi)
(yogi:main)
```

`(yogi:main '("/some/directory"))` starts there instead of at home.

## Usage

| Key       | Does                        |
|-----------|-----------------------------|
| `M-x`     | command palette             |
| `M-s g`   | search text in the project  |
| `M-s d`   | search text in this directory |
| `M-s f`   | search for files by name    |
| `C-x p d` | open a directory as project |
| `C-x p p` | open a project              |
| `C-x p c` | close the project           |
| `C-x x s` | the scratch buffer          |
| `C-h v` | version of yogi, Lisp, GTK |
| `C-x Right` `C-x Left` | next, previous buffer of its kind |
| `C-n` `C-p` `C-f` `C-b` | move in text  |
| `C-a` `C-e` `M-f` `M-b` | line, word    |
| `C-k` `C-y` `C-w` `M-w` | kill, yank    |
| `M-d` `M-BackSpace` | kill word forward, back |
| `M-y` | after a yank, the entry before |
| `M-q` | fill the paragraph at the cursor to the fill column |
| `C-SPC` `C-/` `C-?` | set mark, undo, redo |
| `C-x C-x` | swap point and mark         |
| `C-x SPC` | rectangle selection         |
| `C-x r k` `d` `c` `o` `t` `y` | kill, delete, clear, open, string, yank rectangle |
| `C-x C-s` `C-x s` | save the buffer     |
| `Tab` `Return` | indent Lisp, new line indented |
| `C-;` `C-x C-;` | comment line or region, cursor stays |
| `M-;` | block comment the region, or undo it |
| `(` `"` `)` | paredit pairs; `)` closes the list |
| `C-)` `C-}` `C-(` `C-{` | slurp, barf forward, backward |
| `M-(` `M-r` | wrap, raise a form       |
| `C-c s` `C-c S` `C-c j` | splice, split, join |
| `C-M-f` `b` `u` `d` `n` `p` | move by forms, up, down |
| `C-M-k`   | kill a form                 |
| `C-x C-e` | evaluate the form before point |
| `C-M-x`   | evaluate the top level form |
| `C-j`     | evaluate and print, in scratch |
| `C-M-i`   | complete the symbol         |
| `C-l`     | type a location             |
| `Tab`     | other pane; history in bar  |
| `C-x 3`   | split into two panes        |
| `C-x 0`   | close the pane              |
| `C-c o`   | focus the sidebar           |
| `F9`      | toggle the sidebar          |
| `C-d`     | bookmark this place         |
| `m` `u`   | mark, unmark                |
| `C` `R`   | copy, move marked           |
| `D` `X`   | trash, delete marked        |
| `!`       | doas on or off, for file operations |
| `.`       | show or hide hidden files   |
| `(`       | list or thumbnails          |

## Configuration

`~/.config/yogi/config.lisp` is read at start, and again by the
`reload-config` command, in the package `yogi-user`. A file with an error
does not stop yogi; the error shows in the echelon and in `*messages*`.

```lisp
;; No keymap name: bound where the command's context is, :frame or :pane.
(define-key "C-c f" :search-files)

;; In a keymap, several at once; a list is a group after a prefix;
;; NIL takes a key away; a lambda gets the keymap's context.
(define-key :dired "x" nil)
(define-key :frame "C-c" ("m" :show-messages
                          "d" :show-directory))

;; See-through window; 1 is opaque. Text buffers pick it up on open.
(setf (setting :window-opacity) 0.85)

;; Themes inherit, and change colors by role. Nord is the base.
(define-theme dusk
  :inherit nord
  :colors (:accent :nord12 :focus "#d08770")
  :css ".echelon { font-style: italic; }"
  :enable t)

;; Settings of the kind :config
(setf (setting :history-limit) 200)

;; Settings of a text: for all, for a mode, for one buffer. A mode has
;; a value over all, and a buffer over its mode.
(setf (setting :tab-width) 4)
(setf (mode-setting :text :word-wrap) t)
(setf (mode-setting :lisp :word-wrap) nil)
```

The settings of a text are `:tab-width` `:indent-width`
`:indent-with-tabs` `:word-wrap` `:line-numbers` `:fill-column` (80),
`:auto-fill` `:fill-style` `:show-fill-column`, `:max-colored-line` and
`:max-wrapped-line`: a line longer than the first of these two is left
plain, and a text with a line longer than the second is not wrapped.
`:word-wrap` wraps lines at the window and changes only what is shown.
`:auto-fill` is hard wrapping: a space typed past the fill column breaks the
line, in Lisp only in comments and docstrings, and `M-q` fills a paragraph
in the same way. It is on for Text and every mode built on it, and
`:fill-style` is `:text`, `:markdown` or `:lisp`, which says what a
paragraph is. The commands `toggle-word-wrap`, `toggle-auto-fill` and
`toggle-line-numbers` turn one around for the text of the active pane.
The modes are Text, Markdown, Lisp, Lisp Interaction and Config; Lisp and
Markdown are built on Text, and the rest on Lisp. Their keymaps are `:lisp`
for Lisp and what is built on it. A Markdown file is colored by headings,
emphasis, code, fences, links and list marks.

Keymaps: `:window` `:frame` `:pane` `:dired` `:location-entry` `:prompt`
`:history` `:basket` `:search` `:search-list` `:search-panel`
`:search-panel-list` `:lisp` `:auto-fill`. Roles: `:accent`
`:on-accent` `:accent-text` `:folder` `:marked` `:danger`
`:danger-pressed` `:on-danger` `:focus` `:handle`.

## Plans

- Extensions view
- Guix package

## Documentation

- [docs/architecture.md](docs/architecture.md): structure and plans

## License

```lisp
(defmacro license-terms (system . plist)
  "See LICENSE for the actual legally-binding, non-parenthesized version."
  (declare (optimize (safety 0))) ; use at your own risk
  `(list :system ',system ,@plist))

(license-terms yogi
  :type        '(:MIT . "https://spdx.org/licenses/MIT.html")
  :permissions '(:use :copy :modify :merge :publish :distribute
                 :sublicense :sell)
  :conditions  '(:include-copyright-notice
                 :include-license-notice)
  :warranty    nil)
```

↳ [LICENSE](LICENSE)

<p align="center">
  <img src="data/graphics/yogi.png"
       height="150" vspace="15" align="absmiddle" />
</p>
