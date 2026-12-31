# Yogi

<p align="center">
  <img src="data/graphics/yogi.png"
       height="150" vspace="15" align="absmiddle" />
</p>

A configurable GTK4 File Manager in Common Lisp.

> **Status:** early development, API subject to change...

<p align="center">
  <img src="docs/images/dired.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

<p align="center">
  <img src="docs/images/scribe-splash.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

<p align="center">
  <img src="docs/images/scribe-source.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

<p align="center">
  <img src="docs/images/yogit.png"
       width="85%" vspace="15" align="absmiddle" />
</p>


## Features

- Directory listing, one pane or two side by side
- Dired keys: mark, copy, move, trash, delete
- Optional doas: file operations as root, after a password
- List or thumbnail grid (images, PDFs, videos)
- Branching history tree, with fuzzy search
- Command Palette (the minibuffer): completion and breadcrumbs, `M-x`, and
  the prefixes `>` commands, `@` symbols, `#` project symbols, `%` text
  search and `:` Lisp
- Quick Open (`C-x C-f`): recent files, project files by name, new files
- Search in the sidebar: text or regex in files, with replace, or
  file names
- Find bar in the text (`C-s`, `C-r`, `M-%`): case, word, regex,
  count, all matches shown, replace
- Text editor with Emacs keys; Lisp colors, eval and completion
- Projects, a scratch buffer and a messages buffer
- Sidebar rail of baskets: places, search, buffers, Scribe, Yogit (source
  control), extensions
- Status line: the status bar, with segments, an echo and a bell
- Nord colors; state kept between runs
- Config file in Lisp: `define-key` and `define-theme`

## How it works

Yogi is split in three. `code/core` holds everything that is not
drawing: paths, directory listings, history, file operations, keymaps.
`code/workbench` holds what any window needs, and `code/ui/gtk` draws it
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

| Key         | Does                       |
| ----------- | -------------------------- |
| `M-x`       | command palette            |
| `C-l`       | type a location            |
| `C-x C-f`   | Quick Open a file          |
| `M-s g`     | search text in the project |
| `M-s f`     | search for files by name   |
| `C-x p p`   | open a project             |
| `C-x 3`     | split into two panes       |
| `F9`        | toggle the sidebar         |
| `C-x C-s`   | save the buffer            |
| `m` `C` `R` | in dired: mark, copy, move |

All the keys are in [docs/keybindings.md](docs/keybindings.md).

## Configuration

`~/.config/yogi/config.lisp` is read at start, and again by the
`reload-config` command, in the package `yogi-user`. A file with an error
does not stop yogi; the error shows in the status line and in `*messages*`.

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
  :css ".status-line { font-style: italic; }"
  :enable t)

;; Settings of the kind :config
(setf (setting :history-limit) 200)

;; Seconds a command's echo stays in the status line; NIL keeps it until
;; the next command runs. Alerts go to the bell either way.
(setf (setting :echo-seconds) 8)

;; Settings of a text: for all, for a mode, for one buffer. A mode has
;; a value over all, and a buffer over its mode.
(setf (setting :tab-width) 4)
(setf (mode-setting :text :word-wrap) t)
(setf (mode-setting :lisp :word-wrap) nil)
```

The settings of a text are `:tab-width` `:indent-width`
`:indent-with-tabs` `:word-wrap` `:line-numbers` `:fill-column` (80),
`:auto-fill` `:fill-style` `:show-fill-column`, `:scroll-beyond-last-line`
(true: blank room under the last line, as in VS Code, so the text keeps its
place when the window changes height), `:basket-scroll-beyond-last-row`
(true: the same for the rows of a section of the sidebar that scrolls, so
they keep their place when a line between sections is dragged),
`:max-colored-line` and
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

Keymaps: `:window` `:frame` `:pane` `:dired` `:minibuffer` `:prompt`
`:special` `:special-list` `:basket` `:places-basket`
`:scribe-basket` `:buffers-basket` `:yogit-basket` `:extensions-basket`
`:search-basket` `:search` `:search-list` `:search-panel`
`:search-panel-list` `:lisp` `:auto-fill`. A keymap inherits the keys of
its parent: every basket keymap has those of `:basket`, which has those of
`:special-list`, which has those of `:special`; the Command Palette,
`:minibuffer`, has those of `:special` too, for its entry and its list.
Roles: `:accent`
`:on-accent` `:accent-text` `:folder` `:marked` `:danger`
`:danger-pressed` `:on-danger` `:focus` `:handle`.

## Plans

- Extensions view
- Guix package

## Documentation

- [docs/keybindings.md](docs/keybindings.md): every key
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

