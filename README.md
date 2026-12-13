# Yogi

A configurable GTK4 File Manager in Common Lisp.

> **Status:** early development...

<!-- <p align="center">
  <img src="docs/images/tbd1.png"
       width="85%" vspace="15" align="absmiddle" />
</p>

<p align="center">
  <img src="docs/images/tbd2.png"
       width="85%" vspace="15" align="absmiddle" />
</p>
 -->
## Features

- Directory listing, one pane or two side by side
- Dired keys: mark, copy, move, trash, delete
- List or thumbnail grid (images, PDFs, videos)
- Branching history tree, with fuzzy search
- Address bar with completion and breadcrumbs
- `M-x` command palette in the address bar
- Search for files by name, results as they are found
- Sidebar rail: favorites, drives, bookmarks
- Emacs style key chords from one keymap registry
- Echo area with status segments
- Nord colors; state kept between runs

## How it works

Yogi is split in two. `code/base` holds everything that is not drawing:
paths, directory listings, history, file operations, keymaps. `code/view`
draws it with GTK4 and libadwaita through cl-gtk4. See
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
| `M-s f`   | search for files by name    |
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
| `(`       | list or thumbnails          |

## Plans

- Pane kinds and buffers, in the sidebar Buffers view
- A messages buffer
- Palette use counts kept between runs
- A user config file for theming and keybindings
- Extensions view
- A small text editor pane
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
  <img src="data/graphics/lisp-icon.png"
       height="150" vspace="15" align="absmiddle" />
</p>
