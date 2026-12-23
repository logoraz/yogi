# The viewer

Files that have a viewer open in the pane as they look, and not as text.
Images and PDFs have one. A double click or Return on one in a listing opens
it, as it does a text. The setting `:open-viewers` set to `nil` sends them to
the program of the desktop again.

## Keys

| Key          | Does                                          |
| ------------ | --------------------------------------------- |
| `+` or `=`   | zoom in                                       |
| `-`          | zoom out                                      |
| `0`          | fit all of the image to the pane              |
| `1`          | show it as big as it is                       |
| `r` / `R`    | turn a quarter to the right / to the left     |
| `n` or `SPC` | next image in the folder                      |
| `p` or `BS`  | image before, in the folder                   |
| `q`          | close, going back to where it was opened      |

The mouse works too: Control and the wheel zoom about the middle of what is
seen, the wheel and the scroll bars scroll, and dragging pans a zoomed image.

## PDF

A PDF has the keys above for zoom, fit, turn and quit, and these in front of
them. The pages are one under the other in the pane, and the file is read and
drawn by the library of yogi, with no other program.

| Key               | Does                                           |
| ----------------- | ---------------------------------------------- |
| `n` / `p`         | next page / page before                        |
| `PageDown` / `PageUp` | the same                                   |
| `<` / `>`         | first page / last page                         |
| `Home` / `End`    | the same                                       |
| `g`               | ask for a page number and go to it             |
| `SPC` / `BS`      | scroll a screen down / up                      |
| `/`               | ask what to search for, in all the pages       |
| `C-s` / `C-r`     | next hit / hit before; `C-s` asks with no search |
| `M-w` or `C-c`    | copy the selected text                         |
| `C-a`             | select all the text                            |
| `Escape`          | clear the search and the selection             |
| `f`               | fit the width of the page, or all of it        |

The mouse selects: drag over the text, double click a word, triple click a
line. A drag can go over pages. Hits are yellow, the current hit orange and
the selection blue. Scrolling says the page it reaches on the status line.

### Notes for PDFs

* The pages are drawn when they come near what is seen, one at a time between
  events, and let go of when they are far from it.
* The zoom is from 0.1 to 4, 1 being a point to a pixel. A page is not drawn
  with more than 16 million pixels; beyond that it is drawn smaller and
  stretched.
* Next and previous page do not go to the next file; the folder is not
  stepped through as with images.
* Text is as the file says it. A font without a map to Unicode, as a scan
  or a CID font with no ToUnicode, gives no text to search or copy.
* Notes drawn as annotations, as stamps, are not drawn.

## Notes

* The image starts fit to the pane. Stepping to the next one fits it again
  and clears the turn; the buffer stays the same one.
* Next and previous go round the images of the folder, in the order of a
  listing, and skip other files and folders.
* gdk-pixbuf reads the files, so the types are those that it has loaders
  for. A file it cannot read is said in the pane. A file with frames shows
  the first.
* The embedded orientation of a photo is applied.

## For code

`define-viewer name :types '("png" ...)` adds a viewer, in
`YOGI/CORE/VIEWER`. A `viewer-buffer` holds the path, the zoom (`nil` for
fit) and the turns. The page is drawn by `YOGI/UI/GTK/VIEWER`, through the
generics `adjust-viewer` and `reload-viewer`.

The PDF viewer is the same, with a `pdf-buffer` class given to
`define-viewer` by `:class`. `YOGI/CORE/PDF-VIEWER` holds the pages, the
search and the selection, with no toolkit; `YOGI/WORKBENCH/PDF-VIEWER` has the
keys, in the keymap `:pdf`, which `viewer-keymaps` puts before `:viewer`, and
the generics `show-pdf-state`, `scroll-pdf` and `copy-pdf-text`;
`YOGI/UI/GTK/PDF-VIEWER` draws the pages. The text of a page is from
`extract-page-text` in `pdf-text.lisp` of the library.
