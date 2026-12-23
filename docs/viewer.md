# The viewer

Files that have a viewer open in the pane as they look, and not as text.
Images have one. A double click or Return on an image in a listing opens it,
as it does a text. The setting `:open-viewers` set to `nil` sends them to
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
fit) and the turns. The page is drawn by `YOGI/VIEW/GTK/VIEWER`, through the
generics `adjust-viewer` and `reload-viewer`. The PDF viewer will be added
the same way.
