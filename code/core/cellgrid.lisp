(defpackage :yogi/core/cellgrid
  (:use :cl)
  (:export #:device-cell
           #:grid-fit
           #:clamp-top
           #:bottom-top
           #:scrolled-top
           #:cell-at
           #:make-selection
           #:selection
           #:selection-anchor-line
           #:selection-anchor-col
           #:selection-head-line
           #:selection-head-col
           #:selection-empty-p
           #:selection-bounds
           #:selection-row-span)
  (:documentation "The arithmetic of a grid of cells that is drawn on whole
device pixels, as the terminal of VS Code draws its own, and of the lines
and cells that a person has selected in it, whatever draws it.

A cell is a whole number of device pixels wide and high, whatever the
scale of the screen is, so that the cells of a row, and the rows, lie on the
pixels and not between them. The width of a cell is the width of a
character, rounded down, and its height the height of a line, rounded up,
as xterm.js does it, so that nothing a cell holds is cut off at its foot.

Lines are numbered from 0, the first line there is, and cells from 0 at the
left of a line. Positions of the pixels are in the device pixels of the grid,
from its top left corner."))

(in-package :yogi/core/cellgrid)

;;; Code:

;;; Metrics

(defun device-cell (char-width char-height)
  "Return the width and the height, as whole device pixels, of a cell for
a character CHAR-WIDTH wide and a line CHAR-HEIGHT high, both in device
pixels and not whole: the width rounded down and the height rounded up,
and neither under 1."
  (values (max 1 (floor char-width))
          (max 1 (ceiling char-height))))

(defun grid-fit (width height cell-width cell-height
                 &key (margin 0) (minimum-rows 2) (minimum-cols 10))
  "Return the number of rows and the number of columns of cells that fit
in an area WIDTH by HEIGHT device pixels, with MARGIN pixels of it at the
left and at the right that no cell is in. There are never fewer than
MINIMUM-ROWS and MINIMUM-COLS."
  (values (max minimum-rows (floor height cell-height))
          (max minimum-cols (floor (- width (* 2 margin)) cell-width))))


;;; Scrolling

(defun bottom-top (lines rows)
  "Return the first line shown when the last of LINES lines is at the foot
of a screen of ROWS rows."
  (max 0 (- lines rows)))

(defun clamp-top (top lines rows)
  "Return TOP, the first line shown, kept to the lines there are: not under
0, and not past where the last of LINES lines is at the foot of ROWS rows."
  (max 0 (min top (bottom-top lines rows))))

(defun scrolled-top (top delta lines rows)
  "Return the first line shown after DELTA lines, a whole number, positive
for later lines, from the first line shown TOP."
  (clamp-top (+ top delta) lines rows))


;;; Places

(defun cell-at (x y cell-width cell-height top lines cols &key (margin 0))
  "Return the line and the cell under the point X, Y, in device pixels from
the top left of the grid, when TOP is the first line shown and there are
LINES lines of COLS cells, with MARGIN pixels before the first cell. The
point is kept to the lines and the cells there are. The third value is true
when the point is in the right half of its cell, as a caret is put."
  (let* ((raw (floor (- x margin) cell-width))
         (column (max 0 (min raw (1- cols))))
         (line (+ top (floor y cell-height))))
    (values (max 0 (min line (1- lines)))
            column
            (and (= raw column)
                 (>= (* 2 (- x margin (* column cell-width))) cell-width)))))


;;; Selection

(defstruct (selection (:constructor %make-selection) (:copier nil))
  "What is selected: the cell where it began, the ANCHOR, and the cell
where it ends now, the HEAD, each a line and a cell of it, in either order.
The cell of the head is not in it when the head comes after the anchor, as a
caret is between cells; the one of the anchor is in it then."
  (anchor-line 0)
  (anchor-col 0)
  (head-line 0)
  (head-col 0))

(defun make-selection (line col)
  "Return a selection that has begun at the cell COL of the line LINE, and
is empty."
  (%make-selection :anchor-line line :anchor-col col
                   :head-line line :head-col col))

(defun selection-empty-p (selection)
  "True when SELECTION has nothing in it."
  (and (= (selection-anchor-line selection) (selection-head-line selection))
       (= (selection-anchor-col selection) (selection-head-col selection))))

(defun selection-bounds (selection)
  "Return the first line and cell of SELECTION, and the line and the cell
after its last, whichever way it was made."
  (let ((al (selection-anchor-line selection))
        (ac (selection-anchor-col selection))
        (hl (selection-head-line selection))
        (hc (selection-head-col selection)))
    (if (or (< al hl) (and (= al hl) (<= ac hc)))
        (values al ac hl hc)
        (values hl hc al ac))))

(defun selection-row-span (selection line cols)
  "Return the first cell and the one after the last of the line LINE, of
COLS cells, that SELECTION has in it, or NIL when it has none of it."
  (unless (selection-empty-p selection)
    (multiple-value-bind (first-line first-col last-line last-col)
        (selection-bounds selection)
      (when (<= first-line line last-line)
        (let ((start (if (= line first-line) first-col 0))
              (end (if (= line last-line) last-col cols)))
          (when (< start end)
            (values start (min end cols))))))))
