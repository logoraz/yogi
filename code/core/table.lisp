(defpackage :yogi/core/table
  (:use :cl)
  (:export #:table-step)
  (:documentation "The tables of Markdown, laid out as Emacs markdown-mode
does when Tab is pressed in one.

A table is the lines about the cursor that begin, after any blanks, with a
pipe. The cells of a line are what is between the pipes that are not
escaped with a backslash. The second line is the one of dashes, that gives
the alignment of each column: a colon at the left for the left, at the
right for the right and at both for the center. TABLE-STEP lays the whole
table out again, with each column as wide as its widest cell and each cell
aligned as its column says, and says where the cursor goes: the next cell
or the one before. After the last cell a row is added.

A pipe in a span of code ends the cell, as it does for GitHub unless it is
escaped, so nothing here knows about code. Cells are one character wide
each, whatever the character."))

(in-package :yogi/core/table)

;;; Code:

(defun blank-char-p (char)
  "True when CHAR is a space or a tab."
  (or (char= char #\Space) (char= char #\Tab)))

(defun line-start (text point)
  "Return where the line of TEXT that POINT is in begins."
  (let ((newline (position #\Newline text :end point :from-end t)))
    (if newline (1+ newline) 0)))

(defun line-end (text start)
  "Return where the line of TEXT that begins at START ends."
  (or (position #\Newline text :start start) (length text)))

(defun table-line-p (text start end)
  "True when the line of TEXT from START up to END is of a table: its
first character that is not a blank is a pipe."
  (let ((at (position-if-not #'blank-char-p text :start start :end end)))
    (and at (char= (char text at) #\|))))

(defun table-lines (text point)
  "Return the lines of the table that has POINT, as a list of (START .
END) places of TEXT, or NIL when the line of POINT is not of a table."
  (let* ((start (line-start text point))
         (end (line-end text start)))
    (when (table-line-p text start end)
      (let ((before '()) (after '()))
        (let ((from start))
          (loop :while (> from 0)
                :do (let* ((previous (line-start text (1- from)))
                           (stop (1- from)))
                      (if (table-line-p text previous stop)
                          (progn (push (cons previous stop) before)
                                 (setf from previous))
                          (return)))))
        (let ((from end))
          (loop :while (< from (length text))
                :do (let* ((next (1+ from))
                           (stop (line-end text next)))
                      (if (table-line-p text next stop)
                          (progn (push (cons next stop) after)
                                 (setf from stop))
                          (return)))))
        (append before (list (cons start end)) (nreverse after))))))

(defun pipe-places (text start end)
  "Return the places of the pipes that are not escaped on the line of TEXT
from START up to END, in order."
  (let ((places '()) (i start))
    (loop :while (< i end)
          :do (let ((char (char text i)))
                (cond ((char= char #\\) (incf i))
                      ((char= char #\|) (push i places))))
              (incf i))
    (nreverse places)))

(defun trim (string)
  "Return STRING without the blanks at its ends."
  (string-trim '(#\Space #\Tab) string))

(defun row-cells (text start end)
  "Return the cells of the line of TEXT from START up to END, as strings
without the blanks around them. What follows the last pipe is a cell when
it is not blank."
  (let* ((pipes (pipe-places text start end))
         (cells (loop :for (from to) :on pipes
                      :while to
                      :collect (trim (subseq text (1+ from) to))))
         (last (car (last pipes))))
    (if (and last (< (1+ last) end)
             (position-if-not #'blank-char-p text :start (1+ last)
                                                  :end end))
        (append cells (list (trim (subseq text (1+ last) end))))
        cells)))

(defun cell-index (text start end point)
  "Return the number of the cell of the line of TEXT from START up to END
that POINT is in, counted from 0, which is the first cell when POINT is
before the first pipe."
  (max 0 (1- (count-if (lambda (place) (< place point))
                       (pipe-places text start end)))))

(defun delimiter-cell-p (cell)
  "True when CELL is made of dashes, with a colon at either end."
  (let ((core (string-trim ":" cell)))
    (and (plusp (length core))
         (<= (- (length cell) (length core)) 2)
         (every (lambda (char) (char= char #\-)) core))))

(defun delimiter-row-p (cells)
  "True when CELLS, of a row, are those of the line of dashes."
  (and cells (every #'delimiter-cell-p cells)))

(defun cell-alignment (cell)
  "Return how the column whose cell on the line of dashes is CELL is
aligned: :LEFT, :RIGHT, :CENTER, or NIL when it says nothing."
  (let ((left (and (plusp (length cell)) (char= (char cell 0) #\:)))
        (right (and (plusp (length cell))
                    (char= (char cell (1- (length cell))) #\:))))
    (cond ((and left right) :center)
          (left :left)
          (right :right))))

(defun pad (string width alignment)
  "Return STRING made WIDTH characters long with spaces, put where
ALIGNMENT, :RIGHT, :CENTER or something else for the left, says."
  (let ((extra (max 0 (- width (length string)))))
    (case alignment
      (:right (concatenate 'string (make-string extra :initial-element #\Space)
                           string))
      (:center (let ((before (floor extra 2)))
                 (concatenate 'string
                              (make-string before :initial-element #\Space)
                              string
                              (make-string (- extra before)
                                           :initial-element #\Space))))
      (t (concatenate 'string string
                      (make-string extra :initial-element #\Space))))))

(defun delimiter-text (width alignment)
  "Return the cell of the line of dashes that is WIDTH characters long and
says ALIGNMENT."
  (flet ((dashes (count) (make-string (max 0 count) :initial-element #\-)))
    (case alignment
      (:left (concatenate 'string ":" (dashes (- width 1))))
      (:right (concatenate 'string (dashes (- width 1)) ":"))
      (:center (concatenate 'string ":" (dashes (- width 2)) ":"))
      (t (dashes width)))))

(defun render-row (indent cells widths alignments delimiter)
  "Return the line of a table that has CELLS in columns of WIDTHS, as
aligned by ALIGNMENTS, after INDENT. DELIMITER is true for the line of
dashes."
  (with-output-to-string (out)
    (write-string indent out)
    (write-char #\| out)
    (loop :for cell :in cells
          :for width :in widths
          :for alignment :in alignments
          :do (write-char #\Space out)
              (write-string (if delimiter
                                (delimiter-text width alignment)
                                (pad cell width alignment))
                            out)
              (write-string " |" out))))

(defun target-cell (row column rows columns delimiter step)
  "Return the row and the column of the cell that STEP, :FORWARD or
:BACKWARD, goes to from the cell at ROW and COLUMN of a table of ROWS rows
and COLUMNS columns, whose second row is the line of dashes when DELIMITER
is true. A row that does not exist yet, one past the last, is the one that
is to be added."
  (flet ((skip (r direction)
           (if (and delimiter (= r 1)) (+ r direction) r)))
    (ecase step
      (:forward
       (cond ((and (< (1+ column) columns) (not (and delimiter (= row 1))))
              (values row (1+ column)))
             (t (values (min rows (skip (1+ row) 1)) 0))))
      (:backward
       (if (and (plusp column) (not (and delimiter (= row 1))))
           (values row (1- column))
           (let ((r (skip (1- row) -1)))
             (if (< r 0)
                 (values 0 0)
                 (values r (1- columns)))))))))

(defun table-step (text point step)
  "Lay out the table of TEXT that has POINT, and go to the next cell when
STEP is :FORWARD or the one before when it is :BACKWARD. Return the start
and the end of the lines of the table, the text to put in their place, and
the place POINT goes to in the text that is then there, or NIL when POINT
is not in a table."
  (let ((lines (table-lines text point)))
    (when lines
      (let* ((indent (subseq text (car (first lines))
                             (position-if-not #'blank-char-p text
                                              :start (car (first lines)))))
             (rows (loop :for (start . end) :in lines
                         :collect (row-cells text start end)))
             (here (position-if (lambda (line) (<= (car line) point
                                                   (cdr line)))
                                lines))
             (columns (max 1 (reduce #'max rows :key #'length)))
             (delimiter (and (second rows) (delimiter-row-p (second rows))))
             (column (min (1- columns)
                          (cell-index text (car (nth here lines))
                                      (cdr (nth here lines)) point))))
        (multiple-value-bind (row to-column)
            (target-cell here column (length rows) columns delimiter step)
          (let* ((rows (mapcar (lambda (cells)
                                 (append cells
                                         (make-list (- columns
                                                       (length cells))
                                                    :initial-element "")))
                               rows))
                 (rows (if (>= row (length rows))
                           (append rows (list (make-list
                                               columns
                                               :initial-element "")))
                           rows))
                 (alignments (loop :for i :below columns
                                   :collect (and delimiter
                                                 (cell-alignment
                                                  (nth i (second rows))))))
                 (widths (loop :for i :below columns
                               :collect (max 3
                                             (loop :for cells :in rows
                                                   :for n :from 0
                                                   :unless (and delimiter
                                                                (= n 1))
                                                     :maximize
                                                     (length (nth i cells))))))
                 (strings (loop :for cells :in rows
                                :for n :from 0
                                :collect (render-row
                                          indent cells widths alignments
                                          (and delimiter (= n 1)))))
                 (new (format nil "~{~A~^~%~}" strings))
                 (offset (+ (loop :for string :in strings
                                  :repeat row
                                  :sum (1+ (length string)))
                            (length indent) 2
                            (loop :for width :in widths
                                  :repeat to-column
                                  :sum (+ width 3)))))
            (values (car (first lines)) (cdr (car (last lines)))
                    new (+ (car (first lines)) offset))))))))
