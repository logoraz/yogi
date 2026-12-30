(defpackage :yogi/core/transcript
  (:use :cl)
  (:import-from :yogi/core/terminal
                #:char-width)
  (:export #:make-transcript
           #:transcript-length
           #:transcript-insert
           #:transcript-delete
           #:transcript-substring
           #:transcript-char
           #:transcript-style-at
           #:transcript-set-style
           #:transcript-wrap
           #:transcript-row-count
           #:transcript-row-bounds
           #:transcript-row-cells
           #:offset-place
           #:place-offset)
  (:documentation "The text of a REPL as the rows of a grid: one flat string,
with a style for each character, that is cut into rows of a number of cells,
at the newlines and where a row is full.

Offsets are characters from the start of the text. A row is the characters
from its start up to the next row's, without the newline that ended it. A
wide character takes two cells, and a row never ends in the middle of one.
Text that ends in a newline has an empty row after it, where the next
character goes, and so has text that fills a row to its last cell, so that
a cursor at the end has a cell to be in.

The rows are worked out when they are asked for and kept, and what is
changed in the text throws away the rows from the one that was changed on,
which is the last rows when the change is at the end, as nearly every
change of a REPL is."))

(in-package :yogi/core/transcript)

;;; Code:

(defstruct (transcript (:constructor %make-transcript) (:copier nil))
  "The TEXT, the STYLES of its characters, a small number each, the number
of COLS the rows are cut for, the START and the END of each row worked out,
and POS, where the next row to work out starts, which is past the end of
the text when all are."
  (text (make-array 256 :element-type 'character :adjustable t
                        :fill-pointer 0))
  (styles (make-array 256 :element-type '(unsigned-byte 8) :adjustable t
                          :fill-pointer 0))
  (cols 80)
  (starts (make-array 64 :adjustable t :fill-pointer 0))
  (ends (make-array 64 :adjustable t :fill-pointer 0))
  (pos 0))

(defun make-transcript (&optional (cols 80))
  "Return an empty transcript, cut into rows of COLS cells."
  (%make-transcript :cols (max 1 cols)))

(defun transcript-length (transcript)
  "Return how many characters the text of TRANSCRIPT has."
  (length (transcript-text transcript)))

(defun transcript-char (transcript offset)
  "Return the character of TRANSCRIPT at OFFSET."
  (char (transcript-text transcript) offset))

(defun transcript-style-at (transcript offset)
  "Return the style of the character of TRANSCRIPT at OFFSET."
  (aref (transcript-styles transcript) offset))

(defun transcript-set-style (transcript from to style)
  "Give the characters of TRANSCRIPT from FROM to TO the style STYLE."
  (let ((length (transcript-length transcript)))
    (fill (transcript-styles transcript) style :start (max 0 (min from length))
                                               :end (max 0 (min to length)))))

(defun transcript-substring (transcript from to)
  "Return the text of TRANSCRIPT from FROM to TO, kept to the text."
  (let ((length (transcript-length transcript)))
    (subseq (transcript-text transcript) (max 0 (min from length))
            (max 0 (min to length)))))


;;; Changing the text

(defun row-index (transcript offset)
  "Return the index of the last row of TRANSCRIPT, of those worked out, that
starts at or before OFFSET, or 0."
  (let ((starts (transcript-starts transcript))
        (low 0)
        (high (1- (length (transcript-starts transcript)))))
    (loop :while (<= low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (<= (aref starts middle) offset)
                    (setf low (1+ middle))
                    (setf high (1- middle)))))
    (max 0 high)))

(defun forget-rows (transcript offset)
  "Forget the rows of TRANSCRIPT from the one that has OFFSET on, so that
they are worked out again."
  (let ((starts (transcript-starts transcript)))
    (when (plusp (length starts))
      (let ((index (row-index transcript offset)))
        (setf (transcript-pos transcript) (aref starts index)
              (fill-pointer starts) index
              (fill-pointer (transcript-ends transcript)) index)))))

(defun transcript-insert (transcript offset string style)
  "Put STRING in the text of TRANSCRIPT at OFFSET, in the style STYLE, a
number."
  (let* ((text (transcript-text transcript))
         (styles (transcript-styles transcript))
         (length (length text))
         (count (length string)))
    (forget-rows transcript (min offset length))
    (dotimes (index count)
      (vector-push-extend #\Space text)
      (vector-push-extend 0 styles))
    (replace text text :start1 (+ offset count) :start2 offset :end2 length)
    (replace styles styles :start1 (+ offset count) :start2 offset
                           :end2 length)
    (replace text string :start1 offset)
    (fill styles style :start offset :end (+ offset count))
    (when (zerop (length (transcript-starts transcript)))
      (setf (transcript-pos transcript) 0))
    offset))

(defun transcript-delete (transcript from to)
  "Take the text of TRANSCRIPT from FROM to TO out of it."
  (let* ((text (transcript-text transcript))
         (styles (transcript-styles transcript))
         (length (length text))
         (to (min to length))
         (from (min from to)))
    (forget-rows transcript from)
    (replace text text :start1 from :start2 to :end2 length)
    (replace styles styles :start1 from :start2 to :end2 length)
    (setf (fill-pointer text) (- length (- to from))
          (fill-pointer styles) (- length (- to from)))
    (when (zerop (length (transcript-starts transcript)))
      (setf (transcript-pos transcript) 0))
    from))


;;; Rows

(defun scan-row (transcript start)
  "Return where the row that starts at START ends and where the next one
starts: its end, the offset after its last character, and the start of the
next row, which is past the end of the text when there is none."
  (let* ((text (transcript-text transcript))
         (length (length text))
         (cols (transcript-cols transcript))
         (cells 0)
         (index start))
    (loop
      (when (= index length)
        (return (if (and (plusp cells) (>= cells cols))
                    (values index length)
                    (values index (1+ length)))))
      (let ((char (char text index)))
        (when (char= char #\Newline)
          (return (values index (1+ index))))
        (let ((width (min 2 (max 1 (char-width char)))))
          (when (and (> (+ cells width) cols) (plusp cells))
            (return (values index index)))
          (incf cells width)
          (incf index))))))

(defun ensure-rows (transcript)
  "Work out the rows of TRANSCRIPT that are not."
  (let ((length (length (transcript-text transcript))))
    (loop :while (<= (transcript-pos transcript) length)
          :do (let ((start (transcript-pos transcript)))
                (multiple-value-bind (end next) (scan-row transcript start)
                  (vector-push-extend start (transcript-starts transcript))
                  (vector-push-extend end (transcript-ends transcript))
                  (setf (transcript-pos transcript) next))))))

(defun transcript-wrap (transcript cols)
  "Cut the rows of TRANSCRIPT for COLS cells, which works them out again
when that is not what they were cut for."
  (let ((cols (max 1 cols)))
    (unless (= cols (transcript-cols transcript))
      (setf (transcript-cols transcript) cols
            (transcript-pos transcript) 0
            (fill-pointer (transcript-starts transcript)) 0
            (fill-pointer (transcript-ends transcript)) 0))
    cols))

(defun transcript-row-count (transcript)
  "Return how many rows TRANSCRIPT has."
  (ensure-rows transcript)
  (length (transcript-starts transcript)))

(defun transcript-row-bounds (transcript row)
  "Return the offset where ROW starts and the one after its last character,
or NIL when there is no such row."
  (ensure-rows transcript)
  (when (< -1 row (length (transcript-starts transcript)))
    (values (aref (transcript-starts transcript) row)
            (aref (transcript-ends transcript) row))))

(defun transcript-row-cells (transcript row style-function)
  "Return the characters and the attributes of the cells of ROW, as a string
and a vector of as many cells as the rows have, a wide character followed by
a cell of the character code 0, and the rest blank. STYLE-FUNCTION is called
with the offset of each character and returns its attribute. Both are NIL for
a row that is not there."
  (multiple-value-bind (start end) (transcript-row-bounds transcript row)
    (when start
      (let* ((cols (transcript-cols transcript))
             (chars (make-string cols :initial-element #\Space))
             (attrs (make-array cols :element-type 'fixnum
                                     :initial-element 0))
             (cell 0))
        (loop :for offset :from start :below end
              :for char := (char (transcript-text transcript) offset)
              :for width := (min 2 (max 1 (char-width char)))
              :while (<= (+ cell width) cols)
              :do (let ((attr (funcall style-function offset)))
                    (setf (char chars cell) char
                          (aref attrs cell) attr)
                    (when (= width 2)
                      (setf (char chars (1+ cell)) (code-char 0)
                            (aref attrs (1+ cell)) attr))
                    (incf cell width)))
        (values chars attrs)))))


;;; Places

(defun offset-place (transcript offset)
  "Return the row and the cell of OFFSET in TRANSCRIPT. An offset at the
end of a row that is full is in the next row, as one that has been made
for it is."
  (ensure-rows transcript)
  (let* ((offset (max 0 (min offset (transcript-length transcript))))
         (row (row-index transcript offset))
         (start (aref (transcript-starts transcript) row))
         (cell 0))
    (loop :for index :from start :below offset
          :do (incf cell (min 2 (max 1 (char-width
                                        (char (transcript-text transcript)
                                              index))))))
    (values row cell)))

(defun place-offset (transcript row cell)
  "Return the offset of TRANSCRIPT at the cell CELL of ROW: the character
that takes the cell, kept to the row, so that a cell past its end is the end
of the row. A cell of a wide character is the character."
  (multiple-value-bind (start end) (transcript-row-bounds transcript row)
    (if (null start)
        (transcript-length transcript)
        (let ((cells 0)
              (offset start))
          (loop :while (and (< offset end) (< cells cell))
                :do (incf cells
                          (min 2 (max 1 (char-width
                                         (char (transcript-text transcript)
                                               offset)))))
                    (incf offset))
          offset))))
