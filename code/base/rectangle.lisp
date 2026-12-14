(defpackage :yogi/base/rectangle
  (:use :cl)
  (:export #:rectangle-spans
           #:rectangle-width
           #:rectangle-lines
           #:delete-edits
           #:clear-edits
           #:open-edits
           #:string-edits
           #:yank-edits
           #:apply-edits)
  (:documentation "Rectangles of text, the columns between the mark and
the cursor on each line from one to the other, as Emacs has them. A
rectangle is worked out from the text and the offsets of its two corners
as SPANS, a list of (START END) for each line, which is short on a line
that does not reach the columns. What is done to it is a list of EDITS,
each (OFFSET DELETE INSERT): at OFFSET, take DELETE characters away and
put INSERT there. APPLY-EDITS does them, and the view does the same to
the text it shows. Nothing here needs a window."))

(in-package :yogi/base/rectangle)


;;; Code:

(defun line-start (text offset)
  "Return the offset of the start of the line of TEXT that OFFSET is in."
  (let ((p (position #\Newline text :end offset :from-end t)))
    (if p (1+ p) 0)))

(defun line-end (text offset)
  "Return the offset of the end of the line of TEXT that OFFSET is in."
  (or (position #\Newline text :start offset) (length text)))

(defun line-index (text offset)
  "Return how many lines of TEXT come before the one OFFSET is in."
  (count #\Newline text :end offset))

(defun column (text offset)
  "Return the column of OFFSET in TEXT."
  (- offset (line-start text offset)))

(defun rectangle-width (text mark point)
  "Return how many columns wide the rectangle of TEXT between the offsets
MARK and POINT is."
  (abs (- (column text mark) (column text point))))

(defun rectangle-spans (text mark point)
  "Return the rectangle of TEXT whose corners are the offsets MARK and
POINT, as a list of (START END), the offsets of what is in it on each
line, the first line first. A line that is shorter than the left edge has
an empty span at its end."
  (let* ((left (min (column text mark) (column text point)))
         (right (max (column text mark) (column text point)))
         (top (min (line-index text mark) (line-index text point)))
         (bottom (max (line-index text mark) (line-index text point)))
         (start (let ((at 0))
                  (dotimes (i top at)
                    (setf at (1+ (line-end text at)))))))
    (loop :for line :from top :to bottom
          :for at := start :then (1+ end)
          :for end := (line-end text at)
          :collect (list (min (+ at left) end) (min (+ at right) end)))))

(defun rectangle-lines (text spans)
  "Return what each of SPANS holds of TEXT, a list of strings."
  (loop :for (start end) :in spans
        :collect (subseq text start end)))

(defun blanks (count)
  "Return COUNT spaces."
  (make-string count :initial-element #\Space))

(defun delete-edits (spans)
  "Return the edits that take SPANS away."
  (loop :for (start end) :in spans
        :collect (list start (- end start) "")))

(defun clear-edits (spans)
  "Return the edits that put blanks where SPANS are."
  (loop :for (start end) :in spans
        :collect (list start (- end start) (blanks (- end start)))))

(defun open-edits (spans width)
  "Return the edits that put WIDTH blanks at the start of each of SPANS,
which moves what was there to the right."
  (loop :for (start nil) :in spans
        :collect (list start 0 (blanks width))))

(defun string-edits (spans string)
  "Return the edits that put STRING in place of what SPANS hold."
  (loop :for (start end) :in spans
        :collect (list start (- end start) string)))

(defun yank-edits (text offset lines)
  "Return the edits that put LINES, a list of strings, as a rectangle in
TEXT with its top left corner at OFFSET: each at the same column, on
the lines that follow. A line that is too short is padded with blanks,
and lines that the text does not have are added at its end."
  (let* ((column (column text offset))
         (first (line-index text offset))
         (total (1+ (count #\Newline text)))
         (edits '())
         (at (line-start text offset))
         (extra '()))
    (loop :for string :in lines
          :for line :from first
          :do (if (< line total)
                  (let* ((end (line-end text at))
                         (target (+ at column)))
                    (push (if (<= target end)
                              (list target 0 string)
                              (list end 0 (concatenate
                                           'string
                                           (blanks (- target end))
                                           string)))
                          edits)
                    (setf at (1+ end)))
                  (push (concatenate 'string (string #\Newline)
                                     (blanks column) string)
                        extra)))
    (when extra
      (push (list (length text) 0
                  (apply #'concatenate 'string (reverse extra)))
            edits))
    (nreverse edits)))

(defun apply-edits (text edits)
  "Return TEXT with EDITS done, which are each of (OFFSET DELETE INSERT)
and, in a list, are in order of OFFSET or not; they are done last first,
so that none moves the next. Edits at one offset end up in the order they
are in."
  (let ((result text))
    (dolist (edit (stable-sort (reverse edits) #'> :key #'first) result)
      (destructuring-bind (offset delete insert) edit
        (setf result (concatenate 'string
                                  (subseq result 0 offset)
                                  insert
                                  (subseq result (+ offset delete))))))))
