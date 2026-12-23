(defpackage :yogi/library/pdf-text
  (:use :cl)
  (:import-from :yogi/library/matrix
                #:transform-point
                #:transform-distance)
  (:import-from :yogi/library/canvas
                #:canvas
                #:canvas-clip
                #:canvas-concat
                #:canvas-fill
                #:canvas-image
                #:canvas-restore
                #:canvas-save
                #:canvas-stroke)
  (:import-from :yogi/library/pdf-content
                #:*text-sink*
                #:render-page)
  (:export #:extract-page-text
           #:ptext
           #:ptext-p
           #:ptext-empty
           #:ptext-string
           #:ptext-length
           #:ptext-substring
           #:ptext-search
           #:ptext-rects
           #:ptext-position-at
           #:ptext-word-range
           #:ptext-line-range)
  (:documentation "The text of a page of a PDF: where each character is,
and what order they are read in, so that text can be searched for, shown
where it is, selected with the mouse and copied.

EXTRACT-PAGE-TEXT runs the page with no drawing, and takes each glyph that
the fonts give a character for. The glyphs are put in runs, the glyphs that
go on from one another along a line, and the runs are put in the order that
they are read in by cutting the page along the white bands between them,
across first, so that columns are read one after the other, and then
down. Between words a space is put in, and a new line between lines; those
are characters that have no box. A glyph that is drawn twice in the same
place, as a fake bold is, is kept once.

The coordinates are those of the page in points, the origin at the lower
left of its crop box, the y axis going up, turned as the page is. Nothing
here needs yogi or a window."))

(in-package :yogi/library/pdf-text)

;;; Code:

(defclass null-canvas (canvas)
  ()
  (:documentation "A canvas that draws nothing, to run a page on to find
its text."))

(defmethod canvas-save ((canvas null-canvas)) nil)
(defmethod canvas-restore ((canvas null-canvas)) nil)
(defmethod canvas-concat ((canvas null-canvas) matrix)
  (declare (ignore matrix)) nil)
(defmethod canvas-clip ((canvas null-canvas) path rule)
  (declare (ignore path rule)) nil)
(defmethod canvas-fill ((canvas null-canvas) path color rule)
  (declare (ignore path color rule)) nil)
(defmethod canvas-stroke ((canvas null-canvas) path color stroke)
  (declare (ignore path color stroke)) nil)
(defmethod canvas-image ((canvas null-canvas) image)
  (declare (ignore image)) nil)

;;; Glyphs

(defstruct (glyph (:copier nil))
  "A glyph that was shown: its TEXT, the box X0 Y0 X1 Y1 around it, its
SIZE in points, the QUARTER that its baseline points to, 0 being to the
right, and the BASE, the position of its baseline across the direction of
the text."
  (text "" :type string)
  (x0 0d0 :type double-float) (y0 0d0 :type double-float)
  (x1 0d0 :type double-float) (y1 0d0 :type double-float)
  (size 1d0 :type double-float)
  (quarter 0 :type fixnum)
  (base 0d0 :type double-float))

(defun make-glyph-from (text matrix bx0 by0 bx1 by1)
  "Return the glyph of TEXT whose box from BX0, BY0 to BX1, BY1, in em, is
taken by MATRIX to the page, or NIL when it has no size."
  (flet ((at (x y) (transform-point matrix x y)))
    (multiple-value-bind (ax ay) (at bx0 by0)
      (multiple-value-bind (bx by) (at bx1 by0)
        (multiple-value-bind (cx cy) (at bx1 by1)
          (multiple-value-bind (dx dy) (at bx0 by1)
            (multiple-value-bind (ux uy) (transform-distance matrix 1d0 0d0)
              (multiple-value-bind (vx vy)
                  (transform-distance matrix 0d0 1d0)
                (glyph-from-corners
                 text matrix (sqrt (+ (* vx vx) (* vy vy)))
                 (mod (round (atan uy ux) (/ pi 2)) 4)
                 (list ax bx cx dx) (list ay by cy dy))))))))))

(defun glyph-from-corners (text matrix size quarter xs ys)
  "Return the glyph of TEXT with the corners XS, YS, or NIL when it has no
size. MATRIX gives where its origin is, SIZE and QUARTER what it is."
  (let ((x0 (reduce #'min xs)) (x1 (reduce #'max xs))
        (y0 (reduce #'min ys)) (y1 (reduce #'max ys)))
    (when (and (plusp size) (< (- x1 x0) 1d6) (< (- y1 y0) 1d6))
      (multiple-value-bind (ox oy) (transform-point matrix 0d0 0d0)
        (make-glyph :text text :x0 x0 :y0 y0 :x1 x1 :y1 y1
                    :size size :quarter quarter
                    :base (if (member quarter '(0 2)) oy ox))))))

(defun expand-ligatures (text)
  "Return TEXT with the ligatures of Unicode written as their letters."
  (if (some (lambda (c) (<= #xFB00 (char-code c) #xFB06)) text)
      (with-output-to-string (out)
        (loop :for c :across text
              :do (let ((r (case (char-code c)
                             (#xFB00 "ff") (#xFB01 "fi") (#xFB02 "fl")
                             (#xFB03 "ffi") (#xFB04 "ffl") (#xFB05 "st")
                             (#xFB06 "st"))))
                    (if r (write-string r out) (write-char c out)))))
      text))

(defun collect-glyphs (page)
  "Return the glyphs of PAGE in the order that they are shown."
  (let ((glyphs '()))
    (let ((*text-sink*
            (lambda (text matrix x0 y0 x1 y1)
              (let ((glyph (make-glyph-from (expand-ligatures text)
                                            matrix x0 y0 x1 y1)))
                (when glyph (push glyph glyphs))))))
      (handler-case (render-page page (make-instance 'null-canvas))
        (error () nil)))
    (nreverse glyphs)))

;;; Runs

(defstruct (run (:copier nil))
  "Glyphs that go on from one another along a line, the GLYPHS last first
while it is made, and the box of them."
  (glyphs '() :type list)
  (x0 0d0 :type double-float) (y0 0d0 :type double-float)
  (x1 0d0 :type double-float) (y1 0d0 :type double-float)
  (size 1d0 :type double-float)
  (quarter 0 :type fixnum)
  (base 0d0 :type double-float))

(defun along-start (glyph)
  "Return where GLYPH starts along its line, and where it ends."
  (ecase (glyph-quarter glyph)
    (0 (values (glyph-x0 glyph) (glyph-x1 glyph)))
    (2 (values (- (glyph-x1 glyph)) (- (glyph-x0 glyph))))
    (1 (values (glyph-y0 glyph) (glyph-y1 glyph)))
    (3 (values (- (glyph-y1 glyph)) (- (glyph-y0 glyph))))))

(defun same-place-p (a b)
  "True when the glyphs A and B are the same character in the same place,
as a fake bold draws it."
  (and (string= (glyph-text a) (glyph-text b))
       (let* ((width (min (abs (- (glyph-x1 a) (glyph-x0 a)))
                          (abs (- (glyph-y1 a) (glyph-y0 a)))))
              (tolerance (max (* 0.02d0 (glyph-size a))
                              (min (* 0.1d0 (glyph-size a))
                                   (* 0.3d0 width)))))
         (and (< (abs (- (glyph-x0 a) (glyph-x0 b))) tolerance)
              (< (abs (- (glyph-y0 a) (glyph-y0 b))) tolerance)))))

(defun continues-p (run glyph)
  "True when GLYPH goes on from the last glyph of RUN along the line."
  (let ((last (first (run-glyphs run))))
    (and (= (run-quarter run) (glyph-quarter glyph))
         (< (abs (- (run-base run) (glyph-base glyph)))
            (* 0.35d0 (run-size run)))
         (multiple-value-bind (s e) (along-start last)
           (declare (ignore s))
           (let ((start (along-start glyph)))
             (<= (* -0.6d0 (run-size run))
                 (- start e)
                 (* 1.2d0 (run-size run))))))))

(defun add-glyph (run glyph)
  "Add GLYPH to the end of RUN, widening its box."
  (push glyph (run-glyphs run))
  (setf (run-x0 run) (min (run-x0 run) (glyph-x0 glyph))
        (run-y0 run) (min (run-y0 run) (glyph-y0 glyph))
        (run-x1 run) (max (run-x1 run) (glyph-x1 glyph))
        (run-y1 run) (max (run-y1 run) (glyph-y1 glyph)))
  run)

(defun new-run (glyph)
  "Return a run of only GLYPH."
  (make-run :glyphs (list glyph)
            :x0 (glyph-x0 glyph) :y0 (glyph-y0 glyph)
            :x1 (glyph-x1 glyph) :y1 (glyph-y1 glyph)
            :size (glyph-size glyph) :quarter (glyph-quarter glyph)
            :base (glyph-base glyph)))

(defun make-runs (glyphs)
  "Return the runs of GLYPHS, in the order that they were shown."
  (let ((runs '()) (current nil))
    (dolist (glyph glyphs)
      (cond ((and current (continues-p current glyph))
             (unless (some (lambda (g) (same-place-p g glyph))
                           (subseq (run-glyphs current) 0
                                   (min 3 (length (run-glyphs current)))))
               (add-glyph current glyph)))
            (t (when current (push current runs))
               (setf current (new-run glyph)))))
    (when current (push current runs))
    (remove-if (lambda (run)
                 (every (lambda (g)
                          (every (lambda (c)
                                   (member c '(#\Space #\Tab #\Newline
                                               #\Return #\No-break_space)))
                                 (glyph-text g)))
                        (run-glyphs run)))
               (nreverse runs))))

;;; Reading order

(defun median-size (runs)
  "Return the middle of the sizes of RUNS."
  (let ((sizes (sort (mapcar #'run-size runs) #'<)))
    (nth (floor (length sizes) 2) sizes)))

(defun gap-in (runs low high min-gap)
  "Return the middle of the first white band of at least MIN-GAP across
the runs, going by LOW and HIGH, the functions that give the least and the
greatest coordinate of a run, or NIL."
  (let ((items (sort (mapcar (lambda (r) (cons (funcall low r)
                                               (funcall high r)))
                             runs)
                     #'< :key #'car))
        (reach nil))
    (loop :for (start . end) :in items
          :do (when (and reach (>= (- start reach) min-gap))
                (return-from gap-in (/ (+ start reach) 2)))
              (setf reach (if reach (max reach end) end)))
    nil))

(defun order-runs (runs size)
  "Return RUNS in the order that they are read: cut across by a white band
of a column width first, then along by any white band, and a block with
neither has its runs put into lines, top first."
  (cond
    ((null (rest runs)) runs)
    (t
     (let ((across (gap-in runs #'run-x0 #'run-x1 (* 1.3d0 size))))
       (if across
           (append (order-runs (remove-if-not (lambda (r)
                                                (< (/ (+ (run-x0 r)
                                                         (run-x1 r))
                                                      2)
                                                   across))
                                              runs)
                               size)
                   (order-runs (remove-if (lambda (r)
                                            (< (/ (+ (run-x0 r) (run-x1 r))
                                                  2)
                                               across))
                                          runs)
                               size))
           (let ((down (gap-in runs (lambda (r) (- (run-y1 r)))
                               (lambda (r) (- (run-y0 r)))
                               (* 0.3d0 size))))
             (if down
                 (let ((cut (- down)))
                   (append (order-runs
                            (remove-if-not (lambda (r)
                                             (> (/ (+ (run-y0 r) (run-y1 r))
                                                   2)
                                                cut))
                                           runs)
                            size)
                           (order-runs
                            (remove-if (lambda (r)
                                         (> (/ (+ (run-y0 r) (run-y1 r)) 2)
                                            cut))
                                       runs)
                            size)))
                 (sort-lines runs))))))))

(defun sort-lines (runs)
  "Return RUNS, a block that has no white band, with the runs of a line
together, left to right, the lines from the top."
  (let ((lines '()))
    (dolist (run (sort (copy-list runs) #'> :key #'run-y1))
      (let ((line (find-if (lambda (l)
                             (let ((first (first l)))
                               (< (abs (- (run-base first) (run-base run)))
                                  (* 0.5d0 (run-size first)))))
                           lines)))
        (if line
            (setf (cdr (last line)) (list run))
            (setf lines (append lines (list (list run)))))))
    (loop :for line :in lines
          :append (sort (copy-list line) #'< :key #'run-x0))))

;;; The text

(defstruct (tchar (:copier nil))
  "A character of the text of a page: the CHAR, its box, and the LINE that
it is in. A SPACE is a character that was put in between words and lines,
with no box of its own."
  (char #\Space :type character)
  (x0 0d0 :type double-float) (y0 0d0 :type double-float)
  (x1 0d0 :type double-float) (y1 0d0 :type double-float)
  (line 0 :type fixnum)
  (space nil))

(defstruct (ptext (:copier nil))
  "The text of a page: the TCHARS, a vector in reading order, the STRING
they make, and the LINES, a vector of (START END) of them."
  (chars (vector) :type simple-vector)
  (string "" :type simple-string)
  (lines (vector) :type simple-vector))

(defun ptext-empty ()
  "Return a text that has no characters."
  (make-ptext))

(defun ptext-length (text)
  "Return how many characters TEXT has."
  (length (ptext-chars text)))

(defun ptext-substring (text start end)
  "Return the characters of TEXT from START to END."
  (let ((n (ptext-length text)))
    (subseq (ptext-string text) (max 0 (min start n)) (max 0 (min end n)))))

(defun glyph-chars (glyph line)
  "Return the tchars of GLYPH, which are one for each character of its
text, the box divided between them along the line."
  (let* ((text (glyph-text glyph)) (n (length text)))
    (loop :for ch :across text :for i :from 0
          :collect
          (let ((f0 (/ i n 1d0)) (f1 (/ (1+ i) n 1d0)))
            (flet ((cut (a b) (+ a (* f0 (- b a))))
                   (cut1 (a b) (+ a (* f1 (- b a)))))
              (if (member (glyph-quarter glyph) '(0 2))
                  (make-tchar :char ch :line line
                              :x0 (cut (glyph-x0 glyph) (glyph-x1 glyph))
                              :x1 (cut1 (glyph-x0 glyph) (glyph-x1 glyph))
                              :y0 (glyph-y0 glyph) :y1 (glyph-y1 glyph))
                  (make-tchar :char ch :line line
                              :y0 (cut (glyph-y0 glyph) (glyph-y1 glyph))
                              :y1 (cut1 (glyph-y0 glyph) (glyph-y1 glyph))
                              :x0 (glyph-x0 glyph) :x1 (glyph-x1 glyph))))))))

(defun space-char (previous line)
  "Return a space that follows the tchar PREVIOUS, in LINE."
  (make-tchar :char (if (eq line :new) #\Newline #\Space)
              :line (if previous (tchar-line previous) 0)
              :x0 (if previous (tchar-x1 previous) 0d0)
              :x1 (if previous (tchar-x1 previous) 0d0)
              :y0 (if previous (tchar-y0 previous) 0d0)
              :y1 (if previous (tchar-y1 previous) 0d0)
              :space t))

(defun build-text (runs)
  "Return the ptext that RUNS, in the order they are read, make."
  (let ((chars '()) (line -1) (previous-run nil) (last nil))
    (dolist (run runs)
      (let* ((same-line (and previous-run
                             (= (run-quarter previous-run)
                                (run-quarter run))
                             (< (abs (- (run-base previous-run)
                                        (run-base run)))
                                (* 0.5d0 (run-size run)))
                             (<= (run-x0 previous-run) (run-x0 run))))
             (glyphs (reverse (run-glyphs run))))
        (cond ((null previous-run) (incf line))
              (same-line
               (when last (push (setf last (space-char last line)) chars)))
              (t (when last
                   (push (setf last (space-char last :new)) chars))
                 (incf line)))
        (let ((before nil))
          (dolist (glyph glyphs)
            (when (and before
                       (let ((gap (multiple-value-bind (s e)
                                      (along-start before)
                                    (declare (ignore s))
                                    (- (along-start glyph) e))))
                         (> gap (* 0.18d0 (glyph-size glyph))))
                       (not (char= #\Space
                                   (char (glyph-text glyph) 0)))
                       (not (char= #\Space
                                   (char (glyph-text before)
                                         (1- (length
                                              (glyph-text before)))))))
              (push (setf last (space-char last line)) chars))
            (dolist (c (glyph-chars glyph line))
              (push c chars) (setf last c))
            (setf before glyph)))
        (setf previous-run run)))
    (let* ((vector (coerce (nreverse chars) 'simple-vector))
           (string (map 'simple-string #'tchar-char vector))
           (lines '()) (start 0))
      (loop :for i :from 1 :to (length vector)
            :do (when (or (= i (length vector))
                          (/= (tchar-line (aref vector i))
                              (tchar-line (aref vector start))))
                  (push (list start i) lines)
                  (setf start i)))
      (make-ptext :chars vector :string string
                  :lines (coerce (nreverse lines) 'simple-vector)))))

(defun extract-page-text (page)
  "Return the ptext of PAGE."
  (let* ((glyphs (collect-glyphs page))
         (runs (make-runs glyphs)))
    (if runs
        (build-text (order-runs runs (max 1d0 (median-size runs))))
        (make-ptext))))

;;; Searching and selecting

(defun ptext-search (text query &key (case-fold t))
  "Return the places where QUERY is in TEXT, as a list of (START . END),
in order. A line break and a space are the same, and the case does not
matter unless CASE-FOLD is false."
  (let* ((q (substitute #\Space #\Newline query))
         (n (length q)) (hits '()))
    (when (plusp n)
      (let ((hay (substitute #\Space #\Newline (ptext-string text))))
        (loop :with at := 0
              :for found := (search q hay :start2 at
                                          :test (if case-fold
                                                    #'char-equal #'char=))
              :while found
              :do (push (cons found (+ found n)) hits)
                  (setf at (+ found (max 1 n))))))
    (nreverse hits)))

(defun ptext-rects (text start end)
  "Return the boxes of the characters of TEXT from START to END, as a list
of (X0 Y0 X1 Y1), one for each line."
  (let ((chars (ptext-chars text)) (rects '()) (current nil) (line nil))
    (loop :for i :from (max 0 start) :below (min end (length chars))
          :for c := (aref chars i)
          :do (unless (tchar-space c)
                (if (and current (eql line (tchar-line c)))
                    (setf (first current) (min (first current) (tchar-x0 c))
                          (second current) (min (second current)
                                                (tchar-y0 c))
                          (third current) (max (third current) (tchar-x1 c))
                          (fourth current) (max (fourth current)
                                                (tchar-y1 c)))
                    (progn (when current (push current rects))
                           (setf line (tchar-line c)
                                 current (list (tchar-x0 c) (tchar-y0 c)
                                               (tchar-x1 c) (tchar-y1 c)))))))
    (when current (push current rects))
    (nreverse rects)))

(defun ptext-position-at (text x y)
  "Return the place between two characters of TEXT that the point (X, Y)
of the page is nearest to, from 0 to the length: the line whose height
is nearest to Y is taken, and the place on it by X."
  (let ((chars (ptext-chars text)) (best nil) (best-distance nil))
    (when (zerop (length chars)) (return-from ptext-position-at 0))
    (loop :for (start end) :across (ptext-lines text)
          :do (let ((y0 most-positive-double-float)
                    (y1 most-negative-double-float))
                (loop :for i :from start :below end
                      :for c := (aref chars i)
                      :do (unless (tchar-space c)
                            (setf y0 (min y0 (tchar-y0 c))
                                  y1 (max y1 (tchar-y1 c)))))
                (when (<= y0 y1)
                  (let ((d (cond ((< y y0) (- y0 y))
                                 ((> y y1) (- y y1))
                                 (t 0d0))))
                    (when (or (null best-distance) (< d best-distance))
                      (setf best-distance d best (list start end)))))))
    (if (null best)
        0
        (destructuring-bind (start end) best
          (let ((place end))
            (loop :for i :from start :below end
                  :for c := (aref chars i)
                  :do (unless (tchar-space c)
                        (when (< x (/ (+ (tchar-x0 c) (tchar-x1 c)) 2))
                          (setf place i)
                          (return))))
            (when (and (= place end) (< end (length chars))
                       (not (zerop end)))
              (setf place end))
            place)))))

(defun word-char-p (c)
  "True when the character C is part of a word."
  (or (alphanumericp c) (find c "_'-")))

(defun ptext-word-range (text place)
  "Return the start and the end of the word that has the place PLACE of
TEXT in it or next to it; both are PLACE when there is none."
  (let* ((s (ptext-string text)) (n (length s))
         (at (cond ((and (< place n) (word-char-p (char s place))) place)
                   ((and (plusp place) (<= place n)
                         (word-char-p (char s (1- place))))
                    (1- place)))))
    (if (null at)
        (values place place)
        (values (let ((i at))
                  (loop :while (and (plusp i) (word-char-p (char s (1- i))))
                        :do (decf i))
                  i)
                (let ((i at))
                  (loop :while (and (< i n) (word-char-p (char s i)))
                        :do (incf i))
                  i)))))

(defun ptext-line-range (text place)
  "Return the start and the end of the line of TEXT that has the place
PLACE, without its break."
  (let ((lines (ptext-lines text)))
    (loop :for (start end) :across lines
          :do (when (<= start place end)
                (return-from ptext-line-range
                  (values start
                          (if (and (plusp end)
                                   (char= #\Newline
                                          (char (ptext-string text)
                                                (1- end))))
                              (1- end)
                              end)))))
    (values place place)))
