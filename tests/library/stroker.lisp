(defpackage :yogi-tests/library/stroker
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi/library/path
                #:make-path
                #:map-path
                #:path-bounds
                #:path-line-to
                #:path-move-to)
  (:import-from :yogi/library/stroker
                #:flatten-path
                #:stroke-outline)
  (:documentation "Tests of the outline of a stroke: its box for the caps
and the joins, and the pieces that a dash makes."))

(in-package :yogi-tests/library/stroker)

(in-suite library-suite)

(defun line (x0 y0 x1 y1)
  "Return the path of the line from (X0, Y0) to (X1, Y1)."
  (let ((path (make-path)))
    (path-move-to path x0 y0)
    (path-line-to path x1 y1)
    path))

(defun box (path)
  "Return the box of PATH as a list of four numbers, rounded to a tenth."
  (multiple-value-bind (x0 y0 x1 y1) (path-bounds path)
    (mapcar (lambda (v) (/ (round (* 10 v)) 10d0)) (list x0 y0 x1 y1))))

(defun move-count (path)
  "Return how many parts PATH starts."
  (let ((n 0))
    (map-path (lambda (op &rest ignore)
                (declare (ignore ignore))
                (when (eq op :move) (incf n)))
              path)
    n))

(test a-butt-line-is-a-rectangle-as-wide-as-the-width
  "A line of width 2 from (0, 0) to (10, 0) fills the box from y -1 to 1."
  (is (equal '(0d0 -1d0 10d0 1d0)
             (box (stroke-outline (line 0 0 10 0) :width 2)))))

(test a-square-cap-reaches-half-the-width-past-the-end
  "Square caps add one to each end of a line of width 2."
  (is (equal '(-1d0 -1d0 11d0 1d0)
             (box (stroke-outline (line 0 0 10 0) :width 2
                                                  :cap :square)))))

(test a-round-cap-stays-within-half-the-width-of-the-end
  "A round cap is within the square cap and goes past the butt end."
  (destructuring-bind (x0 y0 x1 y1)
      (box (stroke-outline (line 0 0 10 0) :width 2 :cap :round))
    (is (= -1d0 x0))
    (is (= 11d0 x1))
    (is (<= -1d0 y0))
    (is (>= 1d0 y1))))

(test a-dash-cuts-a-line-into-marks
  "A line of 10 dashed 2 on and 2 off has three marks: 0-2, 4-6 and 8-10."
  (is (= 3 (move-count
            (stroke-outline (line 0 0 10 0) :width 1 :dash '(2 2))))))

(test a-phase-starts-the-dash-late
  "With a phase of 2 the first mark is gone: marks at 2-4 and 6-8."
  (is (= 2 (move-count
            (stroke-outline (line 0 0 10 0) :width 1 :dash '(2 2)
                                            :phase 2)))))

(test flattening-keeps-the-points-of-lines
  "A path of two lines is one open part of three points."
  (let ((path (make-path)))
    (path-move-to path 0 0)
    (path-line-to path 5 0)
    (path-line-to path 5 5)
    (let ((parts (flatten-path path 0.1d0)))
      (is (= 1 (length parts)))
      (is (= 3 (length (first (first parts)))))
      (is (null (second (first parts)))))))
