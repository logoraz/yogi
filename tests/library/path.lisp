(defpackage :yogi/tests/library/path
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/matrix
                #:scaling-matrix
                #:translation-matrix)
  (:import-from :yogi/library/path
                #:copy-path
                #:make-path
                #:map-path
                #:path-bounds
                #:path-close
                #:path-current-point
                #:path-curve-to
                #:path-empty-p
                #:path-line-to
                #:path-list
                #:path-move-to
                #:path-quad-to
                #:path-rectangle
                #:transform-path)
  (:documentation "Tests for YOGI/LIBRARY/PATH."))

(in-package :yogi/tests/library/path)

;;; Code:

(in-suite library-suite)

(test a-new-path-is-empty
  "A path has nothing, no bounds and no current point."
  (let ((path (make-path)))
    (is (path-empty-p path))
    (is (null (path-list path)))
    (is (null (path-bounds path)))
    (is (null (path-current-point path)))))

(test lines-and-curves-are-kept-in-order
  "What is added comes back as a list, in the order it was added."
  (let ((path (make-path)))
    (path-move-to path 0 0)
    (path-line-to path 10 0)
    (path-curve-to path 10 5 5 10 0 10)
    (path-close path)
    (is (equal '((:move 0d0 0d0)
                 (:line 10d0 0d0)
                 (:curve 10d0 5d0 5d0 10d0 0d0 10d0)
                 (:close))
               (path-list path)))))

(test a-move-after-a-move-replaces-it
  "Two moves in a row leave the last one."
  (let ((path (make-path)))
    (path-move-to path 1 1)
    (path-move-to path 2 3)
    (path-line-to path 4 4)
    (is (equal '((:move 2d0 3d0) (:line 4d0 4d0)) (path-list path)))))

(test close-is-not-doubled
  "A close after a close adds nothing, and a path with no part open has
nothing to close."
  (let ((path (make-path)))
    (path-close path)
    (is (path-empty-p path))
    (path-move-to path 0 0)
    (path-line-to path 1 0)
    (path-close path)
    (path-close path)
    (is (= 3 (length (path-list path))))))

(test line-after-close-starts-where-the-part-began
  "A line that follows a close begins again at the start of the part."
  (let ((path (make-path)))
    (path-move-to path 5 5)
    (path-line-to path 9 5)
    (path-close path)
    (is (equal '(5d0 5d0) (multiple-value-list
                           (path-current-point path))))
    (path-line-to path 5 9)
    (is (equal '((:move 5d0 5d0) (:line 9d0 5d0) (:close)
                 (:move 5d0 5d0) (:line 5d0 9d0))
               (path-list path)))))

(test line-with-no-part-begins-one
  "A line with no current point is a move."
  (let ((path (make-path)))
    (path-line-to path 3 4)
    (is (equal '((:move 3d0 4d0)) (path-list path)))))

(test quadratic-becomes-cubic
  "A quadratic curve is kept as the cubic that is the same, whose control
points are two thirds of the way to the one of the quadratic."
  (let ((path (make-path)))
    (path-move-to path 0 0)
    (path-quad-to path 3 3 6 0)
    (destructuring-bind (move curve) (path-list path)
      (declare (ignore move))
      (is (eq :curve (first curve)))
      (loop :for e :in '(2d0 2d0 4d0 2d0 6d0 0d0)
            :for a :in (rest curve)
            :do (is (<= (abs (- e a)) 1d-12))))))

(test rectangle-is-four-lines-and-a-close
  "A rectangle is a move, three lines and a close."
  (let ((path (make-path)))
    (path-rectangle path 1 2 3 4)
    (is (equal '((:move 1d0 2d0) (:line 4d0 2d0) (:line 4d0 6d0)
                 (:line 1d0 6d0) (:close))
               (path-list path)))))

(test bounds-hold-the-control-points
  "The box has every point, the control points of the curves included."
  (let ((path (make-path)))
    (path-move-to path 0 0)
    (path-curve-to path 10 -5 -3 20 4 4)
    (is (equal '(-3d0 -5d0 10d0 20d0)
               (multiple-value-list (path-bounds path))))))

(test growing-keeps-everything
  "A path with many more parts than it starts with keeps them all."
  (let ((path (make-path)))
    (dotimes (i 500)
      (path-move-to path i i)
      (path-line-to path (1+ i) i)
      (path-curve-to path 1 2 3 4 5 6))
    (is (= 1500 (length (path-list path))))
    (is (equal '(:move 499d0 499d0) (nth 1497 (path-list path))))))

(test a-copy-does-not-follow
  "What is added to a path after it is copied is not in the copy."
  (let* ((path (make-path))
         (copy (progn (path-move-to path 0 0)
                      (path-line-to path 1 1)
                      (copy-path path))))
    (path-line-to path 2 2)
    (is (= 2 (length (path-list copy))))
    (is (= 3 (length (path-list path))))))

(test transform-takes-each-point
  "A transformed path has each point put through the matrix, and the
original is as it was."
  (let ((path (make-path)))
    (path-move-to path 1 1)
    (path-curve-to path 2 2 3 3 4 4)
    (path-close path)
    (let ((moved (transform-path path (scaling-matrix 2 3))))
      (is (equal '((:move 2d0 3d0)
                   (:curve 4d0 6d0 6d0 9d0 8d0 12d0)
                   (:close))
                 (path-list moved)))
      (is (equal '((:move 1d0 1d0)
                   (:curve 2d0 2d0 3d0 3d0 4d0 4d0)
                   (:close))
                 (path-list path))))
    (is (equal '((:move 11d0 1d0)
                 (:curve 12d0 2d0 13d0 3d0 14d0 4d0)
                 (:close))
               (path-list (transform-path path
                                          (translation-matrix 10 0)))))))

(test map-gives-every-operator
  "MAP-PATH calls the function for each operator, with zeros for the
coordinates that it has not."
  (let ((path (make-path))
        (calls '()))
    (path-move-to path 1 2)
    (path-close path)
    (map-path (lambda (op &rest coords) (push (cons op coords) calls))
              path)
    (is (equal '((:move 1d0 2d0 0d0 0d0 0d0 0d0)
                 (:close 0d0 0d0 0d0 0d0 0d0 0d0))
               (nreverse calls)))))
