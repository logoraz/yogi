(defpackage :yogi-tests/library/matrix
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi/library/matrix
                #:identity-matrix
                #:make-matrix
                #:matrix-close-p
                #:matrix-determinant
                #:matrix-invert
                #:matrix-list
                #:matrix-multiply
                #:rotation-matrix
                #:scaling-matrix
                #:transform-distance
                #:transform-point
                #:translation-matrix)
  (:documentation "Tests for YOGI/LIBRARY/MATRIX."))

(in-package :yogi-tests/library/matrix)

;;; Code:

(in-suite library-suite)

(defun moved (matrix x y)
  "Return the point that MATRIX takes (X, Y) to, as a list."
  (multiple-value-list (transform-point matrix x y)))

(defun close-list-p (expected actual)
  "True when the numbers of ACTUAL are those of EXPECTED, to a hair."
  (every (lambda (e a) (<= (abs (- e a)) 1d-9)) expected actual))

(test identity-leaves-points
  "The identity matrix takes every point to itself."
  (is (equal '(3d0 -4d0) (moved (identity-matrix) 3d0 -4d0)))
  (is (equal '(1d0 0d0 0d0 1d0 0d0 0d0)
             (matrix-list (identity-matrix)))))

(test make-matrix-takes-any-reals
  "Whole numbers and ratios become double floats."
  (is (equal '(1d0 0d0 0d0 2d0 3d0 0.5d0)
             (matrix-list (make-matrix 1 0 0 2 3 1/2)))))

(test translation-scaling-rotation
  "Each simple transform does what its name says."
  (is (equal '(13d0 -2d0) (moved (translation-matrix 10 -5) 3d0 3d0)))
  (is (equal '(6d0 12d0) (moved (scaling-matrix 2 3) 3d0 4d0)))
  (is (close-list-p '(0d0 1d0)
                    (moved (rotation-matrix (/ pi 2)) 1d0 0d0))))

(test multiply-does-the-first-first
  "The product is the first transform and then the second."
  (let ((m (matrix-multiply (translation-matrix 10 0)
                            (scaling-matrix 2 2))))
    (is (equal '(22d0 2d0) (moved m 1d0 1d0))))
  (let ((m (matrix-multiply (scaling-matrix 2 2)
                            (translation-matrix 10 0))))
    (is (equal '(12d0 2d0) (moved m 1d0 1d0)))))

(test distance-ignores-the-move
  "An offset is scaled and turned but not moved."
  (let ((m (matrix-multiply (scaling-matrix 2 3)
                            (translation-matrix 100 100))))
    (is (equal '(2d0 3d0)
               (multiple-value-list (transform-distance m 1d0 1d0))))))

(test invert-undoes
  "A matrix and its inverse make the identity, either way round."
  (let* ((m (matrix-multiply (rotation-matrix 0.7)
                             (matrix-multiply (scaling-matrix 2 -3)
                                              (translation-matrix 5 9))))
         (inverse (matrix-invert m)))
    (is (matrix-close-p (identity-matrix) (matrix-multiply m inverse)))
    (is (matrix-close-p (identity-matrix) (matrix-multiply inverse m)))))

(test flat-matrix-has-no-inverse
  "A matrix that flattens the plane has a zero determinant and no
inverse."
  (let ((flat (make-matrix 1 2 2 4 0 0)))
    (is (zerop (matrix-determinant flat)))
    (is (null (matrix-invert flat)))))

(test determinant-is-the-area-scale
  "Scaling by two and three scales areas by six, and a mirror is
negative."
  (is (= 6d0 (matrix-determinant (scaling-matrix 2 3))))
  (is (= -1d0 (matrix-determinant (scaling-matrix 1 -1)))))
