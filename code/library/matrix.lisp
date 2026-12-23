(defpackage :yogi/library/matrix
  (:use :cl)
  (:export #:matrix
           #:with-matrix
           #:make-matrix
           #:identity-matrix
           #:translation-matrix
           #:scaling-matrix
           #:rotation-matrix
           #:matrix-list
           #:matrix-multiply
           #:matrix-determinant
           #:matrix-invert
           #:matrix-close-p
           #:transform-point
           #:transform-distance)
  (:documentation "Affine transforms of the plane, as PDF writes them: six
numbers A B C D E F, which take the point (x, y) to (a*x + c*y + e,
b*x + d*y + f). A matrix is a simple array of six double floats, so that
the arithmetic stays unboxed. MATRIX-MULTIPLY joins two as PDF does, the
first applied first. Nothing here needs yogi, a window or a font."))

(in-package :yogi/library/matrix)

;;; Code:

(deftype matrix ()
  "A transform of the plane: a simple array of six double floats."
  '(simple-array double-float (6)))

(defmacro with-matrix ((a b c d e f) matrix &body body)
  "Run BODY with A B C D E F standing for the six elements of MATRIX."
  (let ((m (gensym "MATRIX")))
    `(let ((,m ,matrix))
       (declare (type matrix ,m))
       (symbol-macrolet ((,a (aref ,m 0))
                         (,b (aref ,m 1))
                         (,c (aref ,m 2))
                         (,d (aref ,m 3))
                         (,e (aref ,m 4))
                         (,f (aref ,m 5)))
         ,@body))))

(defun make-matrix (&optional (a 1) (b 0) (c 0) (d 1) (e 0) (f 0))
  "Return a new matrix of the six numbers, the identity when there are
none."
  (make-array 6 :element-type 'double-float
                :initial-contents (list (float a 1d0) (float b 1d0)
                                        (float c 1d0) (float d 1d0)
                                        (float e 1d0) (float f 1d0))))

(defun identity-matrix ()
  "Return a new matrix that leaves every point where it is."
  (make-matrix))

(defun translation-matrix (dx dy)
  "Return the matrix that moves every point by DX and DY."
  (make-matrix 1 0 0 1 dx dy))

(defun scaling-matrix (sx sy)
  "Return the matrix that stretches x by SX and y by SY about the origin."
  (make-matrix sx 0 0 sy 0 0))

(defun rotation-matrix (angle)
  "Return the matrix that turns every point by ANGLE radians, from the x
axis towards the y axis, about the origin."
  (let ((cos (cos (float angle 1d0)))
        (sin (sin (float angle 1d0))))
    (make-matrix cos sin (- sin) cos 0 0)))

(defun matrix-list (matrix)
  "Return the six elements of MATRIX as a list."
  (coerce matrix 'list))

(defun matrix-multiply (first second)
  "Return the matrix that does FIRST and then SECOND, as the product of
the two in PDF is."
  (declare (type matrix first second))
  (with-matrix (a b c d e f) first
    (with-matrix (a2 b2 c2 d2 e2 f2) second
      (make-matrix (+ (* a a2) (* b c2))
                   (+ (* a b2) (* b d2))
                   (+ (* c a2) (* d c2))
                   (+ (* c b2) (* d d2))
                   (+ (* e a2) (* f c2) e2)
                   (+ (* e b2) (* f d2) f2)))))

(defun matrix-determinant (matrix)
  "Return the factor by which MATRIX scales areas; zero when it flattens
the plane."
  (declare (type matrix matrix))
  (with-matrix (a b c d e f) matrix
    (declare (ignore e f))
    (- (* a d) (* b c))))

(defun matrix-invert (matrix)
  "Return the matrix that undoes MATRIX, or NIL when there is none because
MATRIX flattens the plane."
  (declare (type matrix matrix))
  (let ((det (matrix-determinant matrix)))
    (unless (zerop det)
      (with-matrix (a b c d e f) matrix
        (make-matrix (/ d det) (/ (- b) det)
                     (/ (- c) det) (/ a det)
                     (/ (- (* c f) (* d e)) det)
                     (/ (- (* b e) (* a f)) det))))))

(defun matrix-close-p (first second &optional (epsilon 1d-9))
  "True when no element of FIRST differs from that of SECOND by more than
EPSILON."
  (declare (type matrix first second))
  (every (lambda (x y) (<= (abs (- x y)) epsilon)) first second))

(declaim (inline transform-point transform-distance))

(defun transform-point (matrix x y)
  "Return the x and y that MATRIX takes the point (X, Y) to."
  (declare (type matrix matrix) (type double-float x y))
  (with-matrix (a b c d e f) matrix
    (values (+ (* a x) (* c y) e)
            (+ (* b x) (* d y) f))))

(defun transform-distance (matrix dx dy)
  "Return the x and y that MATRIX takes the offset (DX, DY) to, which is
what it does to a point without the move."
  (declare (type matrix matrix) (type double-float dx dy))
  (with-matrix (a b c d e f) matrix
    (declare (ignore e f))
    (values (+ (* a dx) (* c dy))
            (+ (* b dx) (* d dy)))))
