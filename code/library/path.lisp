(defpackage :yogi/library/path
  (:use :cl)
  (:import-from :yogi/library/matrix
                #:matrix
                #:transform-point)
  (:export #:path
           #:make-path
           #:copy-path
           #:path-p
           #:path-empty-p
           #:path-current-point
           #:path-move-to
           #:path-line-to
           #:path-curve-to
           #:path-quad-to
           #:path-close
           #:path-rectangle
           #:map-path
           #:path-list
           #:path-bounds
           #:transform-path)
  (:documentation "Outlines: a path is the shapes that are drawn, built of
straight lines and cubic curves, with MOVE-TO starting each part and CLOSE
ending it. The operators and the coordinates are kept in two typed arrays
that grow as they are needed, so that a glyph or a page of them costs no
more than the numbers in it. A path is kept tidy as it is built: a move that
follows a move replaces it, a close is not doubled, and a line or curve that
follows a close starts again from where the part began, so that whatever
reads the path never has to ask. Nothing here needs yogi or a window."))

(in-package :yogi/library/path)

;;; Code:

(defconstant +move+ 0
  "The code of an operator that starts a part, with two coordinates.")

(defconstant +line+ 1
  "The code of an operator that draws a line, with two coordinates.")

(defconstant +curve+ 2
  "The code of an operator that draws a cubic curve, with six coordinates.")

(defconstant +close+ 3
  "The code of an operator that ends a part, with no coordinates.")

(defstruct (path (:constructor make-path ()) (:copier nil))
  "A path: OPS, the codes of its operators, COORDS, their coordinates, the
COUNTs of those that are in use, and the current point and the point where
the part began."
  (ops (make-array 16 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  (op-count 0 :type fixnum)
  (coords (make-array 32 :element-type 'double-float)
   :type (simple-array double-float (*)))
  (coord-count 0 :type fixnum)
  (current-x 0d0 :type double-float)
  (current-y 0d0 :type double-float)
  (start-x 0d0 :type double-float)
  (start-y 0d0 :type double-float)
  (current-p nil))

(defun push-op (path op)
  "Add the operator code OP to the end of PATH."
  (declare (type path path) (type (unsigned-byte 8) op))
  (let ((ops (path-ops path))
        (n (path-op-count path)))
    (when (= n (length ops))
      (let ((bigger (make-array (* 2 n) :element-type '(unsigned-byte 8))))
        (replace bigger ops)
        (setf (path-ops path) bigger
              ops bigger)))
    (setf (aref ops n) op
          (path-op-count path) (1+ n))))

(defun push-coords (path x y)
  "Add the coordinates X and Y to the end of PATH."
  (declare (type path path) (type double-float x y))
  (let ((coords (path-coords path))
        (n (path-coord-count path)))
    (when (> (+ n 2) (length coords))
      (let ((bigger (make-array (* 2 (length coords))
                                :element-type 'double-float)))
        (replace bigger coords)
        (setf (path-coords path) bigger
              coords bigger)))
    (setf (aref coords n) x
          (aref coords (1+ n)) y
          (path-coord-count path) (+ n 2))))

(defun last-op (path)
  "Return the code of the last operator of PATH, or NIL when it has none."
  (declare (type path path))
  (let ((n (path-op-count path)))
    (and (plusp n) (aref (path-ops path) (1- n)))))

(defun path-empty-p (path)
  "True when nothing has been added to PATH."
  (zerop (path-op-count path)))

(defun path-current-point (path)
  "Return the x and y where the next line of PATH starts, or NIL when it
has no part begun."
  (when (path-current-p path)
    (values (path-current-x path) (path-current-y path))))

(defun path-move-to (path x y)
  "Begin a new part of PATH at X and Y, and return PATH. A move that
follows a move takes its place."
  (declare (type path path))
  (let ((x (float x 1d0))
        (y (float y 1d0)))
    (if (eql (last-op path) +move+)
        (let ((n (path-coord-count path)))
          (setf (aref (path-coords path) (- n 2)) x
                (aref (path-coords path) (- n 1)) y))
        (progn (push-op path +move+)
               (push-coords path x y)))
    (setf (path-current-x path) x
          (path-current-y path) y
          (path-start-x path) x
          (path-start-y path) y
          (path-current-p path) t)
    path))

(defun reopen (path)
  "Make PATH ready for a line or a curve: where it has no part begun, say
so, and after a close begin again where the part began. Return true when
PATH has a current point to go on from."
  (declare (type path path))
  (cond ((not (path-current-p path)) nil)
        (t (when (eql (last-op path) +close+)
             (path-move-to path (path-start-x path) (path-start-y path)))
           t)))

(defun path-line-to (path x y)
  "Draw a straight line in PATH from the current point to X and Y, and
return PATH. With no part begun, it begins one at X and Y."
  (declare (type path path))
  (if (not (reopen path))
      (path-move-to path x y)
      (let ((x (float x 1d0))
            (y (float y 1d0)))
        (push-op path +line+)
        (push-coords path x y)
        (setf (path-current-x path) x
              (path-current-y path) y)
        path)))

(defun path-curve-to (path x1 y1 x2 y2 x y)
  "Draw a cubic curve in PATH from the current point to X and Y, bent
towards the control points X1 Y1 and X2 Y2, and return PATH. With no part
begun, it begins one at X1 and Y1."
  (declare (type path path))
  (unless (reopen path)
    (path-move-to path x1 y1))
  (let ((x1 (float x1 1d0)) (y1 (float y1 1d0))
        (x2 (float x2 1d0)) (y2 (float y2 1d0))
        (x (float x 1d0)) (y (float y 1d0)))
    (push-op path +curve+)
    (push-coords path x1 y1)
    (push-coords path x2 y2)
    (push-coords path x y)
    (setf (path-current-x path) x
          (path-current-y path) y)
    path))

(defun path-quad-to (path x1 y1 x y)
  "Draw a quadratic curve in PATH from the current point to X and Y, bent
towards the control point X1 Y1, as the outlines of TrueType have them, and
return PATH. It is kept as the cubic curve that is the same."
  (declare (type path path))
  (unless (reopen path)
    (path-move-to path x1 y1))
  (let* ((x0 (path-current-x path))
         (y0 (path-current-y path))
         (x1 (float x1 1d0)) (y1 (float y1 1d0))
         (x (float x 1d0)) (y (float y 1d0))
         (k (/ 2d0 3d0)))
    (path-curve-to path
                   (+ x0 (* k (- x1 x0))) (+ y0 (* k (- y1 y0)))
                   (+ x (* k (- x1 x))) (+ y (* k (- y1 y)))
                   x y)))

(defun path-close (path)
  "End the part of PATH that is begun with a line back to where it began,
and return PATH. Nothing is added when no part is open."
  (declare (type path path))
  (when (and (path-current-p path)
             (not (eql (last-op path) +close+)))
    (push-op path +close+)
    (setf (path-current-x path) (path-start-x path)
          (path-current-y path) (path-start-y path)))
  path)

(defun path-rectangle (path x y width height)
  "Add to PATH the closed rectangle whose corner is X and Y and that
reaches WIDTH across and HEIGHT up, and return PATH."
  (path-move-to path x y)
  (path-line-to path (+ x width) y)
  (path-line-to path (+ x width) (+ y height))
  (path-line-to path x (+ y height))
  (path-close path))

(defun map-path (function path)
  "Call FUNCTION for each operator of PATH, in order, with the operator,
which is :MOVE, :LINE, :CURVE or :CLOSE, and then six double floats, X1 Y1
X2 Y2 X3 Y3. A move and a line have their point in the first two and a
curve has its control points in the first four and its end in the last two;
the others are zero."
  (declare (type function function) (type path path))
  (let ((ops (path-ops path))
        (coords (path-coords path))
        (at 0))
    (declare (type fixnum at))
    (dotimes (i (path-op-count path))
      (ecase (aref ops i)
        (#.+move+
         (funcall function :move (aref coords at) (aref coords (+ at 1))
                  0d0 0d0 0d0 0d0)
         (incf at 2))
        (#.+line+
         (funcall function :line (aref coords at) (aref coords (+ at 1))
                  0d0 0d0 0d0 0d0)
         (incf at 2))
        (#.+curve+
         (funcall function :curve
                  (aref coords at) (aref coords (+ at 1))
                  (aref coords (+ at 2)) (aref coords (+ at 3))
                  (aref coords (+ at 4)) (aref coords (+ at 5)))
         (incf at 6))
        (#.+close+
         (funcall function :close 0d0 0d0 0d0 0d0 0d0 0d0))))
    nil))

(defun path-list (path)
  "Return PATH as a list with an item for each operator: (:MOVE X Y),
(:LINE X Y), (:CURVE X1 Y1 X2 Y2 X Y) or (:CLOSE)."
  (let ((items '()))
    (map-path (lambda (op x1 y1 x2 y2 x3 y3)
                (push (ecase op
                        ((:move :line) (list op x1 y1))
                        (:curve (list op x1 y1 x2 y2 x3 y3))
                        (:close (list op)))
                      items))
              path)
    (nreverse items)))

(defun copy-path (path)
  "Return a path that is as PATH is, and that does not change when PATH
does."
  (declare (type path path))
  (let ((copy (copy-structure path)))
    (setf (path-ops copy) (copy-seq (path-ops path))
          (path-coords copy) (copy-seq (path-coords path)))
    copy))

(defun path-bounds (path)
  "Return the least x, the least y, the greatest x and the greatest y of
the points of PATH, the control points of its curves among them, so that
the curves lie within the box. Return NIL when PATH has no point."
  (declare (type path path))
  (let ((coords (path-coords path))
        (n (path-coord-count path)))
    (when (plusp n)
      (let ((x0 (aref coords 0)) (y0 (aref coords 1))
            (x1 (aref coords 0)) (y1 (aref coords 1)))
        (declare (type double-float x0 y0 x1 y1))
        (loop :for i :from 2 :below n :by 2
              :for x :of-type double-float = (aref coords i)
              :for y :of-type double-float = (aref coords (1+ i))
              :do (setf x0 (min x0 x) x1 (max x1 x)
                        y0 (min y0 y) y1 (max y1 y)))
        (values x0 y0 x1 y1)))))

(defun transform-path (path matrix)
  "Return a new path that is PATH with each point taken through MATRIX."
  (declare (type path path) (type matrix matrix))
  (let ((result (make-path)))
    (flet ((point (x y)
             (transform-point matrix x y)))
      (map-path (lambda (op x1 y1 x2 y2 x3 y3)
                  (ecase op
                    (:move (multiple-value-call #'path-move-to
                             result (point x1 y1)))
                    (:line (multiple-value-call #'path-line-to
                             result (point x1 y1)))
                    (:curve (multiple-value-bind (a b) (point x1 y1)
                              (multiple-value-bind (c d) (point x2 y2)
                                (multiple-value-bind (e f) (point x3 y3)
                                  (path-curve-to result a b c d e f)))))
                    (:close (path-close result))))
                path))
    result))
