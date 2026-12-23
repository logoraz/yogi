(defpackage :yogi/tests/library/raster
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/path
                #:make-path
                #:path-line-to
                #:path-move-to
                #:path-rectangle)
  (:import-from :yogi/library/canvas
                #:canvas-begin-group
                #:canvas-blend-mode
                #:canvas-clip
                #:canvas-end-group
                #:canvas-fill
                #:canvas-image
                #:canvas-restore
                #:canvas-save
                #:canvas-soft-mask
                #:canvas-stroke
                #:canvas-concat
                #:image-data
                #:image-height
                #:image-width
                #:make-color
                #:make-image
                #:make-stroke)
  (:import-from :yogi/library/matrix
                #:make-matrix)
  (:import-from :yogi/library/raster
                #:make-raster-canvas
                #:raster-canvas-image)
  (:documentation "Tests of the raster canvas: coverage, clips, blend modes,
groups, soft masks, pictures and strokes, read back at single points."))

(in-package :yogi/tests/library/raster)

(in-suite library-suite)

(defun rect (x y w h)
  "Return the path of the rectangle."
  (path-rectangle (make-path) x y w h))

(defun pixel (canvas column row)
  "Return the red, green and blue of a point of CANVAS drawn on white,
ROW counted from the top."
  (let* ((image (raster-canvas-image canvas :background '(1 1 1)))
         (i (* 4 (+ column (* row (image-width image))))))
    (list (aref (image-data image) i)
          (aref (image-data image) (+ i 1))
          (aref (image-data image) (+ i 2)))))

(defun near (expected actual &optional (tolerance 2))
  "True when every number of ACTUAL is within TOLERANCE of EXPECTED."
  (every (lambda (e a) (<= (abs (- e a)) tolerance)) expected actual))

(defparameter *red* (make-color 1 0 0))
(defparameter *blue* (make-color 0 0 1))

(test a-filled-rectangle-covers-its-points
  "Inside the rectangle is red, outside is the white of the background; the
y axis goes up, so a rectangle at the bottom is in the last rows."
  (let ((canvas (make-raster-canvas 10 10)))
    (canvas-fill canvas (rect 2 0 4 4) *red* :nonzero)
    (is (near '(255 0 0) (pixel canvas 3 8)))
    (is (near '(255 255 255) (pixel canvas 3 2)))
    (is (near '(255 255 255) (pixel canvas 8 8)))))

(test an-edge-in-the-middle-of-a-point-is-half-covered
  "A rectangle that ends halfway across a column makes it half red."
  (let ((canvas (make-raster-canvas 4 4)))
    (canvas-fill canvas (rect 0 0 1.5d0 4) *red* :nonzero)
    (is (near '(255 128 128) (pixel canvas 1 1) 4))))

(test the-even-odd-rule-leaves-a-hole
  "A square inside another is a hole by even-odd and filled by nonzero."
  (flet ((canvas-with (rule)
           (let ((canvas (make-raster-canvas 10 10))
                 (path (make-path)))
             (path-rectangle path 0 0 10 10)
             (path-rectangle path 3 3 4 4)
             (canvas-fill canvas path *red* rule)
             canvas)))
    (is (near '(255 255 255) (pixel (canvas-with :even-odd) 5 5)))
    (is (near '(255 0 0) (pixel (canvas-with :nonzero) 5 5)))))

(test a-clip-holds-the-drawing-to-the-path
  "What is filled outside the clip does not show."
  (let ((canvas (make-raster-canvas 10 10)))
    (canvas-save canvas)
    (canvas-clip canvas (rect 0 0 5 10) :nonzero)
    (canvas-fill canvas (rect 0 0 10 10) *red* :nonzero)
    (canvas-restore canvas)
    (is (near '(255 0 0) (pixel canvas 2 5)))
    (is (near '(255 255 255) (pixel canvas 8 5)))
    (canvas-fill canvas (rect 5 0 5 10) *blue* :nonzero)
    (is (near '(0 0 255) (pixel canvas 8 5)))))

(test a-translucent-fill-mixes-with-what-is-under-it
  "Half of blue over red is the middle of the two."
  (let ((canvas (make-raster-canvas 4 4)))
    (canvas-fill canvas (rect 0 0 4 4) *red* :nonzero)
    (canvas-fill canvas (rect 0 0 4 4) (make-color 0 0 1 0.5) :nonzero)
    (is (near '(128 0 128) (pixel canvas 1 1) 3))))

(test the-multiply-mode-darkens
  "Gray over gray in the multiply mode is the product."
  (let ((canvas (make-raster-canvas 4 4))
        (gray (make-color 0.5 0.5 0.5)))
    (canvas-fill canvas (rect 0 0 4 4) gray :nonzero)
    (canvas-save canvas)
    (canvas-blend-mode canvas :multiply)
    (canvas-fill canvas (rect 0 0 4 4) gray :nonzero)
    (canvas-restore canvas)
    (is (near '(64 64 64) (pixel canvas 1 1) 3))))

(test a-group-is-put-on-as-a-whole-with-its-alpha
  "Two overlapping fills in a group of alpha one half show the second one
over the first at half, and the overlap is no darker than the rest."
  (let ((canvas (make-raster-canvas 10 10)))
    (canvas-begin-group canvas 0.5)
    (canvas-fill canvas (rect 0 0 6 10) *red* :nonzero)
    (canvas-fill canvas (rect 4 0 6 10) *red* :nonzero)
    (canvas-end-group canvas)
    (is (near '(255 128 128) (pixel canvas 1 5) 3))
    (is (near '(255 128 128) (pixel canvas 5 5) 3))
    (is (near '(255 128 128) (pixel canvas 8 5) 3))))

(test a-soft-mask-shows-what-its-alpha-allows
  "A mask that is clear on the left and opaque on the right keeps the
left of a fill away."
  (let* ((canvas (make-raster-canvas 10 10))
         (mask (make-image 10 10))
         (data (image-data mask)))
    (dotimes (y 10)
      (dotimes (x 10)
        (setf (aref data (+ 3 (* 4 (+ x (* y 10))))) (if (< x 5) 0 255))))
    (canvas-save canvas)
    (canvas-soft-mask canvas mask)
    (canvas-fill canvas (rect 0 0 10 10) *red* :nonzero)
    (canvas-restore canvas)
    (is (near '(255 255 255) (pixel canvas 2 5)))
    (is (near '(255 0 0) (pixel canvas 8 5)))))

(test a-picture-fills-the-unit-square
  "A picture of two points, one red and one blue, drawn over a square of
10 by 5, is red on the left and blue on the right."
  (let ((canvas (make-raster-canvas 10 10))
        (image (make-image 2 1 (coerce '(255 0 0 255 0 0 255 255)
                                       '(simple-array (unsigned-byte 8)
                                         (*))))))
    (canvas-save canvas)
    (canvas-concat canvas (make-matrix 10 0 0 5 0 0))
    (canvas-image canvas image)
    (canvas-restore canvas)
    (is (near '(255 0 0) (pixel canvas 1 7) 12))
    (is (near '(0 0 255) (pixel canvas 8 7) 12))
    (is (near '(255 255 255) (pixel canvas 8 1)))))

(test a-stroke-is-as-wide-as-its-width
  "A line of width 4 across the middle covers four rows."
  (let ((canvas (make-raster-canvas 10 10))
        (path (make-path)))
    (path-move-to path 0 5)
    (path-line-to path 10 5)
    (canvas-stroke canvas path *red* (make-stroke :width 4))
    (is (near '(255 0 0) (pixel canvas 5 3)))
    (is (near '(255 0 0) (pixel canvas 5 6)))
    (is (near '(255 255 255) (pixel canvas 5 1)))
    (is (near '(255 255 255) (pixel canvas 5 8)))))
