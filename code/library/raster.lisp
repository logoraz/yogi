(defpackage :yogi/library/raster
  (:use :cl)
  (:import-from :yogi/library/matrix
                #:identity-matrix
                #:make-matrix
                #:matrix-invert
                #:matrix-list
                #:matrix-multiply)
  (:import-from :yogi/library/path
                #:make-path
                #:path-bounds
                #:path-empty-p
                #:path-rectangle
                #:transform-path)
  (:import-from :yogi/library/stroker
                #:flatten-path
                #:stroke-outline)
  (:import-from :yogi/library/canvas
                #:canvas
                #:canvas-begin-group
                #:canvas-blend-mode
                #:canvas-clip
                #:canvas-concat
                #:canvas-end-group
                #:canvas-fill
                #:canvas-image
                #:canvas-restore
                #:canvas-save
                #:canvas-soft-mask
                #:canvas-stroke
                #:color-alpha
                #:color-blue
                #:color-green
                #:color-red
                #:image-data
                #:image-height
                #:image-width
                #:make-image
                #:stroke-cap
                #:stroke-dash
                #:stroke-join
                #:stroke-miter-limit
                #:stroke-phase
                #:stroke-width)
  (:export #:raster-canvas
           #:make-raster-canvas
           #:raster-canvas-width
           #:raster-canvas-height
           #:raster-canvas-image)
  (:documentation "cl-raster: a canvas that draws into memory. Paths are
filled with exact coverage across and 16 sub scanlines down, for either
fill rule, so that edges are smooth; clips are coverage masks that are
kept only for the box they cover; strokes are filled from the outlines
that the stroker makes; images are sampled smoothly, from a reduced copy
when they are drawn smaller. The blend modes, soft masks and groups of PDF
are done too, groups on layers of the size of their clip. The buffer holds
red, green and blue multiplied by alpha, and alpha, as single floats.
Nothing here needs yogi or a window."))

(in-package :yogi/library/raster)

;;; Code:

(deftype buffer () '(simple-array single-float (*)))
(deftype dvec () '(simple-array double-float (*)))

(defconstant +subsamples+ 16
  "How many scanlines are looked at for each row of pixels.")

(defstruct (clipmask (:copier nil))
  "The clip: the pixel box from X0, Y0 up to but not with X1, Y1, and DATA,
the coverage of each pixel of it, or NIL when the box is wholly inside."
  (x0 0 :type fixnum) (y0 0 :type fixnum)
  (x1 0 :type fixnum) (y1 0 :type fixnum)
  (data nil :type (or null buffer)))

(defstruct (softmask (:copier nil))
  "A soft mask: the amount at each pixel, WIDTH by HEIGHT of them."
  (width 0 :type fixnum) (height 0 :type fixnum)
  (data (make-array 0 :element-type 'single-float) :type buffer))

(defstruct (rstate (:copier copy-rstate))
  "What CANVAS-SAVE keeps: the transform, the clip, the blend mode and the
soft mask."
  (ctm (identity-matrix))
  (clip nil)
  (blend :normal)
  (mask nil))

(defstruct (layer (:copier nil))
  "Pixels of the box from X0, Y0, WIDTH by HEIGHT, and what a group has to
bring back when it ends."
  (data (make-array 0 :element-type 'single-float) :type buffer)
  (x0 0 :type fixnum) (y0 0 :type fixnum)
  (width 0 :type fixnum) (height 0 :type fixnum)
  (alpha 1f0 :type single-float)
  (outer nil))

(defclass raster-canvas (canvas)
  ((width :initarg :width :reader raster-canvas-width)
   (height :initarg :height :reader raster-canvas-height)
   (layer :accessor layer)
   (state :accessor state)
   (stack :initform '() :accessor stack)
   (groups :initform '() :accessor groups))
  (:documentation "A canvas that draws into memory, WIDTH by HEIGHT pixels.
The space that is drawn in starts as that of PDF with the y axis going up
from the bottom edge, unless the canvas was made with FLIP false, when it
is the pixels, the y axis going down."))

(defun make-raster-canvas (width height &key (flip t))
  "Return a clear canvas of WIDTH by HEIGHT pixels."
  (let ((canvas (make-instance 'raster-canvas :width width :height height)))
    (setf (layer canvas)
          (make-layer :data (make-array (* 4 width height)
                                        :element-type 'single-float
                                        :initial-element 0f0)
                      :x0 0 :y0 0 :width width :height height)
          (state canvas)
          (make-rstate
           :ctm (if flip
                    (make-matrix 1 0 0 -1 0 height)
                    (identity-matrix))
           :clip (make-clipmask :x0 0 :y0 0 :x1 width :y1 height)))
    canvas))

;;; State

(defmethod canvas-save ((canvas raster-canvas))
  "Keep the state."
  (push (copy-rstate (state canvas)) (stack canvas)))

(defmethod canvas-restore ((canvas raster-canvas))
  "Bring back the state kept."
  (unless (stack canvas) (error "Restore, with no save to bring back."))
  (setf (state canvas) (pop (stack canvas))))

(defmethod canvas-concat ((canvas raster-canvas) matrix)
  "Put MATRIX before the transform."
  (let ((s (state canvas)))
    (setf (rstate-ctm s) (matrix-multiply matrix (rstate-ctm s)))))

(defmethod canvas-blend-mode ((canvas raster-canvas) mode)
  "Set the blend mode."
  (setf (rstate-blend (state canvas)) mode))

(defmethod canvas-soft-mask ((canvas raster-canvas) mask)
  "Set the soft mask from the alpha of the picture MASK, or take it away."
  (setf (rstate-mask (state canvas))
        (and mask
             (let* ((w (image-width mask)) (h (image-height mask))
                    (src (image-data mask))
                    (data (make-array (* w h) :element-type 'single-float)))
               (dotimes (i (* w h))
                 (setf (aref data i) (/ (aref src (+ 3 (* 4 i))) 255f0)))
               (make-softmask :width w :height h :data data)))))

;;; Coverage

(defun device-path (canvas path)
  "Return PATH taken to the pixels by the transform of CANVAS."
  (transform-path path (rstate-ctm (state canvas))))

(defun rasterize (path rule bx0 by0 bx1 by1 function)
  "Find the coverage of PATH, which is in pixels, within the box from BX0,
BY0 up to BX1, BY1, and call FUNCTION for each row that has some, with the
row, the vector of coverage, indexed from BX0, and the first and last index
that may be other than zero."
  (declare (type fixnum bx0 by0 bx1 by1) (type function function))
  (let* ((parts (flatten-path path 0.1d0))
         (count (loop :for (points nil) :in parts :sum (length points))))
    (when (or (zerop count) (<= bx1 bx0) (<= by1 by0)) (return-from rasterize))
    (let ((ex0 (make-array count :element-type 'double-float))
          (ey0 (make-array count :element-type 'double-float))
          (ey1 (make-array count :element-type 'double-float))
          (eslope (make-array count :element-type 'double-float))
          (edir (make-array count :element-type 'fixnum))
          (n 0) (ymin most-positive-double-float)
          (ymax most-negative-double-float))
      (declare (type fixnum n) (type dvec ex0 ey0 ey1 eslope)
               (type double-float ymin ymax))
      (dolist (part parts)
        (let* ((points (first part))
               (ring (append points (list (first points)))))
          (loop :for (a b) :on ring :while b
                :do (let ((xa (car a)) (ya (cdr a))
                          (xb (car b)) (yb (cdr b)))
                      (declare (type double-float xa ya xb yb))
                      (unless (= ya yb)
                        (let ((dir 1))
                          (when (> ya yb)
                            (rotatef xa xb) (rotatef ya yb) (setf dir -1))
                          (setf (aref ex0 n) xa (aref ey0 n) ya
                                (aref ey1 n) yb
                                (aref eslope n) (/ (- xb xa) (- yb ya))
                                (aref edir n) dir)
                          (setf ymin (min ymin ya) ymax (max ymax yb))
                          (incf n)))))))
      (when (zerop n) (return-from rasterize))
      (let* ((order (let ((v (make-array n)))
                      (dotimes (i n) (setf (aref v i) i))
                      (sort v #'< :key (lambda (i) (aref ey0 i)))))
             (width (- bx1 bx0))
             (cov (make-array (+ width 2) :element-type 'single-float
                                          :initial-element 0f0))
             (delta (make-array (+ width 2) :element-type 'single-float
                                            :initial-element 0f0))
             (row (make-array (+ width 2) :element-type 'single-float
                                          :initial-element 0f0))
             (active (make-array n :element-type 'fixnum))
             (nactive 0) (next 0)
             (tmin most-positive-fixnum) (tmax -1)
             (cx (make-array n :element-type 'double-float))
             (cd (make-array n :element-type 'fixnum))
             (weight (/ 1f0 +subsamples+))
             (y0 (max by0 (floor ymin)))
             (y1 (min by1 (1+ (ceiling ymax)))))
        (declare (type fixnum nactive next width y0 y1 tmin tmax)
                 (type buffer cov delta row) (type dvec cx)
                 (type (simple-array fixnum (*)) active cd)
                 (type single-float weight))
        (flet ((add-span (xa xb)
                 (declare (type double-float xa xb))
                 (let ((xa (max xa (float bx0 1d0)))
                       (xb (min xb (float bx1 1d0))))
                   (when (> xb xa)
                     (let* ((xa (- xa bx0)) (xb (- xb bx0))
                            (ia (floor xa)) (ib (floor xb)))
                       (declare (type fixnum ia ib))
                       (setf tmin (min tmin ia)
                             tmax (max tmax (min width (ceiling xb))))
                       (if (= ia ib)
                           (incf (aref cov ia)
                                 (* weight (float (- xb xa) 1f0)))
                           (progn
                             (incf (aref cov ia)
                                   (* weight (float (- (1+ ia) xa) 1f0)))
                             (incf (aref cov ib)
                                   (* weight (float (- xb ib) 1f0)))
                             (incf (aref delta (1+ ia)) weight)
                             (decf (aref delta ib) weight))))))))
          (loop :for y :of-type fixnum :from y0 :below y1
                :do (let ((top (float y 1d0)))
                      (setf tmin most-positive-fixnum tmax -1)
                      ;; Edges that begin before the end of this row.
                      (loop :while (and (< next n)
                                        (< (aref ey0 (aref order next))
                                           (+ top 1d0)))
                            :do (setf (aref active nactive) (aref order next))
                                (incf nactive) (incf next))
                      ;; Drop edges that ended.
                      (let ((j 0))
                        (declare (type fixnum j))
                        (dotimes (i nactive)
                          (let ((e (aref active i)))
                            (when (> (aref ey1 e) top)
                              (setf (aref active j) e) (incf j))))
                        (setf nactive j))
                      (when (plusp nactive)
                        (dotimes (s +subsamples+)
                          (let ((sy (+ top (/ (+ s 0.5d0) +subsamples+)))
                                (m 0))
                            (declare (type fixnum m) (type double-float sy))
                            (dotimes (i nactive)
                              (let ((e (aref active i)))
                                (when (and (<= (aref ey0 e) sy)
                                           (< sy (aref ey1 e)))
                                  (let ((x (+ (aref ex0 e)
                                              (* (- sy (aref ey0 e))
                                                 (aref eslope e))))
                                        (d (aref edir e))
                                        (k m))
                                    (declare (type fixnum k d)
                                             (type double-float x))
                                    (loop :while (and (> k 0)
                                                      (> (aref cx (1- k)) x))
                                          :do (setf (aref cx k)
                                                    (aref cx (1- k))
                                                    (aref cd k)
                                                    (aref cd (1- k)))
                                              (decf k))
                                    (setf (aref cx k) x (aref cd k) d)
                                    (incf m)))))
                            (let ((wind 0) (start 0d0))
                              (declare (type fixnum wind)
                                       (type double-float start))
                              (dotimes (i m)
                                (let* ((before (if (eq rule :even-odd)
                                                   (oddp wind)
                                                   (/= wind 0)))
                                       (after-wind (+ wind (aref cd i)))
                                       (after (if (eq rule :even-odd)
                                                  (oddp after-wind)
                                                  (/= after-wind 0))))
                                  (setf wind after-wind)
                                  (cond ((and (not before) after)
                                         (setf start (aref cx i)))
                                        ((and before (not after))
                                         (add-span start (aref cx i)))))))))
                        (when (>= tmax tmin)
                          (let ((r 0f0))
                            (declare (type single-float r))
                            (loop :for i :of-type fixnum :from tmin :to tmax
                                  :do (incf r (aref delta i))
                                      (setf (aref row i)
                                            (min 1f0 (max 0f0
                                                          (+ (aref cov i)
                                                             r))))))
                          (funcall function y row tmin (min tmax (1- width)))
                          (fill cov 0f0 :start tmin :end (min (+ tmax 2)
                                                              (+ width 2)))
                          (fill delta 0f0 :start tmin
                                          :end (min (+ tmax 2) (+ width 2)))
                          (fill row 0f0 :start tmin
                                        :end (min (+ tmax 2)
                                                  (+ width 2))))))))))))

;;; Blending

(declaim (inline lum))
(defun lum (r g b)
  "Return the luminosity of the color R, G, B."
  (declare (type single-float r g b))
  (+ (* 0.3f0 r) (* 0.59f0 g) (* 0.11f0 b)))

(defun clip-color (r g b)
  "Return R, G and B moved into the range of 0 to 1 without changing their
luminosity."
  (declare (type single-float r g b))
  (let* ((l (lum r g b)) (n (min r g b)) (x (max r g b)))
    (when (< n 0f0)
      (let ((k (/ l (- l n))))
        (setf r (+ l (* (- r l) k)) g (+ l (* (- g l) k))
              b (+ l (* (- b l) k)))))
    (when (> x 1f0)
      (let ((k (/ (- 1f0 l) (- x l))))
        (setf r (+ l (* (- r l) k)) g (+ l (* (- g l) k))
              b (+ l (* (- b l) k)))))
    (values r g b)))

(defun set-lum (r g b l)
  "Return R, G and B moved to the luminosity L."
  (declare (type single-float r g b l))
  (let ((d (- l (lum r g b))))
    (clip-color (+ r d) (+ g d) (+ b d))))

(defun sat (r g b)
  "Return the saturation of the color R, G, B."
  (declare (type single-float r g b))
  (- (max r g b) (min r g b)))

(defun set-sat (r g b s)
  "Return R, G and B scaled to the saturation S."
  (declare (type single-float r g b s))
  (let* ((mx (max r g b)) (mn (min r g b)) (range (- mx mn)))
    (if (<= range 0f0)
        (values 0f0 0f0 0f0)
        (flet ((f (c) (/ (* (- c mn) s) range)))
          (values (f r) (f g) (f b))))))

(defun separable (mode cb cs)
  "Return the blend of the backdrop channel CB and the source channel CS by
the separable MODE."
  (declare (type single-float cb cs))
  (flet ((hard-light (cb cs)
           (declare (type single-float cb cs))
           (if (<= cs 0.5f0)
               (* cb (* 2 cs))
               (let ((s (- (* 2 cs) 1f0)))
                 (- (+ cb s) (* cb s))))))
    (ecase mode
      (:multiply (* cb cs))
      (:screen (- (+ cb cs) (* cb cs)))
      (:overlay (hard-light cs cb))
      (:darken (min cb cs))
      (:lighten (max cb cs))
      (:color-dodge (cond ((<= cb 0f0) 0f0)
                          ((>= cs 1f0) 1f0)
                          (t (min 1f0 (/ cb (- 1f0 cs))))))
      (:color-burn (cond ((>= cb 1f0) 1f0)
                         ((<= cs 0f0) 0f0)
                         (t (- 1f0 (min 1f0 (/ (- 1f0 cb) cs))))))
      (:hard-light (hard-light cb cs))
      (:soft-light
       (if (<= cs 0.5f0)
           (- cb (* (- 1f0 (* 2 cs)) cb (- 1f0 cb)))
           (let ((d (if (<= cb 0.25f0)
                        (* (+ (* (- (* 16 cb) 12) cb) 4) cb)
                        (sqrt cb))))
             (+ cb (* (- (* 2 cs) 1f0) (- d cb))))))
      (:difference (abs (- cb cs)))
      (:exclusion (- (+ cb cs) (* 2 cb cs))))))

(defun blend-color (mode br bg bb sr sg sb)
  "Return the blend of the backdrop color BR, BG, BB and the source color
SR, SG, SB by MODE."
  (declare (type single-float br bg bb sr sg sb))
  (case mode
    (:hue (multiple-value-bind (r g b) (set-sat sr sg sb (sat br bg bb))
            (set-lum r g b (lum br bg bb))))
    (:saturation (multiple-value-bind (r g b) (set-sat br bg bb
                                                       (sat sr sg sb))
                   (set-lum r g b (lum br bg bb))))
    (:color (set-lum sr sg sb (lum br bg bb)))
    (:luminosity (set-lum br bg bb (lum sr sg sb)))
    (t (values (separable mode br sr) (separable mode bg sg)
               (separable mode bb sb)))))

(declaim (inline put-pixel))
(defun put-pixel (data i mode sr sg sb sa)
  "Put the source color SR, SG, SB, not multiplied by SA, with the opacity
SA, on the pixel that starts at index I of DATA, by MODE."
  (declare (type buffer data) (type fixnum i) (type single-float sr sg sb sa)
           (optimize speed (safety 0)))
  (when (> sa 0f0)
    (if (eq mode :normal)
        (let ((k (- 1f0 sa)))
          (setf (aref data i) (+ (* sr sa) (* (aref data i) k))
                (aref data (+ i 1)) (+ (* sg sa) (* (aref data (+ i 1)) k))
                (aref data (+ i 2)) (+ (* sb sa) (* (aref data (+ i 2)) k))
                (aref data (+ i 3)) (+ sa (* (aref data (+ i 3)) k))))
        (let* ((ab (aref data (+ i 3)))
               (pr (aref data i)) (pg (aref data (+ i 1)))
               (pb (aref data (+ i 2))))
          (declare (type single-float ab pr pg pb))
          (multiple-value-bind (br bg bb)
              (if (> ab 0f0)
                  (values (/ pr ab) (/ pg ab) (/ pb ab))
                  (values 0f0 0f0 0f0))
            (multiple-value-bind (xr xg xb)
                (blend-color mode br bg bb sr sg sb)
              (declare (type single-float xr xg xb))
              (let ((k1 (- 1f0 sa)) (k2 (- 1f0 ab)) (k3 (* sa ab)))
                (setf (aref data i)
                      (+ (* k1 pr) (* k2 sa sr) (* k3 xr))
                      (aref data (+ i 1))
                      (+ (* k1 pg) (* k2 sa sg) (* k3 xg))
                      (aref data (+ i 2))
                      (+ (* k1 pb) (* k2 sa sb) (* k3 xb))
                      (aref data (+ i 3))
                      (+ sa (* ab k1))))))))))

(declaim (inline pixel-factor))
(defun pixel-factor (clip mask x y)
  "Return how much of the pixel X, Y the CLIP and MASK let through."
  (declare (type fixnum x y) (optimize speed (safety 0)))
  (let ((f 1f0))
    (declare (type single-float f))
    (when clip
      (let ((data (clipmask-data clip)))
        (when data
          (setf f (aref data (+ (* (- y (clipmask-y0 clip))
                                   (- (clipmask-x1 clip) (clipmask-x0 clip)))
                                (- x (clipmask-x0 clip))))))))
    (when mask
      (setf f (if (and (< -1 x (softmask-width mask))
                       (< -1 y (softmask-height mask)))
                  (* f (aref (softmask-data mask)
                             (+ x (* y (softmask-width mask)))))
                  0f0)))
    f))

(defun layer-index (layer x y)
  "Return the index of the pixel X, Y in the data of LAYER."
  (declare (type fixnum x y) (optimize speed (safety 0)))
  (* 4 (+ (- x (layer-x0 layer))
          (* (- y (layer-y0 layer)) (layer-width layer)))))

;;; Filling

(defun fill-device-path (canvas path rule color)
  "Fill PATH, which is in pixels, with the color COLOR as the state of
CANVAS says."
  (let* ((s (state canvas)) (clip (rstate-clip s))
         (mask (rstate-mask s)) (mode (rstate-blend s))
         (layer (layer canvas)) (data (layer-data layer))
         (sr (color-red color)) (sg (color-green color))
         (sb (color-blue color)) (ca (color-alpha color)))
    (declare (type buffer data) (type single-float sr sg sb ca))
    (when (and clip (not (path-empty-p path)))
      (let ((bx0 (clipmask-x0 clip)) (bx1 (clipmask-x1 clip)))
        (declare (type fixnum bx0 bx1))
        (rasterize path rule bx0 (clipmask-y0 clip) bx1 (clipmask-y1 clip)
                   (lambda (y row tmin tmax)
                     (declare (type fixnum y tmin tmax) (type buffer row)
                              (optimize speed (safety 0)))
                     (loop :for tt :of-type fixnum :from tmin :to tmax
                           :do (let ((c (aref row tt)))
                                 (when (> c 0f0)
                                   (let* ((x (+ bx0 tt))
                                          (f (* c ca
                                                (pixel-factor clip mask
                                                              x y))))
                                     (put-pixel data
                                                (layer-index layer x y)
                                                mode sr sg sb f)))))))))))

(defmethod canvas-fill ((canvas raster-canvas) path color rule)
  "Fill PATH with COLOR."
  (fill-device-path canvas (device-path canvas path) rule color))

(defun scale-of (matrix)
  "Return the factor by which MATRIX changes lengths, on average."
  (let ((m (matrix-list matrix)))
    (sqrt (abs (- (* (first m) (fourth m)) (* (second m) (third m)))))))

(defmethod canvas-stroke ((canvas raster-canvas) path color stroke)
  "Fill the outline of the stroke of PATH."
  (let* ((ctm (rstate-ctm (state canvas)))
         (scale (max (scale-of ctm) 1d-9))
         (width (stroke-width stroke))
         (outline (stroke-outline
                   path
                   :width (if (zerop width) (/ 1d0 scale) width)
                   :cap (stroke-cap stroke) :join (stroke-join stroke)
                   :miter-limit (stroke-miter-limit stroke)
                   :dash (stroke-dash stroke) :phase (stroke-phase stroke)
                   :tolerance (/ 0.1d0 scale))))
    (fill-device-path canvas (transform-path outline ctm) :nonzero color)))

;;; Clipping

(defun integral-rectangle (path)
  "Return x0, y0, x1, y1 when PATH, in pixels, is one rectangle with its
sides along the axes, at whole pixels, or NIL."
  (let ((parts (flatten-path path 0.1d0)))
    (when (= 1 (length parts))
      (let ((points (first (first parts))))
        (when (and (= 4 (length points))
                   (let ((a (first points)) (b (second points))
                         (c (third points)) (d (fourth points)))
                     (or (and (= (car a) (car b)) (= (cdr b) (cdr c))
                              (= (car c) (car d)) (= (cdr d) (cdr a)))
                         (and (= (cdr a) (cdr b)) (= (car b) (car c))
                              (= (cdr c) (cdr d)) (= (car d) (car a)))))
                   (every (lambda (p) (and (< (abs (- (car p) (round (car p))))
                                              1d-3)
                                           (< (abs (- (cdr p) (round (cdr p))))
                                              1d-3)))
                          points))
          (let ((xs (mapcar #'car points)) (ys (mapcar #'cdr points)))
            (values (round (reduce #'min xs)) (round (reduce #'min ys))
                    (round (reduce #'max xs)) (round (reduce #'max ys)))))))))

(defmethod canvas-clip ((canvas raster-canvas) path rule)
  "Hold the drawing to the inside of PATH as well."
  (let* ((s (state canvas)) (old (rstate-clip s))
         (dp (device-path canvas path)))
    (when old
      (let ((box (multiple-value-list (path-bounds dp))))
        (if (null (first box))
            (setf (rstate-clip s)
                  (make-clipmask :x0 0 :y0 0 :x1 0 :y1 0))
            (multiple-value-bind (rx0 ry0 rx1 ry1) (integral-rectangle dp)
              (let* ((nb box)
                     (x0 (max (clipmask-x0 old) (floor (first-of nb))))
                     (y0 (max (clipmask-y0 old) (floor (second-of nb))))
                     (x1 (min (clipmask-x1 old) (ceiling (third-of nb))))
                     (y1 (min (clipmask-y1 old) (ceiling (fourth-of nb)))))
                (cond
                  ((or (>= x0 x1) (>= y0 y1))
                   (setf (rstate-clip s)
                         (make-clipmask :x0 0 :y0 0 :x1 0 :y1 0)))
                  ((and rx0 (null (clipmask-data old)))
                   (setf (rstate-clip s)
                         (make-clipmask :x0 (max x0 rx0) :y0 (max y0 ry0)
                                        :x1 (min x1 rx1) :y1 (min y1 ry1))))
                  (t
                   (let* ((w (- x1 x0)) (h (- y1 y0))
                          (data (make-array (* w h)
                                            :element-type 'single-float
                                            :initial-element 0f0)))
                     (rasterize dp rule x0 y0 x1 y1
                                (lambda (y row tmin tmax)
                                  (declare (type fixnum y tmin tmax)
                                           (type buffer row))
                                  (loop :for tt :from tmin :to tmax
                                        :do (setf (aref data
                                                        (+ tt (* (- y y0) w)))
                                                  (let ((c (aref row tt))
                                                        (f (pixel-factor
                                                            old nil (+ x0 tt)
                                                            y)))
                                                    (* c f))))))
                     (setf (rstate-clip s)
                           (make-clipmask :x0 x0 :y0 y0 :x1 x1 :y1 y1
                                          :data data))))))))))))

(defun first-of (box) "Return the first of BOX." (nth 0 box))
(defun second-of (box) "Return the second of BOX." (nth 1 box))
(defun third-of (box) "Return the third of BOX." (nth 2 box))
(defun fourth-of (box) "Return the fourth of BOX." (nth 3 box))

;;; Images

(defun reduced-texture (image fx fy)
  "Return the bytes of IMAGE made FX times smaller across and FY down by
taking the mean of each block, and its width and height."
  (declare (type fixnum fx fy))
  (let* ((w (image-width image)) (h (image-height image))
         (src (image-data image)))
    (declare (type fixnum w h) (type (simple-array (unsigned-byte 8) (*)) src))
    (if (and (= fx 1) (= fy 1))
        (values src w h)
        (let* ((tw (ceiling w fx)) (th (ceiling h fy))
               (out (make-array (* 4 tw th) :element-type '(unsigned-byte 8))))
          (declare (type fixnum tw th))
          (dotimes (ty th)
            (dotimes (tx tw)
              (let ((r 0f0) (g 0f0) (b 0f0) (a 0f0) (n 0))
                (declare (type single-float r g b a) (type fixnum n))
                (loop :for y :of-type fixnum :from (* ty fy)
                        :below (min h (* (1+ ty) fy))
                      :do (loop :for x :of-type fixnum :from (* tx fx)
                                  :below (min w (* (1+ tx) fx))
                                :do (let* ((i (* 4 (+ x (* y w))))
                                           (pa (float (aref src (+ i 3)) 1f0)))
                                      (incf r (* pa (aref src i)))
                                      (incf g (* pa (aref src (+ i 1))))
                                      (incf b (* pa (aref src (+ i 2))))
                                      (incf a pa) (incf n))))
                (let ((o (* 4 (+ tx (* ty tw)))))
                  (if (> a 0f0)
                      (setf (aref out o) (round (/ r a))
                            (aref out (+ o 1)) (round (/ g a))
                            (aref out (+ o 2)) (round (/ b a))
                            (aref out (+ o 3)) (round (/ a n)))
                      (setf (aref out o) 0 (aref out (+ o 1)) 0
                            (aref out (+ o 2)) 0 (aref out (+ o 3)) 0))))))
          (values out tw th)))))

(declaim (inline texel))
(defun texel (data w x y)
  "Return the premultiplied red, green, blue and alpha, 0 to 255 as floats,
of the texel X, Y of the picture DATA that is W wide."
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum w x y) (optimize speed (safety 0)))
  (let* ((i (* 4 (+ x (* y w)))) (a (float (aref data (+ i 3)) 1f0)))
    (values (* a (aref data i)) (* a (aref data (+ i 1)))
            (* a (aref data (+ i 2))) a)))

(defun sample (data w h u v)
  "Return the color and alpha, from 0 to 1 and not multiplied, of the
picture DATA, W by H, at U, V of the unit square, smoothly."
  (declare (type (simple-array (unsigned-byte 8) (*)) data) (type fixnum w h)
           (type double-float u v) (optimize speed (safety 0)))
  (let* ((tx (- (* (max 0d0 (min 1d0 u)) w) 0.5d0))
         (ty (- (* (- 1d0 (max 0d0 (min 1d0 v))) h) 0.5d0))
         (x0 (floor tx)) (y0 (floor ty))
         (fx (float (- tx x0) 1f0)) (fy (float (- ty y0) 1f0))
         (xa (max 0 (min (1- w) x0))) (xb (max 0 (min (1- w) (1+ x0))))
         (ya (max 0 (min (1- h) y0))) (yb (max 0 (min (1- h) (1+ y0))))
         (r 0f0) (g 0f0) (b 0f0) (a 0f0))
    (declare (type fixnum x0 y0 xa xb ya yb) (type single-float fx fy r g b a))
    (flet ((add (x y wt)
             (declare (type fixnum x y) (type single-float wt))
             (multiple-value-bind (pr pg pb pa) (texel data w x y)
               (incf r (* wt pr)) (incf g (* wt pg)) (incf b (* wt pb))
               (incf a (* wt pa)))))
      (add xa ya (* (- 1f0 fx) (- 1f0 fy)))
      (add xb ya (* fx (- 1f0 fy)))
      (add xa yb (* (- 1f0 fx) fy))
      (add xb yb (* fx fy)))
    (if (> a 0f0)
        (values (/ r a 255f0) (/ g a 255f0) (/ b a 255f0) (/ a 255f0))
        (values 0f0 0f0 0f0 0f0))))

(defmethod canvas-image ((canvas raster-canvas) image)
  "Draw IMAGE in the unit square."
  (let* ((s (state canvas)) (ctm (rstate-ctm s)) (clip (rstate-clip s))
         (inverse (matrix-invert ctm)))
    (when (and clip inverse (plusp (image-width image))
               (plusp (image-height image)))
      (let* ((m (matrix-list ctm))
             (dx (sqrt (+ (expt (first m) 2) (expt (second m) 2))))
             (dy (sqrt (+ (expt (third m) 2) (expt (fourth m) 2))))
             (fx (max 1 (floor (image-width image) (max dx 1d-6))))
             (fy (max 1 (floor (image-height image) (max dy 1d-6))))
             (unit (let ((p (make-path))) (path-rectangle p 0 0 1 1) p))
             (inv (matrix-list inverse))
             (mask (rstate-mask s)) (mode (rstate-blend s))
             (layer (layer canvas)) (out (layer-data layer))
             (bx0 (clipmask-x0 clip)))
        (multiple-value-bind (data w h) (reduced-texture image fx fy)
          (declare (type fixnum w h bx0) (type buffer out))
          (destructuring-bind (ia ib ic id ie ig) inv
            (declare (type double-float ia ib ic id ie ig))
            (rasterize
             (transform-path unit ctm) :nonzero bx0 (clipmask-y0 clip)
             (clipmask-x1 clip) (clipmask-y1 clip)
             (lambda (y row tmin tmax)
               (declare (type fixnum y tmin tmax) (type buffer row))
               (loop :for tt :of-type fixnum :from tmin :to tmax
                     :do (let ((c (aref row tt)))
                           (when (> c 0f0)
                             (let* ((x (+ bx0 tt))
                                    (px (+ x 0.5d0)) (py (+ y 0.5d0))
                                    (u (+ (* ia px) (* ic py) ie))
                                    (v (+ (* ib px) (* id py) ig))
                                    (f (pixel-factor clip mask x y)))
                               (declare (type fixnum x)
                                        (type double-float px py u v))
                               (multiple-value-bind (r g b a)
                                   (sample data w h u v)
                                 (put-pixel out (layer-index layer x y) mode
                                            r g b
                                            (* a c f)))))))))))))))

;;; Groups

(defmethod canvas-begin-group ((canvas raster-canvas) alpha)
  "Start a layer the size of the clip."
  (let* ((s (state canvas)) (clip (rstate-clip s))
         (x0 (clipmask-x0 clip)) (y0 (clipmask-y0 clip))
         (w (max 0 (- (clipmask-x1 clip) x0)))
         (h (max 0 (- (clipmask-y1 clip) y0)))
         (new (make-layer :data (make-array (* 4 w h)
                                            :element-type 'single-float
                                            :initial-element 0f0)
                          :x0 x0 :y0 y0 :width w :height h
                          :alpha (float alpha 1f0)
                          :outer (list (layer canvas) s (stack canvas)))))
    (push new (groups canvas))
    (setf (layer canvas) new
          (state canvas) (make-rstate
                          :ctm (rstate-ctm s)
                          :clip (make-clipmask :x0 x0 :y0 y0
                                               :x1 (clipmask-x1 clip)
                                               :y1 (clipmask-y1 clip)))
          (stack canvas) '())))

(defmethod canvas-end-group ((canvas raster-canvas))
  "Put the layer on what is under it."
  (when (groups canvas)
    (let* ((group (pop (groups canvas)))
           (parent (first (layer-outer group)))
           (outer-state (second (layer-outer group)))
           (clip (rstate-clip outer-state))
           (mask (rstate-mask outer-state))
           (mode (rstate-blend outer-state))
           (alpha (layer-alpha group))
           (src (layer-data group)) (dst (layer-data parent)))
      (declare (type buffer src dst) (type single-float alpha))
      (setf (layer canvas) parent
            (state canvas) outer-state
            (stack canvas) (third (layer-outer group)))
      (when clip
        (loop :for y :of-type fixnum :from (clipmask-y0 clip)
                :below (clipmask-y1 clip)
              :do (loop :for x :of-type fixnum :from (clipmask-x0 clip)
                          :below (clipmask-x1 clip)
                        :do (let* ((i (layer-index group x y))
                                   (a (aref src (+ i 3))))
                              (when (> a 0f0)
                                (put-pixel
                                 dst (layer-index parent x y) mode
                                 (/ (aref src i) a) (/ (aref src (+ i 1)) a)
                                 (/ (aref src (+ i 2)) a)
                                 (* a alpha
                                    (pixel-factor clip mask x y)))))))))))

;;; Result

(defun raster-canvas-image (canvas &key (background nil))
  "Return the picture that CANVAS has drawn, as an image. With BACKGROUND,
a list of red, green and blue from 0 to 1, it is drawn on that color and so
is whole; without it the alpha is what was drawn."
  (let* ((w (raster-canvas-width canvas)) (h (raster-canvas-height canvas))
         (data (layer-data (let ((l (layer canvas)))
                             (loop :while (groups canvas)
                                   :do (canvas-end-group canvas))
                             (setf l (layer canvas))
                             l)))
         (image (make-image w h)) (out (image-data image)))
    (declare (type buffer data) (type fixnum w h))
    (dotimes (p (* w h))
      (let* ((i (* 4 p)) (a (aref data (+ i 3))))
        (if background
            (let ((k (- 1f0 a)))
              (dotimes (c 3)
                (setf (aref out (+ i c))
                      (round (* 255 (max 0f0 (min 1f0
                                                  (+ (aref data (+ i c))
                                                     (* k (float
                                                           (nth c background)
                                                           1f0)))))))))
              (setf (aref out (+ i 3)) 255))
            (progn
              (when (> a 0f0)
                (dotimes (c 3)
                  (setf (aref out (+ i c))
                        (round (* 255 (max 0f0 (min 1f0 (/ (aref data
                                                                  (+ i c))
                                                           a))))))))
              (setf (aref out (+ i 3)) (round (* 255 (min 1f0 a))))))))
    image))
