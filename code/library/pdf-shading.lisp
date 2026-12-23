(defpackage :yogi/library/pdf-shading
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets)
  (:import-from :yogi/library/matrix
                #:matrix-invert
                #:matrix-list)
  (:import-from :yogi/library/canvas
                #:image-data
                #:make-image)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:pdf-dict-p
                #:pdf-stream-dict
                #:pdf-stream-p
                #:pdf-true-p)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:import-from :yogi/library/pdf-color
                #:colorspace-rgb
                #:parse-colorspace)
  (:import-from :yogi/library/pdf-function
                #:make-pdf-function)
  (:export #:make-shading
           #:shading-p
           #:shading-background
           #:shading-average-rgb
           #:render-shading)
  (:documentation "The shadings of PDF, made into pictures. A shading is
read from its dictionary, or its stream for the meshes, and then
RENDER-SHADING gives the picture of a region of the page: for each pixel
the point is taken back into the space of the shading and the color found
there. The six kinds are done: by function, axial, radial, free form and
lattice triangle meshes, and Coons and tensor product patches, the last
two cut into small triangles. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-shading)

;;; Code:

(defstruct (shading (:constructor make-shading* ) (:copier nil))
  "A shading: its TYPE 1 to 7, the color SPACE, the FUNCTION or a list of
them, the COORDS, DOMAIN, EXTEND, MATRIX, BBOX and BACKGROUND, the color
TABLE made from the function, and for meshes the DATA bytes and the
numbers that tell how to read them."
  type space function coords domain extend matrix bbox background table
  data decode (bits-coord 8) (bits-comp 8) (bits-flag 8) (per-row 2))

(defun numbers (doc dict key)
  "Return the array KEY of DICT as a list of doubles, or NIL."
  (let ((a (ref-array doc dict key)))
    (and a (map 'list (lambda (x) (float (let ((v (resolve doc x)))
                                           (if (realp v) v 0))
                                         1d0))
                a))))

(defun make-shading (doc object resources)
  "Return the shading that OBJECT, a dictionary or stream, is, or NIL when
it cannot be read. RESOURCES is where color space names are found."
  (let* ((dict (if (pdf-stream-p object) (pdf-stream-dict object) object))
         (type (and (pdf-dict-p dict) (ref-number doc dict :|ShadingType|))))
    (when (and type (<= 1 type 7))
      (let* ((cs (ref doc dict :|ColorSpace|))
             (space (and cs (parse-colorspace doc cs resources))))
        (when space
          (let ((shading
                  (make-shading-struct
                   :type (round type) :space space
                   :function (let ((f (dict-get dict :|Function|)))
                               (and f (make-pdf-function doc f)))
                   :coords (numbers doc dict :|Coords|)
                   :domain (numbers doc dict :|Domain|)
                   :extend (let ((e (ref-array doc dict :|Extend|)))
                             (and e (= (length e) 2)
                                  (list (pdf-true-p (resolve doc (aref e 0)))
                                        (pdf-true-p
                                         (resolve doc (aref e 1))))))
                   :matrix (numbers doc dict :|Matrix|)
                   :bbox (numbers doc dict :|BBox|)
                   :background (numbers doc dict :|Background|))))
            (when (>= type 4)
              (setf (shading-data shading)
                    (and (pdf-stream-p object) (stream-data doc object))
                    (shading-decode shading) (numbers doc dict :|Decode|)
                    (shading-bits-coord shading)
                    (round (ref-number doc dict :|BitsPerCoordinate| 8))
                    (shading-bits-comp shading)
                    (round (ref-number doc dict :|BitsPerComponent| 8))
                    (shading-bits-flag shading)
                    (round (ref-number doc dict :|BitsPerFlag| 8))
                    (shading-per-row shading)
                    (round (ref-number doc dict :|VerticesPerRow| 2))))
            shading))))))

(defun make-shading-struct (&rest arguments)
  "Make a SHADING from the keyword ARGUMENTS."
  (apply #'make-shading* arguments))

(defun call-function (shading inputs)
  "Return the list of numbers that the function of SHADING gives for the
list INPUTS."
  (let ((f (shading-function shading)))
    (if f (funcall f inputs) inputs)))

(defun rgb-bytes (shading comps)
  "Return the red, green and blue of COMPS in the space of SHADING, each
0 to 255."
  (multiple-value-bind (r g b) (colorspace-rgb (shading-space shading) comps)
    (values (round (* 255 r)) (round (* 255 g)) (round (* 255 b)))))

(defun color-table (shading)
  "Return the table of 1025 colors along the domain of SHADING, as a vector
of lists of red, green and blue."
  (or (shading-table shading)
      (setf (shading-table shading)
            (let* ((domain (or (shading-domain shading) '(0d0 1d0)))
                   (t0 (first domain)) (t1 (second domain))
                   (table (make-array 1025)))
              (dotimes (i 1025 table)
                (setf (aref table i)
                      (multiple-value-list
                       (rgb-bytes shading
                                  (call-function
                                   shading
                                   (list (+ t0 (* (- t1 t0)
                                                  (/ i 1024d0)))))))))))))

(defun shading-average-rgb (shading)
  "Return the red, green and blue, 0 to 1, that stand for SHADING when only
one color can be used."
  (handler-case
      (case (shading-type shading)
        ((2 3) (let ((c (aref (color-table shading) 512)))
                 (list (/ (first c) 255d0) (/ (second c) 255d0)
                       (/ (third c) 255d0))))
        (t (list 0.5d0 0.5d0 0.5d0)))
    (error () (list 0d0 0d0 0d0))))

(defun apply-matrix (m x y)
  "Return X and Y moved by the matrix list M."
  (destructuring-bind (a b c d e f) m
    (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f))))

;;; Types 1 to 3

(defun axial-s (shading x y)
  "Return the place along the axis of the axial SHADING of the point X, Y,
as a number from 0 to 1, or NIL where nothing is painted."
  (destructuring-bind (x0 y0 x1 y1) (shading-coords shading)
    (let* ((dx (- x1 x0)) (dy (- y1 y0)) (len (+ (* dx dx) (* dy dy))))
      (if (zerop len)
          nil
          (let ((s (/ (+ (* (- x x0) dx) (* (- y y0) dy)) len))
                (extend (or (shading-extend shading) '(nil nil))))
            (cond ((< s 0) (and (first extend) 0d0))
                  ((> s 1) (and (second extend) 1d0))
                  (t s)))))))

(defun radial-s (shading x y)
  "Return the place of the radial SHADING at X, Y, 0 to 1, or NIL."
  (destructuring-bind (x0 y0 r0 x1 y1 r1) (shading-coords shading)
    (let* ((dx (- x1 x0)) (dy (- y1 y0)) (dr (- r1 r0))
           (px (- x x0)) (py (- y y0))
           (a (- (+ (* dx dx) (* dy dy)) (* dr dr)))
           (b (+ (* px dx) (* py dy) (* r0 dr)))
           (c (- (+ (* px px) (* py py)) (* r0 r0)))
           (extend (or (shading-extend shading) '(nil nil)))
           (candidates '()))
      (flet ((ok (s)
               (and (>= (+ r0 (* s dr)) 0)
                    (cond ((< s 0) (first extend))
                          ((> s 1) (second extend))
                          (t t)))))
        (if (< (abs a) 1d-12)
            (unless (zerop b) (push (/ c (* 2 b)) candidates))
            (let ((disc (- (* b b) (* a c))))
              (when (>= disc 0)
                (let ((root (sqrt disc)))
                  (push (/ (+ b root) a) candidates)
                  (push (/ (- b root) a) candidates)))))
        (let ((best nil))
          (dolist (s candidates)
            (when (and (ok s) (or (null best) (> s best))) (setf best s)))
          (and best (max 0d0 (min 1d0 best))))))))

(defun in-bbox-p (shading x y)
  "True when the point X, Y is inside the BBox of SHADING, if it has one."
  (let ((b (shading-bbox shading)))
    (or (null b)
        (destructuring-bind (x0 y0 x1 y1) b
          (and (<= (min x0 x1) x (max x0 x1))
               (<= (min y0 y1) y (max y0 y1)))))))

(defun render-pointwise (shading image inverse x0 y0 width height)
  "Fill IMAGE for the shadings of the types 1, 2 and 3."
  (let* ((data (image-data image)) (type (shading-type shading))
         (table (and (member type '(2 3)) (color-table shading)))
         (matrix (and (= type 1)
                      (matrix-invert-list (or (shading-matrix shading)
                                              '(1 0 0 1 0 0)))))
         (domain (or (shading-domain shading) '(0d0 1d0 0d0 1d0))))
    (dotimes (j height)
      (dotimes (i width)
        (multiple-value-bind (x y)
            (apply-matrix inverse (+ x0 i 0.5d0) (+ y0 (- height j) -0.5d0))
          (when (in-bbox-p shading x y)
            (let ((at (* 4 (+ i (* j width)))))
              (case type
                (1 (multiple-value-bind (u v) (apply-matrix matrix x y)
                     (when (and (<= (first domain) u (second domain))
                                (<= (third domain) v (fourth domain)))
                       (multiple-value-bind (r g b)
                           (rgb-bytes shading
                                      (call-function shading (list u v)))
                         (setf (aref data at) r (aref data (+ at 1)) g
                               (aref data (+ at 2)) b
                               (aref data (+ at 3)) 255)))))
                (t (let ((s (if (= type 2)
                                (axial-s shading x y)
                                (radial-s shading x y))))
                     (when s
                       (let ((c (aref table (round (* s 1024)))))
                         (setf (aref data at) (first c)
                               (aref data (+ at 1)) (second c)
                               (aref data (+ at 2)) (third c)
                               (aref data (+ at 3)) 255)))))))))))))

(defun matrix-invert-list (list)
  "Return the inverse of the matrix LIST of six numbers, as a list."
  (destructuring-bind (a b c d e f) list
    (let ((det (- (* a d) (* b c))))
      (if (zerop det)
          (list 1 0 0 1 0 0)
          (list (/ d det) (/ (- b) det) (/ (- c) det) (/ a det)
                (/ (- (* c f) (* d e)) det)
                (/ (- (* b e) (* a f)) det))))))

;;; Meshes

(defstruct (bits (:copier nil))
  "A reader of numbers of any width from the bytes DATA at bit POS."
  (data nil :type octets) (pos 0 :type fixnum))

(defun read-bits (r n)
  "Read an unsigned number of N bits from R, or NIL at the end."
  (let ((data (bits-data r)) (pos (bits-pos r)))
    (when (> (+ pos n) (* 8 (length data)))
      (return-from read-bits nil))
    (let ((v 0))
      (dotimes (i n)
        (let ((p (+ pos i)))
          (setf v (logior (ash v 1)
                          (logand 1 (ash (aref data (ash p -3))
                                         (- (- 7 (logand p 7)))))))))
      (setf (bits-pos r) (+ pos n))
      v)))

(defun align-bits (r)
  "Move R on to the next byte."
  (setf (bits-pos r) (* 8 (ceiling (bits-pos r) 8))))

(defun decoded (shading r bits index)
  "Read one number of BITS from R and scale it by the Decode pair INDEX."
  (let ((v (read-bits r bits)))
    (and v
         (let ((lo (nth (* 2 index) (shading-decode shading)))
               (hi (nth (1+ (* 2 index)) (shading-decode shading))))
           (+ lo (* (- hi lo) (/ v (float (1- (ash 1 bits)) 1d0))))))))

(defun mesh-color (shading r)
  "Read the color of one vertex from R: a list of components, or a list of
one number when the shading has a function. Return NIL at the end."
  (let* ((n (if (shading-function shading)
                1
                (length (list-of-comps shading))))
         (out '()))
    (dotimes (k n (nreverse out))
      (let ((v (decoded shading r (shading-bits-comp shading) (+ 2 k))))
        (unless v (return nil))
        (push v out)))))

(defun list-of-comps (shading)
  "Return a list with one item for each component of the space."
  (make-list (yogi/library/pdf-color:colorspace-count
              (shading-space shading))))

(defun vertex-rgb (shading color)
  "Return the red, green and blue, 0 to 255, of the mesh COLOR."
  (multiple-value-list
   (rgb-bytes shading (if (shading-function shading)
                          (call-function shading color)
                          color))))

(defun read-coordinate-pair (shading r)
  "Read x and y from R, and return them, or NIL."
  (let ((x (decoded shading r (shading-bits-coord shading) 0))
        (y (decoded shading r (shading-bits-coord shading) 1)))
    (and x y (cons x y))))

(defun table-color (table tt domain)
  "Return the color of the color TABLE at the parameter TT of DOMAIN."
  (let ((s (/ (- tt (first domain)) (- (second domain) (first domain)))))
    (aref table (max 0 (min 1024 (round (* s 1024)))))))

(defun draw-triangle (data width height p0 p1 p2 c0 c1 c2 shading)
  "Draw the triangle of the pixel points P0, P1, P2, conses of x and y, with
the colors C0, C1, C2 at the corners, lists of red, green and blue, or of
the one number that the function of SHADING takes, into DATA."
  (let* ((x0 (car p0)) (y0 (cdr p0)) (x1 (car p1)) (y1 (cdr p1))
         (x2 (car p2)) (y2 (cdr p2))
         (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0))))
         (use-table (shading-function shading)))
    (when (< (abs area) 1d-9) (return-from draw-triangle))
    (let ((minx (max 0 (floor (min x0 x1 x2))))
          (maxx (min (1- width) (ceiling (max x0 x1 x2))))
          (miny (max 0 (floor (min y0 y1 y2))))
          (maxy (min (1- height) (ceiling (max y0 y1 y2))))
          (table (and use-table (color-table shading)))
          (domain (or (shading-domain shading) '(0d0 1d0))))
      (loop :for py :from miny :to maxy
            :do (loop :for px :from minx :to maxx
                      :do (let* ((cx (+ px 0.5d0)) (cy (+ py 0.5d0))
                                 (w1 (/ (- (* (- cx x0) (- y2 y0))
                                           (* (- x2 x0) (- cy y0)))
                                        area))
                                 (w2 (/ (- (* (- x1 x0) (- cy y0))
                                           (* (- cx x0) (- y1 y0)))
                                        area))
                                 (w0 (- 1d0 w1 w2))
                                 (e -0.001d0))
                            (when (and (>= w0 e) (>= w1 e) (>= w2 e))
                              (let ((at (* 4 (+ px (* py width)))))
                                (if table
                                    (let* ((tt (+ (* w0 (first c0))
                                                  (* w1 (first c1))
                                                  (* w2 (first c2))))
                                           (c (table-color table tt domain)))
                                      (setf (aref data at) (first c)
                                            (aref data (+ at 1)) (second c)
                                            (aref data (+ at 2)) (third c)))
                                    (dotimes (k 3)
                                      (setf (aref data (+ at k))
                                            (max 0
                                                 (min 255
                                                      (round
                                                       (+ (* w0 (nth k c0))
                                                          (* w1 (nth k c1))
                                                          (* w2 (nth k c2)))
                                                       ))))))
                                (setf (aref data (+ at 3)) 255)))))))))

(defun mesh-triangles (shading)
  "Return the triangles of the mesh SHADING of the types 4 and 5, each a
list of three vertices, each a list of x, y and the color."
  (let* ((r (make-bits :data (or (shading-data shading)
                                 (make-array 0 :element-type
                                             '(unsigned-byte 8)))))
         (type (shading-type shading)) (triangles '()))
    (flet ((vertex (flag-p)
             (let* ((flag (and flag-p
                               (read-bits r (shading-bits-flag shading))))
                    (xy (read-coordinate-pair shading r))
                    (color (and xy (mesh-color shading r))))
               (align-bits r)
               (and xy color (list flag (car xy) (cdr xy) color)))))
      (if (= type 4)
          (let ((a nil) (b nil) (c nil))
            (loop
              (let ((v (vertex t)))
                (unless v (return))
                (let ((flag (first v)) (vx (rest v)))
                  (cond ((and a b c (= flag 1)) (setf a b b c c vx))
                        ((and a b c (= flag 2)) (setf b c c vx))
                        (t (let ((v2 (vertex t)) (v3 nil))
                             (unless v2 (return))
                             (setf v3 (vertex t))
                             (unless v3 (return))
                             (setf a vx b (rest v2) c (rest v3)))))
                  (push (list a b c) triangles)))))
          (let ((rows '()) (n (max 2 (shading-per-row shading))))
            (loop
              (let ((row (loop :for k :below n
                               :for v := (vertex nil)
                               :while v :collect (rest v))))
                (unless (= (length row) n) (return))
                (push row rows)))
            (setf rows (nreverse rows))
            (loop :for (r0 r1) :on rows
                  :while r1
                  :do (dotimes (i (1- n))
                        (push (list (nth i r0) (nth (1+ i) r0)
                                    (nth i r1)) triangles)
                        (push (list (nth (1+ i) r0) (nth (1+ i) r1)
                                    (nth i r1)) triangles))))))
    (nreverse triangles)))

;;; Patches

(defvar *coons-order*
  '((0 0) (0 1) (0 2) (0 3) (1 3) (2 3) (3 3) (3 2) (3 1) (3 0) (2 0) (1 0)
    (1 1) (1 2) (2 2) (2 1))
  "The grid place, i and j, of each control point in the order of the
stream.")

(defun patch-grid (points)
  "Return the 4 by 4 array of control points from the list POINTS of 12 or
16 conses, in the order of the stream. A patch of 12 gets its inner four
by the rule of Coons."
  (let ((g (make-array '(4 4))))
    (loop :for p :in points :for (i j) :in *coons-order*
          :do (setf (aref g i j) p))
    (when (= (length points) 12)
      (flet ((comb (&rest terms)
               ;; each term is (weight i j); the sum is divided by nine
               (let ((x 0d0) (y 0d0))
                 (dolist (term terms)
                   (destructuring-bind (w i j) term
                     (incf x (* w (car (aref g i j))))
                     (incf y (* w (cdr (aref g i j))))))
                 (cons (/ x 9) (/ y 9)))))
        (setf (aref g 1 1) (comb '(-4 0 0) '(6 0 1) '(6 1 0) '(-2 0 3)
                                 '(-2 3 0) '(3 3 1) '(3 1 3) '(-1 3 3))
              (aref g 1 2) (comb '(-4 0 3) '(6 0 2) '(6 1 3) '(-2 0 0)
                                 '(-2 3 3) '(3 3 2) '(3 1 0) '(-1 3 0))
              (aref g 2 1) (comb '(-4 3 0) '(6 3 1) '(6 2 0) '(-2 3 3)
                                 '(-2 0 0) '(3 0 1) '(3 2 3) '(-1 0 3))
              (aref g 2 2) (comb '(-4 3 3) '(6 3 2) '(6 2 3) '(-2 3 0)
                                 '(-2 0 3) '(3 0 2) '(3 2 0) '(-1 0 0)))))
    g))

(defun bernstein (u)
  "Return the four cubic Bernstein weights at U."
  (let ((v (- 1 u)))
    (list (* v v v) (* 3 u v v) (* 3 u u v) (* u u u))))

(defun surface-point (g u v)
  "Return the point of the patch grid G at U, V."
  (let ((bu (bernstein u)) (bv (bernstein v)) (x 0d0) (y 0d0))
    (dotimes (i 4)
      (dotimes (j 4)
        (let ((w (* (nth i bu) (nth j bv))))
          (incf x (* w (car (aref g i j))))
          (incf y (* w (cdr (aref g i j)))))))
    (cons x y)))

(defun mesh-patches (shading)
  "Return the patches of the mesh SHADING of the types 6 and 7: each a list
of the 4 by 4 grid and four corner colors, in the order of the stream."
  (let* ((r (make-bits :data (or (shading-data shading)
                                 (make-array 0 :element-type
                                             '(unsigned-byte 8)))))
         (count (if (= (shading-type shading) 6) 12 16))
         (patches '()) (prev-points nil) (prev-colors nil))
    (loop
      (let* ((flag (read-bits r (shading-bits-flag shading))))
        (unless flag (return))
        (let* ((flag (logand flag 3))
               (new-points (if (zerop flag) count (- count 4)))
               (points '()) (colors '()))
          (when (and (plusp flag) (null prev-points)) (return))
          (loop :repeat new-points
                :do (let ((p (read-coordinate-pair shading r)))
                      (unless p (return-from mesh-patches
                                  (nreverse patches)))
                      (push p points)))
          (setf points (nreverse points))
          (loop :repeat (if (zerop flag) 4 2)
                :do (let ((c (mesh-color shading r)))
                      (unless c (return-from mesh-patches
                                  (nreverse patches)))
                      (push c colors)))
          (setf colors (nreverse colors))
          (align-bits r)
          (when (plusp flag)
            (let ((idx (ecase flag (1 '(3 4 5 6)) (2 '(6 7 8 9))
                         (3 '(9 10 11 0))))
                  (cidx (ecase flag (1 '(1 2)) (2 '(2 3)) (3 '(3 0)))))
              (setf points (append (mapcar (lambda (i) (nth i prev-points))
                                           idx)
                                   points)
                    colors (append (mapcar (lambda (i) (nth i prev-colors))
                                           cidx)
                                   colors))))
          (setf prev-points points prev-colors colors)
          (push (list (patch-grid points) colors) patches))))
    (nreverse patches)))

(defun lerp-color (c00 c03 c33 c30 u v)
  "Return the color at U, V of a patch whose corners have the colors C00,
C03, C33 and C30, by bilinear mixing."
  (let ((w00 (* (- 1 u) (- 1 v))) (w03 (* (- 1 u) v))
        (w33 (* u v)) (w30 (* u (- 1 v))))
    (loop :for a :in c00 :for b :in c03 :for c :in c33 :for d :in c30
          :collect (+ (* w00 a) (* w03 b) (* w33 c) (* w30 d)))))

;;; Meshes into the picture

(defun render-mesh (shading image matrix x0 y0 width height)
  "Fill IMAGE with the mesh SHADING of the types 4 to 7. MATRIX takes the
space of the shading to the page."
  (let ((data (image-data image)) (m (matrix-list matrix)))
    (labels ((pixel (x y)
               (multiple-value-bind (px py) (apply-matrix m x y)
                 (cons (- px x0) (- (+ y0 height) py))))
             (color (c) (if (shading-function shading)
                            c
                            (vertex-rgb shading c))))
      (if (<= (shading-type shading) 5)
          (dolist (tri (mesh-triangles shading))
            (destructuring-bind ((x0* y0* c0) (x1 y1 c1) (x2 y2 c2)) tri
              (draw-triangle data width height (pixel x0* y0*)
                             (pixel x1 y1) (pixel x2 y2) (color c0)
                             (color c1) (color c2) shading)))
          (dolist (patch (mesh-patches shading))
            (destructuring-bind (g colors) patch
              (let* ((cs (mapcar #'color colors))
                     (n (let ((span (loop :for i :below 4
                                          :maximize
                                          (let ((p (pixel (car (aref g i 0))
                                                          (cdr (aref g i 0))))
                                                (q (pixel (car (aref g i 3))
                                                          (cdr (aref g i 3)))))
                                            (+ (abs (- (car p) (car q)))
                                               (abs (- (cdr p) (cdr q))))))))
                          (max 4 (min 40 (ceiling span 6)))))
                     (pts (make-array (list (1+ n) (1+ n))))
                     (cols (make-array (list (1+ n) (1+ n)))))
                (dotimes (a (1+ n))
                  (dotimes (b (1+ n))
                    (let* ((u (/ a (float n 1d0))) (v (/ b (float n 1d0)))
                           (p (surface-point g u v)))
                      (setf (aref pts a b) (pixel (car p) (cdr p))
                            (aref cols a b)
                            (lerp-color (first cs) (second cs) (third cs)
                                        (fourth cs) u v)))))
                (dotimes (a n)
                  (dotimes (b n)
                    (draw-triangle data width height
                                   (aref pts a b) (aref pts (1+ a) b)
                                   (aref pts a (1+ b)) (aref cols a b)
                                   (aref cols (1+ a) b) (aref cols a (1+ b))
                                   shading)
                    (draw-triangle data width height
                                   (aref pts (1+ a) b)
                                   (aref pts (1+ a) (1+ b))
                                   (aref pts a (1+ b))
                                   (aref cols (1+ a) b)
                                   (aref cols (1+ a) (1+ b))
                                   (aref cols a (1+ b)) shading))))))))))

;;; The picture

(defun render-shading (shading matrix x y width height &key (alpha 1d0)
                                                         use-background)
  "Return the picture, WIDTH by HEIGHT pixels, of SHADING over the region of
the page whose lower left is X, Y. MATRIX takes the space of the shading to
the page, in pixels. Where the shading paints nothing the picture is clear,
or has the Background of the shading if USE-BACKGROUND. ALPHA is the
opacity. Return NIL when there is nothing to draw."
  (when (and (plusp width) (plusp height) (<= (* width height) 40000000))
    (let* ((image (make-image width height))
           (data (image-data image))
           (inverse (matrix-list (matrix-invert-matrix matrix))))
      (when inverse
        (handler-case
            (if (<= (shading-type shading) 3)
                (render-pointwise shading image inverse x y width height)
                (render-mesh shading image matrix x y width height))
          (error () nil))
        (when (and use-background (shading-background shading))
          (multiple-value-bind (r g b)
              (rgb-bytes shading (shading-background shading))
            (dotimes (i (* width height))
              (when (zerop (aref data (+ 3 (* 4 i))))
                (setf (aref data (* 4 i)) r (aref data (+ 1 (* 4 i))) g
                      (aref data (+ 2 (* 4 i))) b
                      (aref data (+ 3 (* 4 i))) 255)))))
        (let ((a (round (* 255 (max 0d0 (min 1d0 alpha))))))
          (when (< a 255)
            (dotimes (i (* width height))
              (let ((old (aref data (+ 3 (* 4 i)))))
                (setf (aref data (+ 3 (* 4 i)))
                      (round (* old a) 255))))))
        image))))

(defun matrix-invert-matrix (matrix)
  "Return the inverse of MATRIX, or one that does nothing for a flat one."
  (or (matrix-invert matrix)
      (yogi/library/matrix:identity-matrix)))
