(defpackage :yogi/library/pdf-content
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets
                #:octets)
  (:import-from :yogi/library/matrix
                #:identity-matrix
                #:make-matrix
                #:matrix-invert
                #:matrix-list
                #:matrix-multiply
                #:translation-matrix)
  (:import-from :yogi/library/path
                #:make-path
                #:path-close
                #:path-curve-to
                #:path-current-point
                #:map-path
                #:path-bounds
                #:transform-path
                #:path-empty-p
                #:path-line-to
                #:path-move-to
                #:path-rectangle)
  (:import-from :yogi/library/canvas
                #:canvas-clip
                #:canvas-concat
                #:canvas-fill
                #:canvas-image
                #:canvas-restore
                #:canvas-save
                #:canvas-stroke
                #:canvas-begin-group
                #:canvas-blend-mode
                #:canvas-end-group
                #:canvas-soft-mask
                #:image-data
                #:make-image
                #:make-color
                #:make-stroke
                #:stroke-cap
                #:stroke-dash
                #:stroke-join
                #:stroke-miter-limit
                #:stroke-phase
                #:stroke-width)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:make-lexer
                #:make-pdf-dict
                #:make-pdf-stream
                #:lexer-pos
                #:lexer-data
                #:lexer-end
                #:parse-object
                #:pdf-dict-p
                #:pdf-eof
                #:pdf-eof-p
                #:pdf-false-p
                #:pdf-operator-p
                #:pdf-stream-dict
                #:pdf-stream-p
                #:pdf-string-p
                #:pdf-true-p
                #:read-keyword-at
                #:skip-white
                #:white-p
                #:dict-set)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:import-from :yogi/library/pdf-page
                #:page-content
                #:page-crop-box
                #:page-resources
                #:page-rotate
                #:page-size
                #:pdf-page-document)
  (:import-from :yogi/library/pdf-color
                #:colorspace-base
                #:colorspace-count
                #:colorspace-initial
                #:colorspace-kind
                #:colorspace-rgb
                #:device-cmyk
                #:device-gray
                #:device-rgb
                #:parse-colorspace)
  (:import-from :yogi/library/pdf-image
                #:decode-image)
  (:import-from :yogi/library/pdf-function
                #:call-pdf-function
                #:make-pdf-function)
  (:import-from :yogi/library/raster
                #:make-raster-canvas
                #:raster-canvas-image)
  (:import-from :yogi/library/stroker
                #:stroke-outline)
  (:import-from :yogi/library/pdf-shading
                #:make-shading
                #:render-shading
                #:shading-average-rgb)
  (:import-from :yogi/library/pdf-font
                #:font-char-proc
                #:font-char-resources
                #:font-codes
                #:font-box
                #:font-outline
                #:font-unicode
                #:font-vertical-metrics
                #:font-width
                #:load-pdf-font
                #:pdf-font-kind
                #:pdf-font-matrix
                #:pdf-font-vertical-p)
  (:export #:render-page
           #:*text-sink*
           #:run-content
           #:page-matrix
           #:interpreter
           #:interpreter-document
           #:interpreter-canvas
           #:interpreter-resources
           #:interpreter-state
           #:interpreter-text-matrix
           #:interpreter-line-matrix
           #:set-text-matrix
           #:gstate
           #:gstate-font
           #:gstate-font-size
           #:gstate-char-space
           #:gstate-word-space
           #:gstate-hscale
           #:gstate-rise
           #:gstate-render-mode
           #:gstate-fill-rgb
           #:gstate-stroke-rgb
           #:gstate-fill-alpha
           #:gstate-stroke-alpha
           #:gstate-ctm
           #:gstate-line-width)
  (:documentation "The content of a page, run: the operators of a content
stream read, one after the other, and done through a canvas. The state of
the graphics, the colors, the line, the clip and the text, is kept here;
the canvas is told only what to fill, to stroke, to clip and to draw as a
picture, with its transform changed by CANVAS-CONCAT as the stream says.

Forms are run inside the page, and images and inline images are read and
drawn. Text is drawn glyph by glyph through the fonts of PDF-FONT, as
outlines that are filled or stroked as the render mode says; Type 3 glyphs
are run as content. Shadings are drawn as pictures of the region they cover,
and patterns, the tiling ones by running their cell for each tile and the
shading ones as such a picture inside the clip of the path; a stroke
painted with a pattern is filled with it as a fill is. Text takes the clip
modes of the render mode, and vertical writing, and a font of a predefined
CMap. The blend modes, the soft masks and the transparency groups are told
to the canvas, by CANVAS-BLEND-MODE, CANVAS-SOFT-MASK, CANVAS-BEGIN-GROUP
and CANVAS-END-GROUP, which a backend that has no method for does not
draw. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-content)

;;; Code:

(defvar *text-sink* nil
  "A function or NIL. When it is a function the page is run to find its
text and nothing is drawn: images, shadings and soft masks are skipped, and
each glyph is told to it as (TEXT MATRIX X0 Y0 X1 Y1): its characters, the
matrix that takes the glyph box, from X0, Y0 to X1, Y1 in em, to the space of
the canvas.")

(defvar *max-form-depth* 12
  "How many forms may be inside one another.")

(defstruct (gstate (:copier copy-gstate))
  "What the graphics state holds: the matrix CTM, the colors, the line, the
alphas and the text parameters."
  (ctm (identity-matrix))
  (fill-space nil) (fill-components '(0d0)) (fill-rgb '(0d0 0d0 0d0))
  (stroke-space nil) (stroke-components '(0d0)) (stroke-rgb '(0d0 0d0 0d0))
  (line-width 1d0) (cap :butt) (join :miter) (miter-limit 10d0)
  (dash '()) (phase 0d0)
  (fill-alpha 1d0) (stroke-alpha 1d0)
  (fill-pattern nil) (stroke-pattern nil)
  (blend :normal) (smask nil)
  (font nil) (font-size 0d0) (char-space 0d0) (word-space 0d0)
  (hscale 1d0) (leading 0d0) (rise 0d0) (render-mode 0))

(defstruct (interpreter (:conc-name interpreter-) (:copier nil))
  "A run of content: the DOCUMENT, the CANVAS, the RESOURCES now in force,
the graphics STATE and the STACK of those that were kept, the PATH that is
built and the CLIP that is to be made of it, the text matrices, and what
was read of images and fonts."
  document canvas resources
  (state (make-gstate))
  (stack '())
  (path (make-path))
  (clip nil)
  (text-matrix (identity-matrix))
  (line-matrix (identity-matrix))
  (depth 0 :type fixnum)
  (base-ctm (identity-matrix))
  (shown-width 0d0) (shown-height 0d0)
  (uncolored nil)
  (text-clip '())
  (masks (make-hash-table :test 'equalp))
  (shadings (make-hash-table :test 'eq))
  (fonts (make-hash-table :test 'eq))
  (images (make-hash-table :test 'equal)))

(defun d (x)
  "Return the number X as a double, or 0d0 when it is not a number."
  (if (realp x) (float x 1d0) 0d0))

(defun matrix-from (list)
  "Return the matrix that the six numbers of LIST say."
  (apply #'make-matrix (mapcar #'d list)))

(defun page-matrix (page &optional (scale 1))
  "Return the matrix that takes the space of PAGE to the space of the page
as it is shown: its origin the bottom left of the crop box after the page is
turned, and SCALE times the size. The y axis still goes up."
  (destructuring-bind (x0 y0 x1 y1) (page-crop-box page)
    (let* ((w (- x1 x0)) (h (- y1 y0))
           (move (translation-matrix (- x0) (- y0)))
           (turn (ecase (page-rotate page)
                   (0 (identity-matrix))
                   (90 (make-matrix 0 -1 1 0 0 w))
                   (180 (make-matrix -1 0 0 -1 w h))
                   (270 (make-matrix 0 1 -1 0 h 0)))))
      (matrix-multiply (matrix-multiply move turn)
                       (make-matrix scale 0 0 scale 0 0)))))

;;; Colors and painting

(defun set-fill-components (interp space components)
  "Make SPACE and COMPONENTS the fill color of INTERP."
  (let ((state (interpreter-state interp)))
    (when (interpreter-uncolored interp) (return-from set-fill-components))
    (setf (gstate-fill-pattern state) nil)
    (setf (gstate-fill-space state) space
          (gstate-fill-components state) components
          (gstate-fill-rgb state)
          (if (eq (colorspace-kind space) :pattern)
              '(0d0 0d0 0d0)
              (multiple-value-list (colorspace-rgb space components))))))

(defun set-stroke-components (interp space components)
  "Make SPACE and COMPONENTS the stroke color of INTERP."
  (let ((state (interpreter-state interp)))
    (when (interpreter-uncolored interp) (return-from set-stroke-components))
    (setf (gstate-stroke-pattern state) nil)
    (setf (gstate-stroke-space state) space
          (gstate-stroke-components state) components
          (gstate-stroke-rgb state)
          (if (eq (colorspace-kind space) :pattern)
              '(0d0 0d0 0d0)
              (multiple-value-list (colorspace-rgb space components))))))

(defun fill-color (interp)
  "Return the canvas color that INTERP fills with."
  (let ((state (interpreter-state interp)))
    (destructuring-bind (r g b) (gstate-fill-rgb state)
      (make-color r g b (gstate-fill-alpha state)))))

(defun stroke-color (interp)
  "Return the canvas color that INTERP strokes with."
  (let ((state (interpreter-state interp)))
    (destructuring-bind (r g b) (gstate-stroke-rgb state)
      (make-color r g b (gstate-stroke-alpha state)))))

(defun current-stroke (interp)
  "Return the stroke of the line that INTERP draws now."
  (let ((state (interpreter-state interp)))
    (make-stroke :width (gstate-line-width state)
                 :cap (gstate-cap state)
                 :join (gstate-join state)
                 :miter-limit (gstate-miter-limit state)
                 :dash (gstate-dash state)
                 :phase (gstate-phase state))))

(defun end-path (interp)
  "Finish a path: make the clip that W asked for, and start a new path."
  (let ((rule (interpreter-clip interp)))
    (when (and rule (not (path-empty-p (interpreter-path interp))))
      (canvas-clip (interpreter-canvas interp) (interpreter-path interp)
                   rule))
    (setf (interpreter-clip interp) nil
          (interpreter-path interp) (make-path))))

(defun paint-path (interp &key fill stroke close)
  "Paint the path of INTERP: FILL is NIL, :NONZERO or :EVEN-ODD, STROKE says
to stroke, and CLOSE closes it first. Then end the path."
  (let ((path (interpreter-path interp)))
    (when close (path-close path))
    (unless (path-empty-p path)
      (when fill
        (fill-path interp path fill (gstate-ctm (interpreter-state interp))))
      (when stroke
        (stroke-path interp path (current-stroke interp)
                     (gstate-ctm (interpreter-state interp)))))
    (end-path interp)))

;;; Patterns and shadings

(defun apply-list (m x y)
  "Return X and Y moved by the matrix list M."
  (destructuring-bind (a b c d e f) m
    (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f))))

(defun region-of (path ctm &optional inverse)
  "Return the box that the points of PATH, taken through the matrix CTM and
then, when INVERSE is given, through that, make: min x, min y, max x,
max y; or NIL when the path has no points."
  (multiple-value-bind (x0 y0 x1 y1) (path-bounds path)
    (when x0
      (let ((m (matrix-list ctm)) (xs '()) (ys '()))
        (dolist (corner (list (cons x0 y0) (cons x1 y0) (cons x1 y1)
                              (cons x0 y1)))
          (multiple-value-bind (x y) (apply-list m (car corner) (cdr corner))
            (when inverse
              (multiple-value-setq (x y)
                (apply-list (matrix-list inverse) x y)))
            (push x xs) (push y ys)))
        (list (reduce #'min xs) (reduce #'min ys)
              (reduce #'max xs) (reduce #'max ys))))))

(defun draw-bitmap (interp image x y ctm)
  "Draw IMAGE with its lower left corner at X, Y in the space of the page as
shown, from a canvas whose transform is CTM."
  (let ((canvas (interpreter-canvas interp)) (inverse (matrix-invert ctm)))
    (when (and image inverse)
      (canvas-save canvas)
      (canvas-concat canvas inverse)
      (canvas-concat canvas (make-matrix (yogi/library/canvas:image-width
                                          image)
                                         0 0
                                         (yogi/library/canvas:image-height
                                          image)
                                         x y))
      (canvas-image canvas image)
      (canvas-restore canvas))))

(defun shading-for (interp object)
  "Return the shading that OBJECT is, read once."
  (multiple-value-bind (shading found)
      (gethash object (interpreter-shadings interp))
    (if found
        shading
        (setf (gethash object (interpreter-shadings interp))
              (make-shading (interpreter-document interp) object
                            (interpreter-resources interp))))))

(defun paint-shading (interp shading matrix box ctm
                      &key background
                        (alpha (gstate-fill-alpha
                                (interpreter-state interp))))
  "Draw SHADING, whose space MATRIX takes to the page as shown, over BOX,
min x, min y, max x, max y in that space, from a canvas with transform
CTM."
  (when (and shading box (not *text-sink*))
    (let* ((x0 (max 0 (floor (first box))))
           (y0 (max 0 (floor (second box))))
           (x1 (min (ceiling (interpreter-shown-width interp))
                    (ceiling (third box))))
           (y1 (min (ceiling (interpreter-shown-height interp))
                    (ceiling (fourth box))))
           (image (and (< x0 x1) (< y0 y1)
                       (render-shading
                        shading matrix x0 y0 (- x1 x0) (- y1 y0)
                        :alpha alpha :use-background background))))
      (when image (draw-bitmap interp image x0 y0 ctm)))))

(defun pattern-dict (interp object)
  "Return the dictionary of the pattern OBJECT, a dictionary or stream."
  (declare (ignore interp))
  (if (pdf-stream-p object) (pdf-stream-dict object) object))

(defun pattern-matrix (interp object)
  "Return the matrix that takes the space of the pattern OBJECT to the page
as shown."
  (let* ((doc (interpreter-document interp))
         (m (ref-array doc (pattern-dict interp object) :|Matrix|)))
    (matrix-multiply (if (and m (= (length m) 6))
                         (matrix-from (coerce m 'list))
                         (identity-matrix))
                     (interpreter-base-ctm interp))))

(defun flat-color-of-pattern (interp object components space)
  "Return the red, green and blue that stand for the pattern OBJECT where
only one color can be used."
  (let* ((doc (interpreter-document interp))
         (dict (pattern-dict interp object)))
    (cond
      ((eql (ref-number doc dict :|PatternType|) 2)
       (let ((shading (let ((s (ref doc dict :|Shading|)))
                        (and s (shading-for interp s)))))
         (if shading (shading-average-rgb shading) '(0d0 0d0 0d0))))
      ((and (colorspace-base space) components)
       (multiple-value-list (colorspace-rgb (colorspace-base space)
                                            components)))
      (t '(0d0 0d0 0d0)))))

(defun set-pattern (interp operands stroke space numbers)
  "Do SCN or scn for the pattern color space SPACE: the last of the OPERANDS
is the name of the pattern and NUMBERS the components of an uncolored one."
  (let ((name (car (last operands))))
    (when (keywordp name)
      (let ((object (resource interp :|Pattern| name))
            (state (interpreter-state interp)))
        (when object
          (let ((flat (flat-color-of-pattern interp object numbers space))
                (pattern (list object numbers)))
            (if stroke
                (setf (gstate-stroke-pattern state) pattern
                      (gstate-stroke-space state) space
                      (gstate-stroke-rgb state) flat)
                (setf (gstate-fill-pattern state) pattern
                      (gstate-fill-space state) space
                      (gstate-fill-rgb state) flat))))))))

(defun pattern-fill (interp path rule ctm pattern alpha)
  "Fill PATH, in the space of the canvas with transform CTM, with the
PATTERN, by RULE, with the opacity ALPHA."
  (let ((canvas (interpreter-canvas interp)))
    (canvas-save canvas)
    (unwind-protect
         (progn
           (canvas-clip canvas path rule)
           (paint-pattern interp pattern path ctm alpha))
      (canvas-restore canvas))))

(defun fill-path (interp path rule ctm)
  "Fill PATH with the fill color of INTERP, a pattern or a plain color. CTM
is the transform of the canvas now, which the path is in."
  (let* ((state (interpreter-state interp))
         (pattern (gstate-fill-pattern state)))
    (if (and pattern (not (path-empty-p path)))
        (pattern-fill interp path rule ctm pattern
                      (gstate-fill-alpha state))
        (canvas-fill (interpreter-canvas interp) path (fill-color interp)
                     rule))))

(defun stroke-path (interp path stroke ctm)
  "Stroke PATH with the line STROKE, in the color of INTERP: a plain color
by the canvas, and a pattern by filling the outline of the stroke. CTM is
the transform of the canvas now, which the path is in."
  (let* ((state (interpreter-state interp))
         (pattern (gstate-stroke-pattern state)))
    (if (and pattern (not (path-empty-p path)))
        (let* ((m (matrix-list ctm))
               (scale (sqrt (abs (- (* (first m) (fourth m))
                                    (* (second m) (third m))))))
               (outline (stroke-outline
                         path :width (stroke-width stroke)
                              :cap (stroke-cap stroke)
                              :join (stroke-join stroke)
                              :miter-limit (stroke-miter-limit stroke)
                              :dash (stroke-dash stroke)
                              :phase (stroke-phase stroke)
                              :tolerance (/ 0.1d0 (max scale 1d-6)))))
          (pattern-fill interp outline :nonzero ctm pattern
                        (gstate-stroke-alpha state)))
        (canvas-stroke (interpreter-canvas interp) path
                       (stroke-color interp) stroke))))

(defun paint-pattern (interp pattern path ctm alpha)
  "Paint PATTERN, a list of its object and the components, over the region
of PATH, which the canvas has as its clip."
  (let* ((doc (interpreter-document interp))
         (object (first pattern))
         (dict (pattern-dict interp object))
         (type (ref-number doc dict :|PatternType|))
         (base (pattern-matrix interp object))
         (box (region-of path ctm)))
    (case (and type (round type))
      (2 (let ((shading (let ((s (ref doc dict :|Shading|)))
                          (and s (shading-for interp s)))))
           (paint-shading interp shading base box ctm :background t
                            :alpha alpha)))
      (1 (when (pdf-stream-p object)
           (paint-tiling interp object dict base box ctm
                         (second pattern)))))))

(defvar *max-tiles* 4000
  "The most tiles of a pattern that are drawn for one fill.")

(defun paint-tiling (interp object dict base box ctm components)
  "Draw the tiling pattern OBJECT, whose space BASE takes to the page as
shown, once for each tile that meets BOX. COMPONENTS are the color of an
uncolored one."
  (let* ((doc (interpreter-document interp))
         (canvas (interpreter-canvas interp))
         (bbox (let ((b (ref-array doc dict :|BBox|)))
                 (and b (= (length b) 4) (map 'list #'d b))))
         (xs (let ((v (d (ref-number doc dict :|XStep| 0))))
               (if (zerop v) (and bbox (- (third bbox) (first bbox))) v)))
         (ys (let ((v (d (ref-number doc dict :|YStep| 0))))
               (if (zerop v) (and bbox (- (fourth bbox) (second bbox))) v)))
         (inverse (matrix-invert base))
         (cell (and bbox inverse xs ys (plusp (abs xs)) (plusp (abs ys))
                    (region-of-box box inverse)))
         (resources (let ((r (ref doc dict :|Resources|)))
                      (if (pdf-dict-p r) r (interpreter-resources interp))))
         (uncolored (eql (round (ref-number doc dict :|PaintType| 1)) 2))
         (bytes (and cell (ignore-errors (stream-data doc object)))))
    (when (and bytes (< (interpreter-depth interp) *max-form-depth*))
      (let* ((xs (abs xs)) (ys (abs ys))
             (i0 (floor (- (first cell) (third bbox)) xs))
             (i1 (ceiling (- (third cell) (first bbox)) xs))
             (j0 (floor (- (second cell) (fourth bbox)) ys))
             (j1 (ceiling (- (fourth cell) (second bbox)) ys))
             (count 0))
        (when (> (* (- i1 i0) (- j1 j0)) 1000000) (return-from paint-tiling))
        (loop :for j :from j0 :to j1
              :do (loop :for i :from i0 :to i1
                        :do (when (>= (incf count) *max-tiles*)
                              (return-from paint-tiling))
                            (let ((tile (matrix-multiply
                                         (translation-matrix (* i xs)
                                                             (* j ys))
                                         base)))
                              (canvas-save canvas)
                              (unwind-protect
                                   (progn
                                     (canvas-concat canvas
                                                    (matrix-invert ctm))
                                     (canvas-concat canvas tile)
                                     (let ((box-path (make-path)))
                                       (path-rectangle
                                        box-path (first bbox) (second bbox)
                                        (- (third bbox) (first bbox))
                                        (- (fourth bbox) (second bbox)))
                                       (canvas-clip canvas box-path
                                                    :nonzero))
                                     (run-cell interp bytes resources tile
                                               (and uncolored components)
                                               (colorspace-of-pattern
                                                interp)))
                                (canvas-restore canvas)))))))))

(defun colorspace-of-pattern (interp)
  "Return the space the pattern color of INTERP is based on, or NIL."
  (let ((space (gstate-fill-space (interpreter-state interp))))
    (and space (colorspace-base space))))

(defun region-of-box (box inverse)
  "Return the box that BOX, min x, min y, max x, max y, makes through the
matrix INVERSE."
  (let ((m (matrix-list inverse)) (xs '()) (ys '()))
    (destructuring-bind (x0 y0 x1 y1) box
      (dolist (corner (list (cons x0 y0) (cons x1 y0) (cons x1 y1)
                            (cons x0 y1)))
        (multiple-value-bind (x y) (apply-list m (car corner) (cdr corner))
          (push x xs) (push y ys))))
    (list (reduce #'min xs) (reduce #'min ys)
          (reduce #'max xs) (reduce #'max ys))))

(defun run-cell (interp bytes resources tile components space)
  "Run the BYTES of the cell of a tiling pattern with the transform TILE.
COMPONENTS, in SPACE, is the color of an uncolored cell."
  (let ((saved-state (interpreter-state interp))
        (saved-stack (interpreter-stack interp))
        (saved-path (interpreter-path interp))
        (saved-clip (interpreter-clip interp))
        (saved-resources (interpreter-resources interp))
        (saved-base (interpreter-base-ctm interp))
        (saved-uncolored (interpreter-uncolored interp))
        (saved-text (interpreter-text-matrix interp))
        (saved-line (interpreter-line-matrix interp)))
    (unwind-protect
         (progn
           (setf (interpreter-state interp) (make-gstate :ctm tile)
                 (interpreter-stack interp) '()
                 (interpreter-path interp) (make-path)
                 (interpreter-clip interp) nil
                 (interpreter-resources interp) resources
                 (interpreter-base-ctm interp) tile
                 (interpreter-uncolored interp) nil)
           (let ((initial (device-gray)))
             (set-fill-components interp initial '(0d0))
             (set-stroke-components interp initial '(0d0)))
           (when (and components space)
             (set-fill-components interp space components)
             (set-stroke-components interp space components))
           (setf (interpreter-uncolored interp) (and components space t))
           (incf (interpreter-depth interp))
           (run-content interp bytes)
           (loop :while (interpreter-stack interp) :do (pop-state interp)))
      (decf (interpreter-depth interp))
      (setf (interpreter-state interp) saved-state
            (interpreter-stack interp) saved-stack
            (interpreter-path interp) saved-path
            (interpreter-clip interp) saved-clip
            (interpreter-resources interp) saved-resources
            (interpreter-base-ctm interp) saved-base
            (interpreter-uncolored interp) saved-uncolored
            (interpreter-text-matrix interp) saved-text
            (interpreter-line-matrix interp) saved-line))))

;;; Operators

(defvar *operators* (make-hash-table :test 'eq)
  "The functions that do the operators, by the symbol of each.")

(defmacro defop (name (interp args) &body body)
  "Define the operator called NAME, a string, as BODY, with INTERP the
interpreter and ARGS the list of the operands that were before it."
  `(setf (gethash (intern ,name :yogi/library/pdf-operators) *operators*)
         (lambda (,interp ,args)
           (declare (ignorable ,interp ,args))
           ,@body)))

(defun nums (args n)
  "Return the last N of ARGS as doubles, or NIL when there are fewer."
  (and (>= (length args) n)
       (mapcar #'d (last args n))))

(defun push-state (interp)
  "Keep the graphics state of INTERP, and that of its canvas."
  (push (copy-gstate (interpreter-state interp)) (interpreter-stack interp))
  (canvas-save (interpreter-canvas interp)))

(defun pop-state (interp)
  "Bring back the graphics state that was kept last, if there is one."
  (when (interpreter-stack interp)
    (setf (interpreter-state interp) (pop (interpreter-stack interp)))
    (canvas-restore (interpreter-canvas interp))))

(defop "q" (i a) (push-state i))
(defop "Q" (i a) (pop-state i))

(defun concat-matrix (interp matrix)
  "Put MATRIX on the transform of INTERP and its canvas."
  (let ((state (interpreter-state interp)))
    (setf (gstate-ctm state) (matrix-multiply matrix (gstate-ctm state)))
    (canvas-concat (interpreter-canvas interp) matrix)))

(defop "cm" (i a)
  (let ((n (nums a 6)))
    (when n (concat-matrix i (matrix-from n)))))

(defop "w" (i a)
  (let ((n (nums a 1))) (when n (setf (gstate-line-width
                                       (interpreter-state i))
                                      (abs (first n))))))
(defop "J" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-cap (interpreter-state i))
                  (case (round (first n)) (1 :round) (2 :square)
                    (t :butt))))))
(defop "j" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-join (interpreter-state i))
                  (case (round (first n)) (1 :round) (2 :bevel)
                    (t :miter))))))
(defop "M" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-miter-limit (interpreter-state i)) (first n)))))
(defop "d" (i a)
  (when (and (>= (length a) 2) (simple-vector-p (nth (- (length a) 2) a)))
    (let ((array (map 'list #'d (nth (- (length a) 2) a))))
      (setf (gstate-dash (interpreter-state i))
            (if (and array (some #'plusp array)) array '())
            (gstate-phase (interpreter-state i)) (d (car (last a)))))))
(defop "ri" (i a) nil)
(defop "i" (i a) nil)

;;; Transparency

(defparameter *blend-names*
  '((:|Normal| . :normal) (:|Compatible| . :normal)
    (:|Multiply| . :multiply) (:|Screen| . :screen)
    (:|Overlay| . :overlay) (:|Darken| . :darken) (:|Lighten| . :lighten)
    (:|ColorDodge| . :color-dodge) (:|ColorBurn| . :color-burn)
    (:|HardLight| . :hard-light) (:|SoftLight| . :soft-light)
    (:|Difference| . :difference) (:|Exclusion| . :exclusion)
    (:|Hue| . :hue) (:|Saturation| . :saturation) (:|Color| . :color)
    (:|Luminosity| . :luminosity))
  "The names of the blend modes of PDF and the keywords of the canvas.")

(defun blend-keyword (object)
  "Return the blend mode keyword for the BM entry OBJECT, a name or an
array of them of which the first that is known counts, or NIL."
  (if (simple-vector-p object)
      (some #'blend-keyword (coerce object 'list))
      (cdr (assoc object *blend-names*))))

(defun backdrop-rgb (doc dict)
  "Return the red, green and blue of the BC entry of the soft mask DICT,
black when it has none."
  (let ((bc (ref-array doc dict :|BC|)))
    (if (and bc (member (length bc) '(1 3 4)))
        (let ((c (map 'list (lambda (x) (d (resolve doc x))) bc)))
          (multiple-value-list
           (colorspace-rgb (case (length c)
                             (1 (device-gray)) (3 (device-rgb))
                             (t (device-cmyk)))
                           c)))
        '(0d0 0d0 0d0))))

(defun mask-from-canvas (canvas luminosity transfer)
  "Return the picture of the soft mask that the raster CANVAS has drawn:
the luminosity of each point, or its alpha, put through the function
TRANSFER if there is one."
  (let* ((image (raster-canvas-image canvas))
         (data (image-data image))
         (table (make-array 256)))
    (dotimes (i 256)
      (setf (aref table i)
            (if transfer
                (let ((v (first (call-pdf-function transfer (/ i 255d0)))))
                  (max 0 (min 255 (round (* 255 v)))))
                i)))
    (dotimes (p (/ (length data) 4) image)
      (let* ((i (* 4 p))
             (v (if luminosity
                    (round (+ (* 0.3d0 (aref data i))
                              (* 0.59d0 (aref data (+ i 1)))
                              (* 0.11d0 (aref data (+ i 2)))))
                    (aref data (+ i 3)))))
        (setf (aref data i) 0 (aref data (+ i 1)) 0 (aref data (+ i 2)) 0
              (aref data (+ i 3)) (aref table (min 255 v)))))))

(defun render-mask (interp dict)
  "Return the picture of the soft mask DICT as drawn from the state of
INTERP, on the pixels of the page, or NIL."
  (let* ((doc (interpreter-document interp))
         (group (ref doc dict :|G|))
         (luminosity (eq (ref doc dict :|S|) :|Luminosity|))
         (w (ceiling (interpreter-shown-width interp)))
         (h (ceiling (interpreter-shown-height interp)))
         (tr (ref doc dict :|TR|))
         (transfer (and tr (not (eq tr :|Identity|))
                        (make-pdf-function doc tr))))
    (when (and (pdf-stream-p group) (plusp w) (plusp h)
               (< (interpreter-depth interp) *max-form-depth*))
      (let ((mask-canvas (make-raster-canvas w h))
            (saved-canvas (interpreter-canvas interp))
            (saved-state (interpreter-state interp))
            (saved-stack (interpreter-stack interp))
            (saved-clip (interpreter-clip interp))
            (ctm (gstate-ctm (interpreter-state interp))))
        (when luminosity
          (destructuring-bind (r g b) (backdrop-rgb doc dict)
            (let ((all (make-path)))
              (path-rectangle all 0 0 w h)
              (canvas-fill mask-canvas all (make-color r g b 1) :nonzero))))
        (canvas-concat mask-canvas ctm)
        (unwind-protect
             (progn
               (setf (interpreter-canvas interp) mask-canvas
                     (interpreter-state interp) (make-gstate :ctm ctm)
                     (interpreter-stack interp) '())
               (let ((initial (device-gray)))
                 (set-fill-components interp initial '(0d0))
                 (set-stroke-components interp initial '(0d0)))
               (run-form interp group))
          (setf (interpreter-canvas interp) saved-canvas
                (interpreter-state interp) saved-state
                (interpreter-stack interp) saved-stack
                (interpreter-clip interp) saved-clip))
        (mask-from-canvas mask-canvas luminosity transfer)))))

(defun set-soft-mask (interp dict)
  "Make the soft mask DICT the mask of the canvas of INTERP."
  (when *text-sink* (return-from set-soft-mask nil))
  (let* ((state (interpreter-state interp))
         (key (list dict (matrix-list (gstate-ctm state))))
         (cache (interpreter-masks interp)))
    (multiple-value-bind (image found) (gethash key cache)
      (unless found
        (setf image (ignore-errors (render-mask interp dict))
              (gethash key cache) image))
      (setf (gstate-smask state) (and image t))
      (canvas-soft-mask (interpreter-canvas interp) image))))

(defun apply-ext-gstate (interp dict)
  "Do what the graphics state parameter dictionary DICT says."
  (let ((doc (interpreter-document interp))
        (state (interpreter-state interp)))
    (when (pdf-dict-p dict)
      (let ((lw (ref-number doc dict :|LW|)))
        (when lw (setf (gstate-line-width state) (d lw))))
      (let ((lc (ref-number doc dict :|LC|)))
        (when lc (setf (gstate-cap state)
                       (case (round lc) (1 :round) (2 :square) (t :butt)))))
      (let ((lj (ref-number doc dict :|LJ|)))
        (when lj (setf (gstate-join state)
                       (case (round lj) (1 :round) (2 :bevel) (t :miter)))))
      (let ((ml (ref-number doc dict :|ML|)))
        (when ml (setf (gstate-miter-limit state) (d ml))))
      (let ((da (ref-array doc dict :|D|)))
        (when (and da (= (length da) 2) (simple-vector-p (aref da 0)))
          (setf (gstate-dash state)
                (let ((l (map 'list (lambda (x) (d (resolve doc x)))
                              (aref da 0))))
                  (if (some #'plusp l) l '()))
                (gstate-phase state) (d (aref da 1)))))
      (let ((ca (ref-number doc dict :|ca|)))
        (when ca (setf (gstate-fill-alpha state)
                       (max 0d0 (min 1d0 (d ca))))))
      (let ((ca (ref-number doc dict :|CA|)))
        (when ca (setf (gstate-stroke-alpha state)
                       (max 0d0 (min 1d0 (d ca))))))
      (let ((mode (blend-keyword (ref doc dict :|BM|))))
        (when mode
          (setf (gstate-blend state) mode)
          (canvas-blend-mode (interpreter-canvas interp) mode)))
      (let ((mask (ref doc dict :|SMask|)))
        (cond ((eq mask :|None|)
               (setf (gstate-smask state) nil)
               (canvas-soft-mask (interpreter-canvas interp) nil))
              ((pdf-dict-p mask) (set-soft-mask interp mask))))
      (let ((font (ref-array doc dict :|Font|)))
        (when (and font (= (length font) 2))
          (let ((object (resolve doc (aref font 0))))
            (when (pdf-dict-p object)
              (setf (gstate-font state) (load-font interp object)
                    (gstate-font-size state) (d (aref font 1))))))))))

(defun resource (interp category name)
  "Return the entry NAME of the dictionary CATEGORY of the resources of
INTERP, resolved, or NIL."
  (let* ((doc (interpreter-document interp))
         (resources (interpreter-resources interp))
         (table (and resources (ref doc resources category))))
    (and (pdf-dict-p table) (let ((v (dict-get table name)))
                              (and v (resolve doc v))))))

(defop "gs" (i a)
  (when (keywordp (car (last a)))
    (apply-ext-gstate i (resource i :|ExtGState| (car (last a))))))

;;; Path construction

(defop "m" (i a)
  (let ((n (nums a 2)))
    (when n (path-move-to (interpreter-path i) (first n) (second n)))))
(defop "l" (i a)
  (let ((n (nums a 2)))
    (when n (path-line-to (interpreter-path i) (first n) (second n)))))
(defop "c" (i a)
  (let ((n (nums a 6)))
    (when n (apply #'path-curve-to (interpreter-path i) n))))
(defop "v" (i a)
  (let ((n (nums a 4)) (p (interpreter-path i)))
    (when n
      (multiple-value-bind (x y) (path-current-point p)
        (when x
          (path-curve-to p x y (first n) (second n) (third n)
                         (fourth n)))))))
(defop "y" (i a)
  (let ((n (nums a 4)))
    (when n
      (path-curve-to (interpreter-path i) (first n) (second n)
                     (third n) (fourth n) (third n) (fourth n)))))
(defop "h" (i a) (path-close (interpreter-path i)))
(defop "re" (i a)
  (let ((n (nums a 4)))
    (when n (apply #'path-rectangle (interpreter-path i) n))))

;;; Painting

(defop "S" (i a) (paint-path i :stroke t))
(defop "s" (i a) (paint-path i :stroke t :close t))
(defop "f" (i a) (paint-path i :fill :nonzero))
(defop "F" (i a) (paint-path i :fill :nonzero))
(defop "f*" (i a) (paint-path i :fill :even-odd))
(defop "B" (i a) (paint-path i :fill :nonzero :stroke t))
(defop "B*" (i a) (paint-path i :fill :even-odd :stroke t))
(defop "b" (i a) (paint-path i :fill :nonzero :stroke t :close t))
(defop "b*" (i a) (paint-path i :fill :even-odd :stroke t :close t))
(defop "n" (i a) (end-path i))
(defop "W" (i a) (setf (interpreter-clip i) :nonzero))
(defop "W*" (i a) (setf (interpreter-clip i) :even-odd))

;;; Color

(defun color-operands (a)
  "Return the numbers among the operands A."
  (loop :for x :in a :when (realp x) :collect (d x)))

(defop "g" (i a)
  (let ((n (nums a 1)))
    (when n (set-fill-components i (device-gray) n))))
(defop "G" (i a)
  (let ((n (nums a 1)))
    (when n (set-stroke-components i (device-gray) n))))
(defop "rg" (i a)
  (let ((n (nums a 3)))
    (when n (set-fill-components i (device-rgb) n))))
(defop "RG" (i a)
  (let ((n (nums a 3)))
    (when n (set-stroke-components i (device-rgb) n))))
(defop "k" (i a)
  (let ((n (nums a 4)))
    (when n (set-fill-components i (device-cmyk) n))))
(defop "K" (i a)
  (let ((n (nums a 4)))
    (when n (set-stroke-components i (device-cmyk) n))))

(defun named-space (interp name)
  "Return the color space that NAME stands for in INTERP."
  (parse-colorspace (interpreter-document interp) name
                    (interpreter-resources interp)))

(defop "cs" (i a)
  (when (keywordp (car (last a)))
    (let ((space (named-space i (car (last a)))))
      (set-fill-components i space (colorspace-initial space)))))
(defop "CS" (i a)
  (when (keywordp (car (last a)))
    (let ((space (named-space i (car (last a)))))
      (set-stroke-components i space (colorspace-initial space)))))

(defun set-color-operands (interp a stroke)
  "Do SC, SCN, sc or scn: the numbers of A are the components, in the color
space of the state."
  (let* ((state (interpreter-state interp))
         (space (or (if stroke (gstate-stroke-space state)
                        (gstate-fill-space state))
                    (device-gray)))
         (numbers (color-operands a)))
    (if (eq (colorspace-kind space) :pattern)
        (set-pattern interp a stroke space numbers)
        (if stroke
            (set-stroke-components interp space numbers)
            (set-fill-components interp space numbers)))))

(defop "sc" (i a) (set-color-operands i a nil))
(defop "scn" (i a) (set-color-operands i a nil))
(defop "SC" (i a) (set-color-operands i a t))
(defop "SCN" (i a) (set-color-operands i a t))

;;; Text

(defun set-text-matrix (interp matrix &optional line)
  "Make MATRIX the text matrix of INTERP, and the line matrix too when LINE
is true."
  (setf (interpreter-text-matrix interp) matrix)
  (when line (setf (interpreter-line-matrix interp) matrix)))

(defop "BT" (i a)
  (set-text-matrix i (identity-matrix) t))
(defun apply-text-clip (interp)
  "Clip to the glyphs that the render modes 4 to 7 collected in the text
object that has just ended."
  (let ((paths (interpreter-text-clip interp)))
    (when paths
      (setf (interpreter-text-clip interp) '())
      (let ((all (make-path)))
        (dolist (p (reverse paths))
          (map-path (lambda (op x1 y1 x2 y2 x3 y3)
                      (ecase op
                        (:move (path-move-to all x1 y1))
                        (:line (path-line-to all x1 y1))
                        (:curve (path-curve-to all x1 y1 x2 y2 x3 y3))
                        (:close (path-close all))))
                    p))
        (canvas-clip (interpreter-canvas interp) all :nonzero)))))

(defop "ET" (i a) (apply-text-clip i))
(defop "Tc" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-char-space (interpreter-state i)) (first n)))))
(defop "Tw" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-word-space (interpreter-state i)) (first n)))))
(defop "Tz" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-hscale (interpreter-state i))
                  (/ (first n) 100d0)))))
(defop "TL" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-leading (interpreter-state i)) (first n)))))
(defop "Ts" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-rise (interpreter-state i)) (first n)))))
(defop "Tr" (i a)
  (let ((n (nums a 1)))
    (when n (setf (gstate-render-mode (interpreter-state i))
                  (round (first n))))))

(defun load-font (interp dict)
  "Return the font that the dictionary DICT makes, the same one each time,
or NIL when it cannot be read."
  (multiple-value-bind (font found) (gethash dict (interpreter-fonts interp))
    (if found
        font
        (setf (gethash dict (interpreter-fonts interp))
              (ignore-errors
               (load-pdf-font (interpreter-document interp) dict))))))

(defop "Tf" (i a)
  (when (and (>= (length a) 2) (keywordp (nth (- (length a) 2) a)))
    (let ((dict (resource i :|Font| (nth (- (length a) 2) a)))
          (state (interpreter-state i)))
      (setf (gstate-font-size state) (d (car (last a)))
            (gstate-font state) (and (pdf-dict-p dict)
                                     (load-font i dict))))))

(defun move-text (interp tx ty)
  "Move the start of the line of text by TX and TY."
  (let ((m (matrix-multiply (translation-matrix tx ty)
                            (interpreter-line-matrix interp))))
    (set-text-matrix interp m t)))

(defop "Td" (i a)
  (let ((n (nums a 2))) (when n (move-text i (first n) (second n)))))
(defop "TD" (i a)
  (let ((n (nums a 2)))
    (when n
      (setf (gstate-leading (interpreter-state i)) (- (second n)))
      (move-text i (first n) (second n)))))
(defop "Tm" (i a)
  (let ((n (nums a 6))) (when n (set-text-matrix i (matrix-from n) t))))
(defun next-line (interp)
  "Move to the start of the next line of text."
  (move-text interp 0d0 (- (gstate-leading (interpreter-state interp)))))
(defop "T*" (i a) (next-line i))

(defun glyph-matrix (state)
  "Return the matrix of the text parameters of STATE: the size of the
font, the horizontal scale and the rise."
  (let ((size (gstate-font-size state)))
    (make-matrix (* size (gstate-hscale state)) 0 0 size 0
                 (gstate-rise state))))

(defun draw-outline (interp path scale &optional (dx 0d0) (dy 0d0))
  "Draw the outline PATH, in units of which SCALE make an em, at the text
matrix, as the render mode says, moved by DX and DY em."
  (let* ((state (interpreter-state interp))
         (canvas (interpreter-canvas interp))
         (m (matrix-multiply
             (matrix-multiply (make-matrix scale 0 0 scale dx dy)
                              (glyph-matrix state))
             (interpreter-text-matrix interp)))
         (mode (mod (gstate-render-mode state) 8))
         (k (sqrt (abs (- (* (aref m 0) (aref m 3))
                          (* (aref m 1) (aref m 2)))))))
    (when (and (>= mode 4) (not (path-empty-p path)) (plusp k))
      (push (transform-path path m) (interpreter-text-clip interp)))
    (when (and (not (path-empty-p path)) (plusp k)
               (member mode '(0 1 2 4 5 6)))
      (canvas-save canvas)
      (canvas-concat canvas m)
      (when (member mode '(0 2 4 6))
        (fill-path interp path :nonzero
                   (matrix-multiply m (gstate-ctm state))))
      (when (member mode '(1 2 5 6))
        (stroke-path interp path
                     (make-stroke
                      :width (/ (gstate-line-width state) k)
                      :cap (gstate-cap state)
                      :join (gstate-join state)
                      :miter-limit (gstate-miter-limit state)
                      :dash (mapcar (lambda (x) (/ x k))
                                    (gstate-dash state))
                      :phase (/ (gstate-phase state) k))
                     (matrix-multiply m (gstate-ctm state))))
      (canvas-restore canvas))))

(defun draw-type3 (interp font code)
  "Run the char proc of CODE in the Type 3 FONT at the text matrix."
  (let ((proc (font-char-proc font code)))
    (when (and proc (< (interpreter-depth interp) *max-form-depth*))
      (let* ((state (interpreter-state interp))
             (doc (interpreter-document interp))
             (outer (interpreter-resources interp))
             (path (interpreter-path interp))
             (m (matrix-multiply
                 (matrix-multiply (matrix-from (pdf-font-matrix font))
                                  (glyph-matrix state))
                 (interpreter-text-matrix interp)))
             (text (interpreter-text-matrix interp))
             (line (interpreter-line-matrix interp)))
        (push-state interp)
        (unwind-protect
             (progn
               (concat-matrix interp m)
               (setf (interpreter-resources interp)
                     (or (font-char-resources font) outer)
                     (interpreter-path interp) (make-path))
               (incf (interpreter-depth interp))
               (run-content interp (stream-data doc proc)))
          (decf (interpreter-depth interp))
          (setf (interpreter-resources interp) outer
                (interpreter-path interp) path
                (interpreter-text-matrix interp) text
                (interpreter-line-matrix interp) line)
          (pop-state interp))))))

(defun report-glyph (interp font code bytes vertical)
  "Tell *TEXT-SINK* the characters of the glyph that CODE of BYTES bytes
in FONT is at the text matrix of INTERP, and the box that it has."
  (let ((text (font-unicode font code bytes)))
    (when (and text (plusp (length text)))
      (let* ((state (interpreter-state interp))
             (w (let ((w (font-width font code bytes)))
                  (if (plusp w) w 0.5d0)))
             (m (matrix-multiply
                 (matrix-multiply (glyph-matrix state)
                                  (interpreter-text-matrix interp))
                 (gstate-ctm state))))
        (multiple-value-bind (ascent descent) (font-box font)
          (if vertical
              (multiple-value-bind (w1 vx vy)
                  (font-vertical-metrics font code bytes)
                (declare (ignore w1))
                (funcall *text-sink* text m (- vx) (- descent vy)
                         (- w vx) (- ascent vy)))
              (funcall *text-sink* text m 0d0 descent w ascent)))))))

(defun show-string (interp octets)
  "Draw the string OCTETS in the font of the state, and move the text on
past each code."
  (let* ((state (interpreter-state interp))
         (font (gstate-font state)))
    (when font
      (dolist (item (font-codes font octets))
        (destructuring-bind (code bytes) item
          (let ((vertical (and (eq (pdf-font-kind font) :composite)
                               (pdf-font-vertical-p font))))
            (cond
              (*text-sink*
               (report-glyph interp font code bytes vertical))
              ((eq (pdf-font-kind font) :type3)
               (draw-type3 interp font code))
              (vertical
               (multiple-value-bind (path scale)
                   (font-outline font code bytes)
                 (multiple-value-bind (w1 vx vy)
                     (font-vertical-metrics font code bytes)
                   (declare (ignore w1))
                   (when path (draw-outline interp path scale (- vx)
                                            (- vy))))))
              (t
               (multiple-value-bind (path scale)
                   (font-outline font code bytes)
                 (when path (draw-outline interp path scale)))))
            (let ((space (+ (gstate-char-space state)
                            (if (and (= bytes 1) (= code 32))
                                (gstate-word-space state)
                                0))))
              (multiple-value-bind (tx ty)
                  (if vertical
                      (values 0d0
                              (+ (* (font-vertical-metrics font code bytes)
                                    (gstate-font-size state))
                                 space))
                      (values (* (+ (* (font-width font code bytes)
                                       (gstate-font-size state))
                                    space)
                                 (gstate-hscale state))
                              0d0))
                (set-text-matrix
                 interp (matrix-multiply (translation-matrix tx ty)
                                         (interpreter-text-matrix
                                          interp)))))))))))

(defop "Tj" (i a)
  (let ((s (car (last a)))) (when (pdf-string-p s) (show-string i s))))
(defop "'" (i a)
  (next-line i)
  (let ((s (car (last a)))) (when (pdf-string-p s) (show-string i s))))
(defop "\"" (i a)
  (when (>= (length a) 3)
    (let ((state (interpreter-state i)))
      (setf (gstate-word-space state) (d (nth (- (length a) 3) a))
            (gstate-char-space state) (d (nth (- (length a) 2) a)))))
  (next-line i)
  (let ((s (car (last a)))) (when (pdf-string-p s) (show-string i s))))
(defop "TJ" (i a)
  (let ((array (car (last a))))
    (when (simple-vector-p array)
      (let ((state (interpreter-state i)))
        (loop :for item :across array
              :do (cond ((pdf-string-p item) (show-string i item))
                        ((realp item)
                         (let ((shift (* (- (/ (d item) 1000d0))
                                         (gstate-font-size state)
                                         (gstate-hscale state))))
                           (set-text-matrix
                            i (matrix-multiply
                               (translation-matrix shift 0d0)
                               (interpreter-text-matrix i)))))))))))

;;; Marked content and other things with nothing to draw

(dolist (name '("d0" "d1" "MP" "DP" "BMC" "BDC" "EMC" "BX" "EX"))
  (setf (gethash (intern name :yogi/library/pdf-operators) *operators*)
        (lambda (interp args) (declare (ignore interp args)) nil)))

(defop "sh" (i a)
  (when (keywordp (car (last a)))
    (let* ((object (resource i :|Shading| (car (last a))))
           (shading (and object (shading-for i object))))
      (when shading
        (let ((ctm (gstate-ctm (interpreter-state i))))
          (paint-shading i shading ctm
                         (list 0 0 (interpreter-shown-width i)
                               (interpreter-shown-height i))
                         ctm))))))

;;; Images and forms

(defun draw-picture (interp image)
  "Draw IMAGE in the unit square of the space of INTERP."
  (when image
    (let ((canvas (interpreter-canvas interp))
          (alpha (gstate-fill-alpha (interpreter-state interp))))
      (if (< alpha 1d0)
          (progn (canvas-begin-group canvas alpha)
                 (unwind-protect (canvas-image canvas image)
                   (canvas-end-group canvas)))
          (canvas-image canvas image)))))

(defun xobject-image (interp stream)
  "Return the picture of the image STREAM, in the colors of the state when
it is a mask, read once."
  (when *text-sink* (return-from xobject-image nil))
  (let* ((state (interpreter-state interp))
         (key (list stream (gstate-fill-rgb state)))
         (cache (interpreter-images interp)))
    (multiple-value-bind (image found) (gethash key cache)
      (if found
          image
          (setf (gethash key cache)
                (ignore-errors
                 (decode-image (interpreter-document interp) stream
                               (interpreter-resources interp)
                               :fill (gstate-fill-rgb state))))))))

(defun run-form (interp stream)
  "Run the form XObject STREAM inside the page of INTERP."
  (when (< (interpreter-depth interp) *max-form-depth*)
    (let* ((doc (interpreter-document interp))
           (dict (pdf-stream-dict stream))
           (matrix (let ((m (ref-array doc dict :|Matrix|)))
                     (and m (= (length m) 6)
                          (matrix-from (coerce m 'list)))))
           (bbox (let ((b (ref-array doc dict :|BBox|)))
                   (and b (= (length b) 4) (map 'list #'d b))))
           (resources (let ((r (ref doc dict :|Resources|)))
                        (if (pdf-dict-p r) r (interpreter-resources interp))))
           (outer (interpreter-resources interp))
           (outer-base (interpreter-base-ctm interp))
           (path (interpreter-path interp))
           (canvas (interpreter-canvas interp))
           (outer-state (interpreter-state interp))
           (group (and (eq (ref doc (ref doc dict :|Group|) :|S|)
                           :|Transparency|)
                       (or (< (gstate-fill-alpha outer-state) 1d0)
                           (not (eq (gstate-blend outer-state) :normal))
                           (gstate-smask outer-state))
                       (gstate-fill-alpha outer-state))))
      (when group (canvas-begin-group canvas group))
      (push-state interp)
      (when group
        (let ((state (interpreter-state interp)))
          (setf (gstate-fill-alpha state) 1d0 (gstate-stroke-alpha state) 1d0
                (gstate-blend state) :normal (gstate-smask state) nil)))
      (unwind-protect
           (progn
             (when matrix (concat-matrix interp matrix))
             (setf (interpreter-base-ctm interp)
                   (gstate-ctm (interpreter-state interp)))
             (when bbox
               (let ((box (make-path)))
                 (path-rectangle box (first bbox) (second bbox)
                                 (- (third bbox) (first bbox))
                                 (- (fourth bbox) (second bbox)))
                 (canvas-clip (interpreter-canvas interp) box :nonzero)))
             (setf (interpreter-resources interp) resources
                   (interpreter-path interp) (make-path))
             (incf (interpreter-depth interp))
             (run-content interp (stream-data doc stream)))
        (decf (interpreter-depth interp))
        (setf (interpreter-resources interp) outer
              (interpreter-base-ctm interp) outer-base
              (interpreter-path interp) path)
        (pop-state interp)
        (when group (canvas-end-group canvas))))))

(defop "Do" (i a)
  (when (keywordp (car (last a)))
    (let ((object (resource i :|XObject| (car (last a)))))
      (when (pdf-stream-p object)
        (let ((subtype (ref (interpreter-document i) object :|Subtype|)))
          (case subtype
            (:|Image| (draw-picture i (xobject-image i object)))
            (:|Form| (run-form i object))))))))

(defun read-inline-image (interp lexer)
  "Read an inline image at LEXER, after BI, and draw it."
  (let ((dict (make-pdf-dict)) (key nil))
    (loop
      (let ((object (parse-object lexer)))
        (cond ((pdf-eof-p object) (return-from read-inline-image))
              ((and (pdf-operator-p object)
                    (string= (symbol-name object) "ID"))
               (return))
              ((null key) (when (keywordp object) (setf key object)))
              (t (dict-set dict key object) (setf key nil)))))
    ;; one white space character follows ID
    (let* ((data (lexer-data lexer)) (end (lexer-end lexer))
           (start (let ((p (lexer-pos lexer)))
                    (if (and (< p end) (white-p (aref data p))) (1+ p) p)))
           (stop (find-image-end interp data start end dict)))
      (setf (lexer-pos lexer) (min end (+ stop 2)))
      (let* ((stream (make-pdf-stream (inline-dict dict) data start stop))
             (image (unless *text-sink*
                     (ignore-errors
                     (decode-image (interpreter-document interp) stream
                                   (interpreter-resources interp)
                                   :fill (gstate-fill-rgb
                                          (interpreter-state interp))
                                   :dict dict)))))
        (draw-picture interp image)))))

(defun inline-dict (dict)
  "Return DICT, the keys of an inline image, with the keys that a stream
has, so that its filters are found."
  (let ((new (make-pdf-dict)))
    (yogi/library/pdf-object:do-dict (key value dict)
      (dict-set new (case key
                      (:|F| :|Filter|) (:|DP| :|DecodeParms|)
                      (:|W| :|Width|) (:|H| :|Height|)
                      (t key))
                value))
    new))

(defun find-image-end (interp data start end dict)
  "Return where the bytes of an inline image that start at START in DATA
end, which is before the white space and EI that follow them."
  (declare (ignore interp dict))
  (declare (type octets data) (type fixnum start end))
  (loop :for i :from start :below (- end 1)
        :do (when (and (= (aref data i) 69) (= (aref data (1+ i)) 73)
                       (or (= i start) (white-p (aref data (1- i))))
                       (or (>= (+ i 2) end) (white-p (aref data (+ i 2))))
                       (loop :for k :from (+ i 2) :below (min end (+ i 12))
                             :always (let ((b (aref data k)))
                                       (or (white-p b) (<= 32 b 126)))))
              (return (if (and (> i start) (white-p (aref data (1- i))))
                          (1- i)
                          i)))
        :finally (return end)))

(defop "BI" (i a) nil)

;;; Running

(defun run-content (interp bytes)
  "Run the content BYTES in INTERP: read objects, and at each operator do
it with the operands that were before it. Unknown operators and operators
that fail are skipped."
  (let ((lexer (make-lexer bytes)) (operands '()))
    (loop
      (let ((object (handler-case (parse-object lexer)
                      (error () 'pdf-eof))))
        (cond
          ((pdf-eof-p object)
           (when (>= (lexer-pos lexer) (lexer-end lexer)) (return))
           (setf operands '()))
          ((pdf-operator-p object)
           (if (string= (symbol-name object) "BI")
               (progn (ignore-errors (read-inline-image interp lexer))
                      (setf operands '()))
               (let ((function (gethash object *operators*)))
                 (when function
                   (ignore-errors (funcall function interp
                                           (reverse operands))))
                 (setf operands '()))))
          (t (push object operands)
             (when (> (length operands) 64)
               (setf operands (subseq operands 0 64)))))))))

(defun render-page (page canvas &key (scale 1))
  "Draw PAGE on CANVAS: first the transform that puts the crop box at the
origin, turned and SCALE times as big, with the y axis up, and then the
content. Return NIL."
  (let* ((doc (pdf-page-document page))
         (interp (make-interpreter :document doc :canvas canvas
                                   :resources (page-resources page))))
    (canvas-save canvas)
    (unwind-protect
         (progn
           (canvas-concat canvas (page-matrix page scale))
           (setf (gstate-ctm (interpreter-state interp))
                 (page-matrix page scale)
                 (interpreter-base-ctm interp) (page-matrix page scale))
           (destructuring-bind (x0 y0 x1 y1) (page-crop-box page)
             (let ((w (* scale (- x1 x0))) (h (* scale (- y1 y0))))
               (if (member (page-rotate page) '(90 270))
                   (setf (interpreter-shown-width interp) (float h 1d0)
                         (interpreter-shown-height interp) (float w 1d0))
                   (setf (interpreter-shown-width interp) (float w 1d0)
                         (interpreter-shown-height interp) (float h 1d0)))))
           (let ((initial (device-gray)))
             (set-fill-components interp initial '(0d0))
             (set-stroke-components interp initial '(0d0)))
           (run-content interp (page-content page)))
      (canvas-restore canvas))
    nil))
