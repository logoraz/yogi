(defpackage :yogi/library/canvas
  (:use :cl)
  (:import-from :yogi/library/matrix
                #:matrix-list)
  (:import-from :yogi/library/path
                #:copy-path
                #:path-list)
  (:export #:color
           #:make-color
           #:color-red
           #:color-green
           #:color-blue
           #:color-alpha
           #:color-list
           #:stroke
           #:make-stroke
           #:stroke-width
           #:stroke-cap
           #:stroke-join
           #:stroke-miter-limit
           #:stroke-dash
           #:stroke-phase
           #:stroke-list
           #:image
           #:make-image
           #:image-width
           #:image-height
           #:image-data
           #:canvas
           #:canvas-save
           #:canvas-restore
           #:canvas-concat
           #:canvas-clip
           #:canvas-fill
           #:canvas-stroke
           #:canvas-image
           #:canvas-blend-mode
           #:canvas-soft-mask
           #:canvas-begin-group
           #:canvas-end-group
           #:*blend-modes*
           #:with-saved-canvas
           #:recording-canvas
           #:canvas-operations)
  (:documentation "What a document is drawn with: the protocol that the
readers of documents draw through and the things that backends draw. A
reader of PDF, a layout of Markdown and a page of text all end in calls
to the same few generic functions, CANVAS-FILL, CANVAS-STROKE, CANVAS-CLIP
and CANVAS-IMAGE, with CANVAS-SAVE, CANVAS-RESTORE and CANVAS-CONCAT for
the state. The text itself is drawn as the outlines of its glyphs, which
are paths, so that no backend has to know a font. A backend is a class of
CANVAS that has the methods: cairo for the window first, and the
rasterizer of cl-raster after it. RECORDING-CANVAS keeps what it was told,
for the tests and for a page that is drawn again. Nothing here needs yogi
or a window."))

(in-package :yogi/library/canvas)

;;; Code:


;;; Things that are drawn with

(defstruct (color (:constructor %make-color) (:copier nil))
  "A color: RED, GREEN, BLUE and ALPHA, each a single float from 0 to 1,
the alpha being how much of it covers what is under it."
  (red 0f0 :type single-float)
  (green 0f0 :type single-float)
  (blue 0f0 :type single-float)
  (alpha 1f0 :type single-float))

(defun clamp-unit (x)
  "Return X as a single float, held to the range from 0 to 1."
  (float (max 0 (min 1 x)) 1f0))

(defun make-color (red green blue &optional (alpha 1))
  "Return the color of RED, GREEN and BLUE, each from 0 to 1, as covering
as ALPHA says; numbers out of the range are held to it."
  (%make-color :red (clamp-unit red)
               :green (clamp-unit green)
               :blue (clamp-unit blue)
               :alpha (clamp-unit alpha)))

(defun color-list (color)
  "Return COLOR as the list (RED GREEN BLUE ALPHA)."
  (list (color-red color) (color-green color)
        (color-blue color) (color-alpha color)))

(defstruct (stroke (:constructor %make-stroke) (:copier nil))
  "How a line is drawn: WIDTH, the end CAP, the JOIN of its segments, the
MITER-LIMIT, and the DASH, a list of lengths for the marks and the gaps,
that starts PHASE into the pattern."
  (width 1d0 :type double-float)
  (cap :butt :type (member :butt :round :square))
  (join :miter :type (member :miter :round :bevel))
  (miter-limit 10d0 :type double-float)
  (dash nil :type list)
  (phase 0d0 :type double-float))

(defun make-stroke (&key (width 1) (cap :butt) (join :miter)
                      (miter-limit 10) dash (phase 0))
  "Return how a line is drawn, with the defaults of PDF: a line of WIDTH
one, with butt ends and mitered joins, and not dashed. CAP is :BUTT,
:ROUND or :SQUARE; JOIN is :MITER, :ROUND or :BEVEL."
  (%make-stroke :width (float width 1d0)
                :cap cap
                :join join
                :miter-limit (float miter-limit 1d0)
                :dash (mapcar (lambda (x) (float x 1d0)) dash)
                :phase (float phase 1d0)))

(defun stroke-list (stroke)
  "Return STROKE as a property list of its width, cap, join, miter limit,
dash and phase."
  (list :width (stroke-width stroke)
        :cap (stroke-cap stroke)
        :join (stroke-join stroke)
        :miter-limit (stroke-miter-limit stroke)
        :dash (stroke-dash stroke)
        :phase (stroke-phase stroke)))

(defstruct (image (:constructor %make-image) (:copier nil))
  "A picture: WIDTH and HEIGHT in pixels, and DATA, four bytes for each
pixel, red, green, blue and alpha, the alpha not multiplied in, a row at a
time from the top."
  (width 0 :type (integer 0))
  (height 0 :type (integer 0))
  (data (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*))))

(defun make-image (width height &optional data)
  "Return the picture WIDTH by HEIGHT pixels with the bytes DATA, a simple
array of unsigned bytes, four to a pixel. With no DATA it is clear, every
byte zero. DATA that has not four bytes for each pixel is an error."
  (check-type width (integer 0))
  (check-type height (integer 0))
  (let ((size (* 4 width height)))
    (cond ((null data)
           (setf data (make-array size :element-type '(unsigned-byte 8)
                                       :initial-element 0)))
          ((/= (length data) size)
           (error "A picture ~D by ~D needs ~D bytes, not ~D."
                  width height size (length data))))
    (%make-image :width width :height height
                 :data (coerce data '(simple-array (unsigned-byte 8) (*))))))


;;; The protocol

(defclass canvas ()
  ()
  (:documentation "What is drawn on. A backend is a class of this, with
the methods of the generic functions below. The state is the transform
that takes the space that is drawn in to the page, and the clip, and
CANVAS-SAVE and CANVAS-RESTORE keep and bring back both. Space is that of
PDF: the y axis goes up."))

(defgeneric canvas-save (canvas)
  (:documentation "Keep the transform and the clip of CANVAS, to be brought
back by the CANVAS-RESTORE that matches."))

(defgeneric canvas-restore (canvas)
  (:documentation "Bring back the transform and the clip that the last
CANVAS-SAVE kept. A restore with no save is an error."))

(defgeneric canvas-concat (canvas matrix)
  (:documentation "Change the space of CANVAS so that MATRIX takes what is
drawn from the new space into the old one, as the cm operator of PDF does:
what is drawn after is put through MATRIX and then through what the
transform was."))

(defgeneric canvas-clip (canvas path rule)
  (:documentation "Hold what is drawn after to what is inside PATH,
as well as to the clip that there is. RULE is :NONZERO or :EVEN-ODD, and
says what is inside where the parts of PATH cross."))

(defgeneric canvas-fill (canvas path color rule)
  (:documentation "Fill the inside of PATH with COLOR, by RULE, which is
:NONZERO or :EVEN-ODD."))

(defgeneric canvas-stroke (canvas path color stroke)
  (:documentation "Draw the line of PATH in COLOR, as the STROKE says."))

(defgeneric canvas-image (canvas image)
  (:documentation "Draw IMAGE so that it fills the square from (0, 0) to
(1, 1) of the space of CANVAS, its first row at the top, as an image of PDF
is drawn. The matrix of the space says where that is."))

(defparameter *blend-modes*
  '(:normal :multiply :screen :overlay :darken :lighten :color-dodge
    :color-burn :hard-light :soft-light :difference :exclusion :hue
    :saturation :color :luminosity)
  "The blend modes of PDF, as keywords.")

(defgeneric canvas-blend-mode (canvas mode)
  (:documentation "Make MODE, one of *BLEND-MODES*, the way that what is
drawn after is mixed with what is under it, until the CANVAS-RESTORE that
brings the one before. The default method does nothing, for a backend that
only has :NORMAL.")
  (:method ((canvas canvas) mode) (declare (ignore mode)) nil))

(defgeneric canvas-soft-mask (canvas mask)
  (:documentation "Make MASK, a picture or NIL, how much of what is drawn
after shows, until the CANVAS-RESTORE that brings the one before. The
alpha of each point of the picture is the amount, and the picture lies on
the pixels of the device with its first row at the top, one point to a
pixel; a point outside it has no amount. NIL takes the mask away. The
default method does nothing.")
  (:method ((canvas canvas) mask) (declare (ignore mask)) nil))

(defgeneric canvas-begin-group (canvas alpha)
  (:documentation "Start drawing a group, which is put on what is under
it as a whole when CANVAS-END-GROUP comes: with ALPHA, in the blend mode,
the soft mask and the clip that CANVAS has at this call. What is drawn in
the group is drawn in the normal mode, with no mask and from nothing. A
group may hold others. The default method does nothing, so that the
group is drawn straight on the page.")
  (:method ((canvas canvas) alpha) (declare (ignore alpha)) nil))

(defgeneric canvas-end-group (canvas)
  (:documentation "End the group that CANVAS-BEGIN-GROUP started and put it
on what is under it. The default method does nothing.")
  (:method ((canvas canvas)) nil))

(defmacro with-saved-canvas ((canvas) &body body)
  "Run BODY between a CANVAS-SAVE and the CANVAS-RESTORE of CANVAS, which
is done too when BODY leaves by a throw or an error."
  (let ((saved (gensym "CANVAS")))
    `(let ((,saved ,canvas))
       (canvas-save ,saved)
       (unwind-protect (progn ,@body)
         (canvas-restore ,saved)))))


;;; The canvas that keeps

(defclass recording-canvas (canvas)
  ((operations :initform '() :accessor operations)
   (depth :initform 0 :accessor depth))
  (:documentation "A canvas that draws nothing and keeps what it is told,
as a list of what was done, for the tests and for a page that is drawn
again. Paths are copied as they are told, so that they may go on being
built."))

(defun record (canvas item)
  "Put ITEM at the end of what CANVAS has kept."
  (push item (operations canvas))
  nil)

(defun canvas-operations (canvas)
  "Return what the recording CANVAS was told, in order, each as a list:
(:SAVE), (:RESTORE), (:CONCAT (A B C D E F)), (:CLIP PATH RULE),
(:FILL PATH COLOR RULE), (:STROKE PATH COLOR STROKE) or (:IMAGE IMAGE).
The paths are as PATH-LIST gives them, the colors as COLOR-LIST and the
strokes as STROKE-LIST."
  (reverse (operations canvas)))

(defmethod canvas-save ((canvas recording-canvas))
  "Keep that a save was told."
  (incf (depth canvas))
  (record canvas (list :save)))

(defmethod canvas-restore ((canvas recording-canvas))
  "Keep that a restore was told, and refuse one with no save."
  (when (zerop (depth canvas))
    (error "Restore, with no save to bring back."))
  (decf (depth canvas))
  (record canvas (list :restore)))

(defmethod canvas-concat ((canvas recording-canvas) matrix)
  "Keep the elements of MATRIX."
  (record canvas (list :concat (matrix-list matrix))))

(defmethod canvas-clip ((canvas recording-canvas) path rule)
  "Keep a copy of PATH and RULE."
  (record canvas (list :clip (path-list (copy-path path)) rule)))

(defmethod canvas-fill ((canvas recording-canvas) path color rule)
  "Keep a copy of PATH, with COLOR and RULE."
  (record canvas (list :fill (path-list (copy-path path))
                       (color-list color) rule)))

(defmethod canvas-stroke ((canvas recording-canvas) path color stroke)
  "Keep a copy of PATH, with COLOR and STROKE."
  (record canvas (list :stroke (path-list (copy-path path))
                       (color-list color) (stroke-list stroke))))

(defmethod canvas-image ((canvas recording-canvas) image)
  "Keep IMAGE."
  (record canvas (list :image image)))

(defmethod canvas-blend-mode ((canvas recording-canvas) mode)
  "Keep MODE."
  (record canvas (list :blend-mode mode)))

(defmethod canvas-soft-mask ((canvas recording-canvas) mask)
  "Keep MASK."
  (record canvas (list :soft-mask mask)))

(defmethod canvas-begin-group ((canvas recording-canvas) alpha)
  "Keep that a group started, with ALPHA."
  (record canvas (list :begin-group alpha)))

(defmethod canvas-end-group ((canvas recording-canvas))
  "Keep that a group ended."
  (record canvas (list :end-group)))
