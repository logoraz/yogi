(defpackage :yogi/ui/gtk/cellview
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/cellgrid
                #:bottom-top
                #:cell-at
                #:clamp-top
                #:device-cell
                #:grid-fit
                #:make-selection
                #:scrolled-top
                #:selection-anchor-col
                #:selection-anchor-line
                #:selection-bounds
                #:selection-empty-p
                #:selection-head-col
                #:selection-head-line
                #:selection-row-span)
  (:import-from :yogi/workbench/faces
                #:nord-color)
  (:import-from :gtk
                #:+align-end+
                #:+orientation-vertical+
                #:connect
                #:make-adjustment
                #:make-drawing-area
                #:make-event-controller-focus
                #:make-event-controller-motion
                #:make-gesture-click
                #:make-gesture-drag
                #:make-overlay
                #:make-scrollbar
                #:overlay-add-overlay
                #:overlay-child
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-halign
                #:widget-hexpand-p
                #:widget-remove-css-class
                #:widget-queue-draw
                #:widget-vexpand-p)
  (:export #:make-cell-view
           #:cell-view-area
           #:cell-view-widget
           #:cell-view-size
           #:cell-view-focused-p
           #:cell-view-refresh
           #:cell-view-follow
           #:cell-view-selected-text
           #:cell-view-has-selection-p
           #:cell-view-clear-selection
           #:cell-view-selection
           #:cell-view-select
           #:cell-view-scroll
           #:cell-view-copy
           #:cell-view-read-clipboard)
  (:documentation "A grid of cells drawn the way the terminal of VS Code draws
its own, for the terminal and the REPL of Yogi: the rows that are in view, and
only those, drawn on whole device pixels.

The text of the cells is not a GtkTextView, whose layout is made again and
validated in the background each time its text changes, and whose lines have
the fractions that a scale such as 1.75 gives. A cell here is a whole number
of device pixels, as CELLGRID works it out, and each row of text is one Pango
layout whose letter spacing makes every character land on its cell, drawn by
a GtkDrawingArea with Cairo at the scale of the screen, so that nothing is
drawn between pixels.

What is shown comes from a FETCH function, which gives copies of the lines in
view, so that drawing never waits for what changes the lines. REFRESH asks
for them again and draws them once for however many times it is asked before
the window draws. A scroll bar chooses the line at the top, the mouse
selects cells, and the cursor is drawn by the view, filled while the view has
the focus and an outline while it does not."))

(in-package :yogi/ui/gtk/cellview)

;;; Code:

(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (name '("libgtk-4.so.1" "libcairo.so.2" "libpango-1.0.so.0"
                  "libpangocairo-1.0.so.0" "libgobject-2.0.so.0"
                  "libglib-2.0.so.0"))
    (ignore-errors (cffi:load-foreign-library name))))

(defstruct (cell-frame (:copier nil))
  "What is in view: the TOTAL number of lines there are, the FIRST of the
lines in view, the LINES, a list of the characters and the attributes of each
as a cons, and the CURSOR, the line and the cell of it, or NIL."
  (total 0)
  (first 0)
  (lines '())
  (cursor nil))

(defstruct (cell-view (:conc-name cv-) (:copier nil)
                      (:constructor make-cell-view-struct))
  "A view of cells. Its AREA is where they are drawn, its WIDGET the box that
has the area and its scroll bar. FETCH gives the lines in view, STYLE gives
the colors and the flags of an attribute, TEXT the text between two cells and
WORDS the bounds of the word at a cell, ON-RESIZE is told the rows and
cells of a size that changed, and ON-CLICK the line and the cell of a press
of the mouse. TOP is the first line in view, kept while the
view FOLLOWS the end, and DROPPED how many lines were dropped from the start
of the lines that the view was told of. SIZE is the rows and cells there are
room for, FRAME what is in view, METRICS the size of a cell for the SCALE of
the screen and the FONT, and SELECTION what is selected, with the MODE and the
place where the mouse began. FITTING is true while a call to fit is waiting,
SYNCING while the scroll bar is set from here, and FOCUSED when the view has
the focus. COLORS and STYLES keep what was worked out of a color and of an
attribute, WHEEL what the wheel has scrolled by less than a line, and ID is
how a call from the toolkit finds the view. The scroll bar is over the area
and fades away, as an overlay scroll bar does: it is seen while HOVER, the
pointer is over the bar itself, and for a moment after the pointer moved in
the view or the wheel was turned, which SEEN, a time, says. REVEAL is true
while a timer waits to hide it."
  area widget scrollbar adjustment fetch style text words on-resize on-click
  (top 0)
  (follow t)
  (dropped 0)
  (size nil)
  (cell-frame (make-cell-frame))
  (metrics nil)
  (selection nil)
  (anchor nil)
  (fitting nil)
  (syncing nil)
  (focused nil)
  (colors (make-hash-table :test #'equal))
  (styles (make-hash-table))
  (wheel 0d0)
  (drag nil)
  (hover nil)
  (reveal nil)
  (seen 0)
  id)

(defun cell-view-area (view)
  "Return the widget that VIEW is drawn in, which has the focus and the keys."
  (cv-area view))

(defun cell-view-widget (view)
  "Return the widget to put in a window for VIEW: its area and its scroll
bar."
  (cv-widget view))

(defvar *views* (make-hash-table)
  "The views that are alive, by the number that the toolkit calls them with.")

(defvar *view-count* 0
  "How many views were made, which gives the number of the next one.")

(defconstant +before-redraw+ 100
  "The priority of what is done once the window has laid out what it shows,
and before it draws it: just above that of the window's drawing.")

(defconstant +margin+ 4
  "The blank, in pixels of the interface, at the left of the cells.")

(defconstant +wheel-lines+ 3
  "How many lines a step of the wheel scrolls.")


;;; Colors and fonts

(defun parse-color (view text)
  "Return the red, green and blue of TEXT, #rrggbb, each from 0 to 1."
  (let ((found (gethash text (cv-colors view))))
    (or found
        (setf (gethash text (cv-colors view))
              (list (/ (parse-integer text :start 1 :end 3 :radix 16) 255d0)
                    (/ (parse-integer text :start 3 :end 5 :radix 16) 255d0)
                    (/ (parse-integer text :start 5 :end 7 :radix 16)
                       255d0))))))

(defun attr-look (view attr)
  "Return what the cells with the attribute ATTR look like: a list of the
foreground and the background, each the red, green and blue or NIL for the
default, and the flags :BOLD, :DIM, :ITALIC, :UNDERLINE and :STRIKE."
  (or (gethash attr (cv-styles view))
      (setf (gethash attr (cv-styles view))
            (let ((style (funcall (cv-style view) attr)))
              (list :foreground (and (getf style :foreground)
                                     (parse-color view
                                                  (getf style :foreground)))
                    :background (and (getf style :background)
                                     (parse-color view
                                                  (getf style :background)))
                    :bold (getf style :bold)
                    :dim (getf style :dim)
                    :italic (getf style :italic)
                    :underline (getf style :underline)
                    :strike (getf style :strike))))))

(defun widget-pointer (view)
  "Return the pointer of the drawing area of VIEW."
  (gir::this-of (cv-area view)))

(defun surface-scale (view)
  "Return the scale of the surface that the area of VIEW is drawn on, as a
double, which has a fraction on a screen set to 1.75, or NIL when the area
is not on a surface yet."
  (let ((native (cffi:foreign-funcall "gtk_widget_get_native"
                                      :pointer (widget-pointer view)
                                      :pointer)))
    (unless (cffi:null-pointer-p native)
      (let ((surface (cffi:foreign-funcall "gtk_native_get_surface"
                                           :pointer native :pointer)))
        (unless (cffi:null-pointer-p surface)
          (cffi:foreign-funcall "gdk_surface_get_scale"
                                :pointer surface :double))))))

(defun font-text (view)
  "Return the font that the CSS of the area of VIEW gives it, as text."
  (let* ((context (cffi:foreign-funcall "gtk_widget_get_pango_context"
                                        :pointer (widget-pointer view)
                                        :pointer))
         (font (cffi:foreign-funcall "pango_context_get_font_description"
                                     :pointer context :pointer))
         (text (cffi:foreign-funcall "pango_font_description_to_string"
                                     :pointer font :pointer)))
    (prog1 (cffi:foreign-string-to-lisp text)
      (cffi:foreign-funcall "g_free" :pointer text :void))))

(defun device-font (view scale)
  "Return a new font description of the font of the area of VIEW, with an
absolute size in the pixels of the device, at SCALE. It is for the caller to
free."
  (let* ((widget (widget-pointer view))
         (context (cffi:foreign-funcall "gtk_widget_get_pango_context"
                                        :pointer widget :pointer))
         (font (cffi:foreign-funcall "pango_context_get_font_description"
                                     :pointer context :pointer))
         (copy (cffi:foreign-funcall "pango_font_description_copy"
                                     :pointer font :pointer))
         (size (cffi:foreign-funcall "pango_font_description_get_size"
                                     :pointer copy :int))
         (absolute (/= 0 (cffi:foreign-funcall
                          "pango_font_description_get_size_is_absolute"
                          :pointer copy :int)))
         (resolution (let ((value (cffi:foreign-funcall
                                   "pango_cairo_context_get_resolution"
                                   :pointer context :double)))
                       (if (plusp value) value 96d0)))
         (pixels (if absolute
                     (/ size 1024d0)
                     (* (/ size 1024d0) (/ resolution 72d0)))))
    (when (zerop size)
      (setf pixels 14d0))
    (cffi:foreign-funcall "pango_font_description_set_absolute_size"
                          :pointer copy
                          :double (* pixels scale 1024d0)
                          :void)
    copy))

(defun layout-extents (layout)
  "Return the width and the height of LAYOUT in units of Pango."
  (cffi:with-foreign-objects ((width :int) (height :int))
    (cffi:foreign-funcall "pango_layout_get_size"
                          :pointer layout :pointer width :pointer height
                          :void)
    (values (cffi:mem-ref width :int) (cffi:mem-ref height :int))))

(defun measure (view scale)
  "Return the width and the height, as whole device pixels, of a cell of the
font of VIEW at SCALE, and the width of a character in units of Pango, as the
font tells it, which a layout made while drawing is spaced from."
  (let* ((surface (cffi:foreign-funcall "cairo_image_surface_create"
                                        :int 0 :int 1 :int 1 :pointer))
         (cr (cffi:foreign-funcall "cairo_create" :pointer surface :pointer))
         (layout (cffi:foreign-funcall "pango_cairo_create_layout"
                                       :pointer cr :pointer))
         (font (device-font view scale)))
    (unwind-protect
         (progn
           (cffi:foreign-funcall "pango_layout_set_font_description"
                                 :pointer layout :pointer font :void)
           (cffi:foreign-funcall "pango_layout_set_text"
                                 :pointer layout
                                 :string "0000000000000000000000000"
                                 :int -1 :void)
           (multiple-value-bind (width height) (layout-extents layout)
             (multiple-value-bind (cell-width cell-height)
                 (device-cell (/ width 1024d0 25) (/ height 1024d0))
               (values cell-width cell-height (/ width 25d0)))))
      (cffi:foreign-funcall "pango_font_description_free"
                            :pointer font :void)
      (cffi:foreign-funcall "g_object_unref" :pointer layout :void)
      (cffi:foreign-funcall "cairo_destroy" :pointer cr :void)
      (cffi:foreign-funcall "cairo_surface_destroy" :pointer surface :void))))

(defun update-metrics (view)
  "Make the metrics of VIEW what the scale and the font are now, and return
them, as a list of the scale, the font, the width and the height of a cell,
the margin in device pixels, or NIL when the area has no surface yet. When
they changed, the size is worked out again."
  (let ((scale (surface-scale view)))
    (when scale
      (let ((font (font-text view))
            (old (cv-metrics view)))
        (if (and old (= scale (first old)) (string= font (second old)))
            old
            (multiple-value-bind (width height) (measure view scale)
              (setf (cv-metrics view)
                    (list scale font width height
                          (round (* +margin+ scale))))
              (schedule-fit view)
              (cv-metrics view)))))))


;;; What is in view

(defun report (condition)
  "Put the problem CONDITION in the messages."
  (log-message (the-messages-buffer)
               (format nil "terminal view: ~A" condition)))

(defun total-lines (view)
  "Return how many lines the last frame of VIEW says there are."
  (cell-frame-total (cv-cell-frame view)))

(defun choose-top (view total dropped)
  "Return the line to show first, for TOTAL lines when DROPPED were dropped
from the start, and keep it in VIEW. A view that is not at the end stays on
the lines it showed, which have moved up by the lines that were dropped."
  (let ((rows (first (cv-size view)))
        (gone (- dropped (cv-dropped view))))
    (when (plusp gone)
      (setf (cv-top view) (max 0 (- (cv-top view) gone)))
      (let ((selection (cv-selection view)))
        (when selection
          (setf (selection-anchor-line selection)
                (max 0 (- (selection-anchor-line selection) gone))
                (selection-head-line selection)
                (max 0 (- (selection-head-line selection) gone))))))
    (setf (cv-dropped view) dropped
          (cv-top view)
          (if (cv-follow view)
              (bottom-top total rows)
              (clamp-top (cv-top view) total rows)))))

(defun sync-scrollbar (view)
  "Set the scroll bar of VIEW to the lines there are, and the ones in view."
  (let ((rows (first (cv-size view)))
        (frame (cv-cell-frame view)))
    (setf (cv-syncing view) t)
    (unwind-protect
         (gir:invoke ((cv-adjustment view) 'configure)
                     (float (cell-frame-first frame) 1d0) 0d0
                     (float (max (cell-frame-total frame) rows) 1d0)
                     1d0 (float (max 1 (1- rows)) 1d0) (float rows 1d0))
      (setf (cv-syncing view) nil))))

(defun cell-view-refresh (view)
  "Fetch the lines that are in view again and have them drawn. It is for the
thread of the window, and has no effect before the size is known."
  (when (cv-size view)
    (destructuring-bind (rows cols) (cv-size view)
      (declare (ignore cols))
      (multiple-value-bind (total dropped lines cursor first)
          (funcall (cv-fetch view)
                   (lambda (total dropped) (choose-top view total dropped))
                   rows)
        (declare (ignore dropped))
        (setf (cv-cell-frame view) (make-cell-frame :total total :first first
                                          :lines lines :cursor cursor))
        (sync-scrollbar view)
        (widget-queue-draw (cv-area view))))))

(defun cell-view-size (view)
  "Return the rows and the cells of a row that VIEW has room for, or NIL
before it is known."
  (values-list (cv-size view)))

(defun cell-view-focused-p (view)
  "True while VIEW has the focus."
  (cv-focused view))

(defun cell-view-follow (view)
  "Show the end of the lines again, and keep showing it as they grow."
  (setf (cv-follow view) t)
  (cell-view-refresh view))

(defun fit-view (view)
  "Work out how many rows of how many cells the area of VIEW has room for,
and tell ON-RESIZE of a size that changed, then show the lines again."
  (let ((metrics (update-metrics view)))
    (when metrics
      (destructuring-bind (scale font width height margin) metrics
        (declare (ignore font))
        (let* ((area (cv-area view))
               (area-width (floor (* scale (gtk:widget-width area))))
               (area-height (floor (* scale (gtk:widget-height area)))))
          (when (and (plusp area-width) (plusp area-height))
            (multiple-value-bind (rows cols)
                (grid-fit area-width area-height width height
                          :margin margin)
              (unless (equal (cv-size view) (list rows cols))
                (setf (cv-size view) (list rows cols)
                      (cv-selection view) nil)
                (when (cv-on-resize view)
                  (funcall (cv-on-resize view) rows cols))
                (cell-view-refresh view)))))))))

(defun schedule-fit (view)
  "Have FIT-VIEW called once the window is done laying out, and before it
draws, once for however many times this is asked before."
  (unless (cv-fitting view)
    (setf (cv-fitting view) t)
    (glib:idle-add
     (lambda ()
       (setf (cv-fitting view) nil)
       (handler-case (fit-view view)
         (error (condition) (report condition)))
       nil)
     +before-redraw+)))


;;; Drawing

(defmacro with-rgba ((cr red green blue &optional (alpha 1d0)) &body body)
  "Set the color that CR draws with to RED, GREEN, BLUE and ALPHA, and do
BODY."
  `(progn (cffi:foreign-funcall "cairo_set_source_rgba" :pointer ,cr
                                :double ,red :double ,green :double ,blue
                                :double ,alpha :void)
          ,@body))

(defun fill-rectangle (cr x y width height)
  "Fill the rectangle at X, Y, WIDTH by HEIGHT with the color of CR."
  (cffi:foreign-funcall "cairo_rectangle" :pointer cr :double (float x 1d0)
                        :double (float y 1d0) :double (float width 1d0)
                        :double (float height 1d0) :void)
  (cffi:foreign-funcall "cairo_fill" :pointer cr :void))

(defun widget-color (view)
  "Return the red, green and blue of the text color of the area of VIEW."
  (cffi:with-foreign-object (rgba :float 4)
    (cffi:foreign-funcall "gtk_widget_get_color"
                          :pointer (widget-pointer view) :pointer rgba :void)
    (list (float (cffi:mem-aref rgba :float 0) 1d0)
          (float (cffi:mem-aref rgba :float 1) 1d0)
          (float (cffi:mem-aref rgba :float 2) 1d0))))

(defun color-of (view name)
  "Return the red, green and blue of the Nord color NAME."
  (parse-color view (nord-color name)))

(defun style-attributes (spacing look)
  "Return a new list of the attributes of a layout that has the LOOK of a
cell, and the letter spacing SPACING, in units of Pango, or none when it is
NIL. It is for the caller to unreference."
  (let ((attributes (cffi:foreign-funcall "pango_attr_list_new" :pointer)))
    (flet ((add (attribute)
             (cffi:foreign-funcall "pango_attr_list_insert"
                                   :pointer attributes :pointer attribute
                                   :void)))
      (when spacing
        (add (cffi:foreign-funcall "pango_attr_letter_spacing_new"
                                   :int spacing :pointer)))
      (when (getf look :bold)
        (add (cffi:foreign-funcall "pango_attr_weight_new" :int 700
                                   :pointer)))
      (when (getf look :italic)
        (add (cffi:foreign-funcall "pango_attr_style_new" :int 2 :pointer)))
      (when (getf look :underline)
        (add (cffi:foreign-funcall "pango_attr_underline_new" :int 1
                                   :pointer)))
      (when (getf look :strike)
        (add (cffi:foreign-funcall "pango_attr_strikethrough_new" :int 1
                                   :pointer))))
    attributes))

(defun show-text (cr layout text x y spacing look)
  "Draw TEXT with its first cell at X, Y, in the color of CR, as a layout
with LOOK and the letter spacing SPACING, or none when it is NIL."
  (let ((attributes (style-attributes spacing look)))
    (cffi:foreign-funcall "pango_layout_set_attributes" :pointer layout
                          :pointer attributes :void)
    (cffi:foreign-funcall "pango_layout_set_text" :pointer layout
                          :string text :int -1 :void)
    (cffi:foreign-funcall "cairo_move_to" :pointer cr :double (float x 1d0)
                          :double (float y 1d0) :void)
    (cffi:foreign-funcall "pango_cairo_show_layout" :pointer cr
                          :pointer layout :void)
    (cffi:foreign-funcall "pango_attr_list_unref" :pointer attributes
                          :void)))

(defun wide-cell-p (chars column)
  "True when the character at COLUMN of CHARS is a wide one, which the
cell after it belongs to."
  (and (< (1+ column) (length chars))
       (char= (char chars (1+ column)) (code-char 0))
       (char/= (char chars column) (code-char 0))))

(defun draw-backgrounds (view cr chars attrs y x0 cell-width cell-height)
  "Fill the cells of one row, at Y, that have a color behind them."
  (let ((column 0)
        (count (length chars)))
    (loop :while (< column count)
          :do (let* ((look (attr-look view (aref attrs column)))
                     (color (getf look :background))
                     (end (1+ column)))
                (loop :while (and (< end count)
                                  (eql (aref attrs end) (aref attrs column)))
                      :do (incf end))
                (when color
                  (with-rgba (cr (first color) (second color) (third color))
                    (fill-rectangle cr (+ x0 (* column cell-width)) y
                                    (* (- end column) cell-width)
                                    cell-height)))
                (setf column end)))))

(defun draw-selection (view cr line cols y x0 cell-width cell-height)
  "Cover the cells of the row for LINE, at Y, that are selected."
  (let ((selection (cv-selection view)))
    (when selection
      (multiple-value-bind (start end) (selection-row-span selection line
                                                           cols)
        (when start
          (let ((color (color-of view :nord10)))
            (with-rgba (cr (first color) (second color) (third color) 0.5d0)
              (fill-rectangle cr (+ x0 (* start cell-width)) y
                              (* (- end start) cell-width)
                              cell-height))))))))

(defun draw-text-row (view cr layout chars attrs y x0 cell-width spacing
                      default)
  "Draw the characters of one row, at Y, in runs of one attribute that are
spaced to the cells, and the wide characters each by themselves."
  (let ((count (length chars))
        (column 0))
    (flet ((run (start end attr)
             (let* ((look (attr-look view attr))
                    (text (subseq chars start end)))
               (unless (and (every (lambda (char) (char= char #\Space))
                                   text)
                            (not (getf look :underline))
                            (not (getf look :strike)))
                 (let ((color (or (getf look :foreground) default)))
                   (with-rgba (cr (first color) (second color)
                                  (third color)
                                  (if (getf look :dim) 0.6d0 1d0))
                     (show-text cr layout text (+ x0 (* start cell-width))
                                y spacing look)))))))
      (loop :while (< column count)
            :do (let ((char (char chars column)))
                  (cond
                    ((char= char (code-char 0))
                     (incf column))
                    ((wide-cell-p chars column)
                     (let* ((look (attr-look view (aref attrs column)))
                            (color (or (getf look :foreground) default)))
                       (with-rgba (cr (first color) (second color)
                                      (third color))
                         (show-text cr layout (string char)
                                    (+ x0 (* column cell-width)) y nil
                                    look)))
                     (incf column 2))
                    (t
                     (let ((end (1+ column)))
                       (loop :while (and (< end count)
                                         (eql (aref attrs end)
                                              (aref attrs column))
                                         (char/= (char chars end)
                                                 (code-char 0))
                                         (not (wide-cell-p chars end)))
                             :do (incf end))
                       (run column end (aref attrs column))
                       (setf column end)))))))))

(defun draw-cursor (view cr layout cursor frame cols x0 cell-width
                    cell-height spacing)
  "Draw the cursor, which is at CURSOR, a line and a cell, if it is in
FRAME: filled with the character of its cell over it while VIEW has the
focus, and as an outline while it does not."
  (let* ((row (- (car cursor) (cell-frame-first frame)))
         (column (cdr cursor))
         (entry (and (<= 0 row) (nth row (cell-frame-lines frame)))))
    (when (and entry (< -1 column cols))
      (let* ((chars (car entry))
             (wide (and (< column (length chars))
                        (wide-cell-p chars column)))
             (width (* cell-width (if wide 2 1)))
             (x (+ x0 (* column cell-width)))
             (y (* row cell-height))
             (color (color-of view :nord4)))
        (if (cv-focused view)
            (let ((ink (color-of view :nord0))
                  (char (if (< column (length chars))
                            (char chars column)
                            #\Space)))
              (with-rgba (cr (first color) (second color) (third color))
                (fill-rectangle cr x y width cell-height))
              (when (and (char/= char #\Space) (char/= char (code-char 0)))
                (with-rgba (cr (first ink) (second ink) (third ink))
                  (show-text cr layout (string char) x y
                             (if wide nil spacing) nil))))
            (with-rgba (cr (first color) (second color) (third color))
              (cffi:foreign-funcall "cairo_set_line_width" :pointer cr
                                    :double 1d0 :void)
              (cffi:foreign-funcall "cairo_rectangle" :pointer cr
                                    :double (+ x 0.5d0) :double (+ y 0.5d0)
                                    :double (- width 1d0)
                                    :double (- cell-height 1d0) :void)
              (cffi:foreign-funcall "cairo_stroke" :pointer cr :void)))))))

(defun draw-view (view cr)
  "Draw the frame of VIEW on CR, in the pixels of the device."
  (let ((metrics (update-metrics view)))
    (when (and metrics (cv-size view))
      (destructuring-bind (scale font cell-width cell-height margin)
          metrics
        (declare (ignore font))
        (let* ((frame (cv-cell-frame view))
               (cols (second (cv-size view)))
               (default (widget-color view))
               (layout (cffi:foreign-funcall "pango_cairo_create_layout"
                                             :pointer cr :pointer))
               (description (device-font view scale)))
          (unwind-protect
               (progn
                 (cffi:foreign-funcall "pango_layout_set_font_description"
                                       :pointer layout
                                       :pointer description :void)
                 (cffi:foreign-funcall "pango_layout_set_text"
                                       :pointer layout
                                       :string
                                       "0000000000000000000000000"
                                       :int -1 :void)
                 (let ((spacing (- (* cell-width 1024)
                                   (round (layout-extents layout) 25))))
                   (loop :for (chars . attrs) :in (cell-frame-lines frame)
                         :for row :from 0
                         :for line := (+ (cell-frame-first frame) row)
                         :for y := (* row cell-height)
                         :do (draw-backgrounds view cr chars attrs y margin
                                               cell-width cell-height)
                             (draw-selection view cr line cols y margin
                                             cell-width cell-height)
                             (draw-text-row view cr layout chars attrs y
                                            margin cell-width spacing
                                            default))
                   (when (cell-frame-cursor frame)
                     (draw-cursor view cr layout (cell-frame-cursor frame)
                                  frame cols margin cell-width cell-height
                                  spacing))))
            (cffi:foreign-funcall "pango_font_description_free"
                                  :pointer description :void)
            (cffi:foreign-funcall "g_object_unref" :pointer layout
                                  :void)))))))

(cffi:defcallback %draw :void ((area :pointer) (cr :pointer) (width :int)
                               (height :int) (data :pointer))
  (declare (ignore area width height))
  (let ((view (gethash (cffi:pointer-address data) *views*)))
    (when view
      (handler-case
          (progn
            (cffi:foreign-funcall "cairo_save" :pointer cr :void)
            (let ((scale (or (surface-scale view) 1d0)))
              (cffi:foreign-funcall "cairo_scale" :pointer cr
                                    :double (/ 1d0 scale)
                                    :double (/ 1d0 scale) :void))
            (unwind-protect (draw-view view cr)
              (cffi:foreign-funcall "cairo_restore" :pointer cr :void)))
        (error (condition) (report condition))))))


;;; Scrolling

(defun scroll-lines (view delta)
  "Scroll VIEW by DELTA lines, later ones when it is positive, and follow the
end again when that is where it gets to."
  (let ((rows (first (cv-size view)))
        (total (total-lines view)))
    (when rows
      (let ((top (scrolled-top (cv-top view) delta total rows)))
        (setf (cv-top view) top
              (cv-follow view) (>= top (bottom-top total rows)))
        (cell-view-refresh view)))))

(defconstant +scrollbar-rest+ 1500
  "How many milliseconds the scroll bar is seen after the last move of the
pointer in the view, or turn of the wheel.")

(defun show-scrollbar (view shown)
  "Show the scroll bar of VIEW when SHOWN is true, else hide it. It is made
clear, not taken away, so that it still feels the pointer that comes over
it. The style fades it."
  (if shown
      (widget-add-css-class (cv-scrollbar view) "shown")
      (widget-remove-css-class (cv-scrollbar view) "shown")))

(defun elapsed-milliseconds (since)
  "Return how many milliseconds have passed since SINCE, a time of
GET-INTERNAL-REAL-TIME."
  (floor (* 1000 (- (get-internal-real-time) since))
         internal-time-units-per-second))

(defun hide-scrollbar-later (view)
  "Hide the scroll bar of VIEW once it has been at rest for
+SCROLLBAR-REST+ milliseconds, unless the pointer is over the bar by then.
One timer waits at a time, and waits on if there was a sign of life."
  (unless (cv-reveal view)
    (setf (cv-reveal view) t)
    (labels ((wait (milliseconds)
               (glib:timeout-add
                milliseconds
                (lambda ()
                  (let ((left (- +scrollbar-rest+
                                 (elapsed-milliseconds (cv-seen view)))))
                    (cond ((cv-hover view)
                           (setf (cv-reveal view) nil))
                          ((plusp left)
                           (wait left))
                          (t
                           (setf (cv-reveal view) nil)
                           (show-scrollbar view nil))))
                  nil))))
      (wait +scrollbar-rest+))))

(defun reveal-scrollbar (view)
  "Show the scroll bar of VIEW for a moment, as an overlay scroll bar is
when the pointer moves in its view or the wheel is turned, and let it fade
when nothing more happens."
  (setf (cv-seen view) (get-internal-real-time))
  (show-scrollbar view t)
  (hide-scrollbar-later view))

(defun connect-hover (view widget)
  "Keep the scroll bar of VIEW in full while the pointer is over WIDGET,
which is the bar itself, and let it fade after the pointer leaves it. The
bar is a thin one, as an overlay scroll bar is, that the style class
hovering widens, which a scrolled window sets itself and this sets here."
  (let ((motion (make-event-controller-motion)))
    (connect motion "enter"
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (setf (cv-hover view) t)
               (widget-add-css-class widget "hovering")
               (show-scrollbar view t)))
    (connect motion "leave"
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (setf (cv-hover view) nil)
               (widget-remove-css-class widget "hovering")
               (reveal-scrollbar view)))
    (widget-add-controller widget motion)))

(defun connect-reveal (view widget)
  "Show the scroll bar of VIEW whenever the pointer enters or moves over
WIDGET, which is the whole view."
  (let ((motion (make-event-controller-motion)))
    (flet ((moved (&rest arguments)
             (declare (ignore arguments))
             (reveal-scrollbar view)))
      (connect motion "enter" #'moved)
      (connect motion "motion" #'moved))
    (widget-add-controller widget motion)))

(defun connect-wheel (view)
  "Scroll VIEW by lines with the wheel, as many as the wheel turns."
  (let ((wheel (gir:invoke ((gir:require-namespace "Gtk" "4.0")
                            "EventControllerScroll" 'new)
                           1)))
    (connect wheel "scroll"
             (lambda (controller dx dy)
               (declare (ignore controller dx))
               (incf (cv-wheel view) (* dy +wheel-lines+))
               (let ((lines (truncate (cv-wheel view))))
                 (unless (zerop lines)
                   (decf (cv-wheel view) lines)
                   (scroll-lines view lines)
                   (reveal-scrollbar view)))
               t))
    (widget-add-controller (cv-area view) wheel)))

(defun connect-scrollbar (view)
  "Show the line that the scroll bar of VIEW is set to at the top."
  (connect (cv-adjustment view) "value-changed"
           (lambda (adjustment)
             (unless (cv-syncing view)
               (let ((rows (first (cv-size view)))
                     (total (total-lines view)))
                 (when rows
                   (let ((top (clamp-top (round (gtk:adjustment-value
                                                 adjustment))
                                         total rows)))
                     (setf (cv-top view) top
                           (cv-follow view)
                           (>= top (bottom-top total rows)))
                     (cell-view-refresh view))))))))


;;; Selecting

(defun cell-under (view x y)
  "Return the line, the cell and whether the point is in its right half, for
the point X, Y of the area of VIEW, in the pixels of the interface."
  (let ((metrics (cv-metrics view))
        (frame (cv-cell-frame view)))
    (when (and metrics (cv-size view))
      (destructuring-bind (scale font width height margin) metrics
        (declare (ignore font))
        (cell-at (* x scale) (* y scale) width height (cell-frame-first frame)
                 (cell-frame-total frame) (second (cv-size view))
                 :margin margin)))))

(defun caret-under (view x y)
  "Return the line and the cell of the caret that is nearest to the point
X, Y: the cell, or the one after it when the point is in its right half."
  (multiple-value-bind (line column right) (cell-under view x y)
    (when line
      (values line (if right (1+ column) column)))))

(defun set-primary (view)
  "Put what is selected in VIEW on the primary clipboard."
  (let ((text (cell-view-selected-text view)))
    (when (and text (plusp (length text)))
      (let ((clipboard (cffi:foreign-funcall
                        "gtk_widget_get_primary_clipboard"
                        :pointer (widget-pointer view) :pointer)))
        (cffi:foreign-funcall "gdk_clipboard_set_text" :pointer clipboard
                              :string text :void)))))

(defun begin-selection (view presses x y)
  "Begin a selection of VIEW at the point X, Y: at a caret for a press, the
word under it for two, and the line for three."
  (multiple-value-bind (line column) (caret-under view x y)
    (when line
      (let ((cols (second (cv-size view))))
        (setf (cv-anchor view) (list line column)
              (cv-selection view) (make-selection line column))
        (case presses
          (2 (multiple-value-bind (start end)
                 (and (cv-words view)
                      (funcall (cv-words view) line
                               (min column (1- cols))))
               (when start
                 (setf (cv-selection view) (make-selection line start)
                       (selection-head-col (cv-selection view)) end))))
          (3 (setf (cv-selection view) (make-selection line 0)
                   (selection-head-col (cv-selection view)) cols)))
        (when (and (= presses 1) (cv-on-click view))
          (funcall (cv-on-click view) line column))
        (widget-queue-draw (cv-area view))))))

(defun extend-selection (view x y)
  "Move the end of the selection of VIEW to the caret nearest to X, Y."
  (let ((selection (cv-selection view))
        (anchor (cv-anchor view)))
    (when (and selection anchor)
      (multiple-value-bind (line column) (caret-under view x y)
        (when line
          (setf (selection-anchor-line selection) (first anchor)
                (selection-anchor-col selection) (second anchor)
                (selection-head-line selection) line
                (selection-head-col selection) column)
          (widget-queue-draw (cv-area view)))))))

(defun connect-mouse (view)
  "Select with the mouse in VIEW, and take the focus when it is pressed."
  (let ((click (make-gesture-click))
        (drag (make-gesture-drag)))
    (setf (gir:property click "button") 1
          (gir:property drag "button") 1)
    (connect click "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture))
               (widget-grab-focus (cv-area view))
               (begin-selection view presses x y)))
    (connect drag "drag-begin"
             (lambda (gesture x y)
               (declare (ignore gesture))
               (setf (cv-drag view) (list x y))))
    (connect drag "drag-update"
             (lambda (gesture dx dy)
               (declare (ignore gesture))
               (when (cv-drag view)
                 (let ((x (+ (first (cv-drag view)) dx))
                       (y (+ (second (cv-drag view)) dy))
                       (height (gtk:widget-height (cv-area view))))
                   (cond ((< y 0) (scroll-lines view -1))
                         ((> y height) (scroll-lines view 1)))
                   (extend-selection view x y)))))
    (connect drag "drag-end"
             (lambda (gesture dx dy)
               (declare (ignore gesture dx dy))
               (setf (cv-drag view) nil)
               (when (and (cv-selection view)
                          (selection-empty-p (cv-selection view)))
                 (setf (cv-selection view) nil))
               (set-primary view)))
    (widget-add-controller (cv-area view) click)
    (widget-add-controller (cv-area view) drag)))

(defun cell-view-has-selection-p (view)
  "True when some cells of VIEW are selected."
  (and (cv-selection view)
       (not (selection-empty-p (cv-selection view)))))

(defun cell-view-selected-text (view)
  "Return the text of the cells that are selected in VIEW, or NIL."
  (when (and (cell-view-has-selection-p view) (cv-text view))
    (multiple-value-bind (line column to-line to-column)
        (selection-bounds (cv-selection view))
      (funcall (cv-text view) line column to-line to-column))))

(defun cell-view-selection (view)
  "Return the line and the cell where the selection of VIEW begins, and the
line and the cell after its last, or NIL when nothing is selected."
  (when (cell-view-has-selection-p view)
    (selection-bounds (cv-selection view))))

(defun cell-view-select (view line column to-line to-column)
  "Select the cells of VIEW from the cell COLUMN of LINE to the one before
the cell TO-COLUMN of TO-LINE, in either order."
  (let ((selection (make-selection line column)))
    (setf (selection-head-line selection) to-line
          (selection-head-col selection) to-column
          (cv-selection view) selection)
    (widget-queue-draw (cv-area view))))

(defun cell-view-scroll (view delta)
  "Scroll VIEW by DELTA lines, later ones when it is positive."
  (scroll-lines view delta))

(defun cell-view-clear-selection (view)
  "Select nothing in VIEW."
  (when (cv-selection view)
    (setf (cv-selection view) nil)
    (widget-queue-draw (cv-area view))))


;;; The clipboard

(defun cell-view-copy (view &optional (text (cell-view-selected-text view)))
  "Put TEXT, by default what is selected in VIEW, on the clipboard."
  (when (and text (plusp (length text)))
    (cffi:foreign-funcall "gdk_clipboard_set_text"
                          :pointer (cffi:foreign-funcall
                                    "gtk_widget_get_clipboard"
                                    :pointer (widget-pointer view) :pointer)
                          :string text :void)))

(defvar *reads* (make-hash-table)
  "The functions that wait for the clipboard, by the number they were asked
with.")

(defvar *read-count* 0
  "How many times the clipboard was asked for text.")

(cffi:defcallback %read-done :void ((source :pointer) (result :pointer)
                                    (data :pointer))
  (let* ((id (cffi:pointer-address data))
         (function (gethash id *reads*))
         (text nil))
    (remhash id *reads*)
    (cffi:with-foreign-object (error :pointer)
      (setf (cffi:mem-ref error :pointer) (cffi:null-pointer))
      (let ((pointer (cffi:foreign-funcall "gdk_clipboard_read_text_finish"
                                           :pointer source :pointer result
                                           :pointer error :pointer)))
        (unless (cffi:null-pointer-p pointer)
          (setf text (cffi:foreign-string-to-lisp pointer))
          (cffi:foreign-funcall "g_free" :pointer pointer :void))
        (unless (cffi:null-pointer-p (cffi:mem-ref error :pointer))
          (cffi:foreign-funcall "g_error_free"
                                :pointer (cffi:mem-ref error :pointer)
                                :void))))
    (when function
      (handler-case (funcall function text)
        (error (condition) (report condition))))))

(defun cell-view-read-clipboard (view function)
  "Ask for the text on the clipboard, and call FUNCTION with it once it is
given, with NIL when there is none."
  (let ((id (incf *read-count*)))
    (setf (gethash id *reads*) function)
    (cffi:foreign-funcall "gdk_clipboard_read_text_async"
                          :pointer (cffi:foreign-funcall
                                    "gtk_widget_get_clipboard"
                                    :pointer (widget-pointer view) :pointer)
                          :pointer (cffi:null-pointer)
                          :pointer (cffi:callback %read-done)
                          :pointer (cffi:make-pointer id)
                          :void)))


;;; Making one

(defun make-cell-view (&key fetch style text words on-resize on-click)
  "Return a view of cells. FETCH is called with a function of the number of
lines and the number of lines dropped, which gives the first line to show,
and the rows in view, and gives the number of lines, the number dropped, the
lines in view as a list of conses of the characters and the attributes of
each, copies, the cursor as a cons of a line and a cell or NIL, and the first
line. STYLE gives the colors and the flags of an attribute, as
ATTR-STYLE does. TEXT is called with the line and the cell where a selection
begins and ends and returns its text, WORDS with a line and a cell and
returns where the word there begins and ends, ON-RESIZE is called with the
rows and the cells of a row each time they change, and ON-CLICK with the line
and the cell of a press of the mouse."
  (let* ((area (make-drawing-area))
         (adjustment (make-adjustment :value 0d0 :lower 0d0 :upper 1d0
                                      :step-increment 1d0
                                      :page-increment 10d0 :page-size 1d0))
         (scrollbar (make-scrollbar :orientation +orientation-vertical+
                                    :adjustment adjustment))
         (box (make-overlay))
         (view (make-cell-view-struct :area area :widget box
                                      :scrollbar scrollbar
                                      :adjustment adjustment :fetch fetch
                                      :style style :text text :words words
                                      :on-resize on-resize
                                      :on-click on-click
                                      :id (incf *view-count*))))
    (setf (gethash (cv-id view) *views*) view
          (widget-hexpand-p area) t
          (widget-vexpand-p area) t
          (widget-hexpand-p box) t
          (widget-vexpand-p box) t
          (gtk:widget-focusable-p area) t)
    (widget-add-css-class area "monospace")
    (widget-add-css-class area "dock-text")
    (widget-add-css-class box "dock-page")
    (cffi:foreign-funcall "gtk_widget_set_cursor_from_name"
                          :pointer (gir::this-of area) :string "text" :void)
    (cffi:foreign-funcall "gtk_drawing_area_set_draw_func"
                          :pointer (gir::this-of area)
                          :pointer (cffi:callback %draw)
                          :pointer (cffi:make-pointer (cv-id view))
                          :pointer (cffi:null-pointer)
                          :void)
    (setf (overlay-child box) area
          (widget-halign scrollbar) +align-end+)
    (widget-add-css-class scrollbar "cell-bar")
    (widget-add-css-class scrollbar "overlay-indicator")
    (overlay-add-overlay box scrollbar)
    (connect-hover view scrollbar)
    (connect-reveal view area)
    (connect area "resize"
             (lambda (area width height)
               (declare (ignore area width height))
               (schedule-fit view)))
    (connect area "destroy"
             (lambda (area)
               (declare (ignore area))
               (remhash (cv-id view) *views*)))
    (let ((focus (make-event-controller-focus)))
      (connect focus "enter"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf (cv-focused view) t)
                 (widget-queue-draw area)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf (cv-focused view) nil)
                 (widget-queue-draw area)))
      (widget-add-controller area focus))
    (connect-wheel view)
    (connect-scrollbar view)
    (connect-mouse view)
    view))
