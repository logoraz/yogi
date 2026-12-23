(defpackage :yogi/ui/gtk/pdf-viewer
  (:use :cl)
  (:import-from :gtk
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:connect
                #:make-gesture-drag
                #:make-scrolled-window
                #:scrolled-window-child
                #:scrolled-window-policy
                #:stack-add-named
                #:widget-add-controller
                #:widget-grab-focus)
  (:import-from :yogi/library/canvas
                #:image-data
                #:image-height
                #:image-width)
  (:import-from :yogi/library/pdf-content
                #:render-page)
  (:import-from :yogi/library/pdf-page
                #:page-size)
  (:import-from :yogi/library/raster
                #:make-raster-canvas
                #:raster-canvas-image)
  (:import-from :yogi/core/pdf-viewer
                #:pdf-buffer
                #:pdf-buffer-current
                #:pdf-buffer-error
                #:pdf-buffer-fit
                #:pdf-buffer-match-rects
                #:pdf-buffer-page
                #:pdf-buffer-page-count
                #:pdf-buffer-place-at
                #:pdf-buffer-select
                #:pdf-buffer-select-line
                #:pdf-buffer-select-word
                #:pdf-buffer-selection-rects
                #:pdf-buffer-clear-selection)
  (:import-from :yogi/core/viewer
                #:viewer-buffer-path
                #:viewer-buffer-zoom)
  (:import-from :yogi/workbench/pdf-viewer
                #:copy-pdf-text
                #:scroll-pdf
                #:show-pdf-state)
  (:import-from :yogi/workbench/viewer
                #:adjust-viewer
                #:reload-viewer)
  (:import-from :yogi/workbench/window
                #:alert-pane
                #:call-later
                #:pane-buffer
                #:pane-editors
                #:say-pane)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-entry-stack)
  (:import-from :yogi/ui/gtk/viewer
                #:make-viewer-page)
  (:export #:*pdf-zoom-limits*
           #:*pdf-pixel-limit*
           #:texture-from-rgba)
  (:documentation "The page of a PDF in a pane: the pages one under the
other in a scrolled window, each a picture the size of the page at the
zoom, which is drawn when it comes near the part that is seen, by the
raster canvas of the library, and let go of when it goes far from it.

While the zoom is NIL the pages are as wide as the pane, or one of them
fits it, as the buffer says, and the window scrolls over the pages only up
and down. Zoomed, it scrolls both ways. Control and the wheel zoom. A drag
selects text, two clicks a word and three a line, and what is found by a
search or selected is laid over the page in color before it is made a
picture. The pages are drawn one at a time between the events of the
window, the ones that are seen first."))

(in-package :yogi/ui/gtk/pdf-viewer)

;;; Code:

(defparameter *pdf-zoom-limits* '(0.1 . 4.0)
  "The least and the greatest zoom of a PDF, 1 being a point to a pixel.")

(defparameter *pdf-pixel-limit* 16000000
  "The most pixels that a page is drawn with. A page that is zoomed beyond
it is drawn smaller and the picture is made as big as it should be.")

(defparameter *zoom-step* 1.25
  "What the zoom is multiplied by for a step in.")

(defparameter *gap* 8
  "The pixels between the pages, and around them.")

(defparameter *mark-colors*
  '((:hit 255 230 0 110) (:current 255 140 0 150) (:selection 40 100 230 90))
  "The colors that marks are laid over a page with: red, green, blue and
how much of the page they cover, from 0 to 255, of each.")

(defstruct (slot (:copier nil))
  "A page of the file in the window: its INDEX from 0, its WIDTH and
HEIGHT in points, the PICTURE that shows it, where it is, from the top of
the pages, as TOP in pixels, and what has been drawn of it: the bytes of
the page as PIXELS, with their width and height in pixels, apart from the
marks."
  (index 0 :type fixnum)
  (width 1.0) (height 1.0)
  picture
  (top 0)
  (pixels nil)
  (pixel-width 0 :type fixnum)
  (pixel-height 0 :type fixnum))

(defstruct (state (:constructor make-state) (:copier nil))
  "The window of a PDF: its SCROLLER, the BOX that holds the pictures, the
SLOTS, the SCALE that the pages are shown at, the generation of the work
of drawing, GENERATION, the viewport that the layout was made for, the
last click, and the page last said."
  scroller box
  (slots (vector))
  (scale 1.0)
  (generation 0)
  (viewport nil)
  (click nil)
  (said nil)
  (view nil))

(defvar *states* (make-hash-table :test 'eq :weakness :key)
  "The state of each scrolled window made for a PDF buffer.")

(defun gtk-namespace ()
  "Return the Gtk namespace of gir."
  (gir:require-namespace "Gtk" "4.0"))

(defun gdk-namespace ()
  "Return the Gdk namespace of gir."
  (gir:require-namespace "Gdk" "4.0"))

;;; Pictures

(defun texture-from-rgba (data width height)
  "Return a Gdk texture of the picture of WIDTH by HEIGHT pixels that DATA,
a simple array of bytes, four to a pixel, red, green, blue and alpha, has.
The bytes are copied."
  (let ((glib (gir:require-namespace "GLib")))
    (sb-sys:with-pinned-objects (data)
      (let* ((ptr (sb-alien:alien-funcall
                   (sb-alien:extern-alien
                    "g_bytes_new"
                    (function sb-sys:system-area-pointer
                              sb-sys:system-area-pointer
                              sb-alien:unsigned-long))
                   (sb-sys:vector-sap data) (length data)))
             (bytes (gir::build-struct-ptr (gir:nget glib "Bytes") ptr))
             (texture (gir:invoke ((gdk-namespace) "MemoryTexture" 'new)
                                  width height 5 bytes (* 4 width))))
        (sb-alien:alien-funcall
         (sb-alien:extern-alien "g_bytes_unref"
                                (function sb-alien:void
                                          sb-sys:system-area-pointer))
         ptr)
        texture))))

(defun blend-box (data width height box color)
  "Lay COLOR, a list of red, green, blue and cover, over the part of the
picture DATA, WIDTH by HEIGHT pixels, that BOX, a list of x0, y0, x1 and
y1 in pixels from the top left, has."
  (destructuring-bind (x0 y0 x1 y1) box
    (destructuring-bind (red green blue cover) color
      (let ((left (max 0 (floor x0))) (right (min width (ceiling x1)))
            (top (max 0 (floor y0))) (bottom (min height (ceiling y1)))
            (keep (- 255 cover)))
        (loop :for y :from top :below bottom
              :do (loop :for x :from left :below right
                        :for i := (* 4 (+ (* y width) x))
                        :do (flet ((mix (offset value)
                                     (setf (aref data (+ i offset))
                                           (floor (+ (* (aref data
                                                              (+ i offset))
                                                           keep)
                                                        (* value cover))
                                                  255))))
                              (mix 0 red) (mix 1 green) (mix 2 blue))))))))

(defun slot-boxes (buffer slot)
  "Return the marks of SLOT as a list of (KIND BOX), the box in pixels of
the picture that SLOT has drawn: the hits of the search, the current hit
and the selection."
  (let* ((index (slot-index slot))
         (scale (/ (slot-pixel-height slot) (slot-height slot)))
         (height (slot-height slot))
         (marks '()))
    (flet ((add (kind rect)
             (destructuring-bind (x0 y0 x1 y1 &rest more) rect
               (declare (ignore more))
               (push (list kind (list (* x0 scale) (* (- height y1) scale)
                                      (* x1 scale) (* (- height y0) scale)))
                     marks))))
      (dolist (rect (pdf-buffer-match-rects buffer index))
        (add (if (fifth rect) :current :hit) rect))
      (dolist (rect (pdf-buffer-selection-rects buffer index))
        (add :selection rect)))
    (nreverse marks)))

(defun show-slot (buffer slot)
  "Put the picture of SLOT, with its marks, in its widget."
  (let ((pixels (slot-pixels slot)))
    (when pixels
      (let* ((marks (slot-boxes buffer slot))
             (data (if marks (copy-seq pixels) pixels))
             (w (slot-pixel-width slot)) (h (slot-pixel-height slot)))
        (dolist (mark marks)
          (blend-box data w h (second mark)
                     (cdr (assoc (first mark) *mark-colors*))))
        (gir:invoke ((slot-picture slot) 'set-paintable)
                    (texture-from-rgba data w h))))))

(defun draw-slot (state buffer slot)
  "Draw the page of SLOT with the raster canvas, as big as the scale says
and the screen can have, and show it."
  (let* ((sf (max 1 (gir:invoke ((state-scroller state) 'get-scale-factor))))
         (wanted (* (state-scale state) sf))
         (limit (sqrt (/ *pdf-pixel-limit*
                         (max 1.0 (* (slot-width slot) (slot-height slot))))))
         (scale (min wanted limit))
         (w (max 1 (ceiling (* (slot-width slot) scale))))
         (h (max 1 (ceiling (* (slot-height slot) scale))))
         (canvas (make-raster-canvas w h)))
    (handler-case (render-page (pdf-buffer-page buffer (slot-index slot))
                               canvas :scale scale)
      (error () nil))
    (let ((image (raster-canvas-image canvas :background '(1 1 1))))
      (setf (slot-pixels slot) (image-data image)
            (slot-pixel-width slot) (image-width image)
            (slot-pixel-height slot) (image-height image)))
    (show-slot buffer slot)))

(defun release-slot (slot)
  "Let go of what has been drawn of SLOT."
  (when (slot-pixels slot)
    (setf (slot-pixels slot) nil)
    (gir:invoke ((slot-picture slot) 'set-paintable) nil)))

;;; Layout

(defun adjustment (state which)
  "Return the adjustment of the window of STATE: WHICH is :H or :V."
  (let ((scroller (state-scroller state)))
    (if (eq which :h)
        (gir:invoke (scroller 'get-hadjustment))
        (gir:invoke (scroller 'get-vadjustment)))))

(defun adjustment-values (adjustment)
  "Return the value, the page size and the upper end of ADJUSTMENT."
  (values (gir:invoke (adjustment 'get-value))
          (gir:invoke (adjustment 'get-page-size))
          (gir:invoke (adjustment 'get-upper))))

(defun viewport-size (state)
  "Return the width and the height that the window of STATE has, or a size
to go by before it has one."
  (let* ((scroller (state-scroller state))
         (w (gir:invoke (scroller 'get-width)))
         (h (gir:invoke (scroller 'get-height))))
    (values (if (plusp w) w 800) (if (plusp h) h 600))))

(defun clamp-zoom (zoom)
  "Return ZOOM, kept within *PDF-ZOOM-LIMITS*."
  (max (car *pdf-zoom-limits*) (min (cdr *pdf-zoom-limits*) zoom)))

(defun fit-scale (state buffer)
  "Return the scale at which the pages fit the window of STATE, as BUFFER
says: by the width of the widest, or all of the current one."
  (let ((slots (state-slots state)))
    (if (zerop (length slots))
        1.0
        (multiple-value-bind (vw vh) (viewport-size state)
          (let ((room-w (max 40 (- vw (* 2 *gap*))))
                (room-h (max 40 (- vh (* 2 *gap*)))))
            (clamp-zoom
             (if (eq (pdf-buffer-fit buffer) :page)
                 (let ((slot (aref slots
                                   (min (pdf-buffer-current buffer)
                                        (1- (length slots))))))
                   (min (/ room-w (slot-width slot))
                        (/ room-h (slot-height slot))))
                 (/ room-w (reduce #'max slots :key #'slot-width)))))))))

(defun set-policy (state buffer)
  "Set the scroll bars of the window of STATE: with the pages as wide as
the window, only the one at the side."
  (setf (scrolled-window-policy (state-scroller state))
        (if (viewer-buffer-zoom buffer)
            (list +policy-type-automatic+ +policy-type-automatic+)
            (list +policy-type-never+ +policy-type-automatic+))))

(defun layout (state buffer)
  "Make the pictures the size that the scale says and note where each one
is. Pages that were drawn at another size are let go of."
  (let ((scale (or (viewer-buffer-zoom buffer) (fit-scale state buffer)))
        (top *gap*))
    (unless (= scale (state-scale state))
      (loop :for slot :across (state-slots state)
            :do (release-slot slot)))
    (setf (state-scale state) scale)
    (set-policy state buffer)
    (loop :for slot :across (state-slots state)
          :for picture := (slot-picture slot)
          :do (setf (slot-top slot) top)
              (gir:invoke (picture 'set-size-request)
                          (max 1 (round (* scale (slot-width slot))))
                          (max 1 (round (* scale (slot-height slot)))))
              (incf top (+ *gap* (round (* scale (slot-height slot))))))
    (multiple-value-bind (vw vh) (viewport-size state)
      (setf (state-viewport state) (cons vw vh)))))

(defun slot-at (state y)
  "Return the slot that the height Y, in pixels from the top of the
pages, is on or the nearest to."
  (let ((slots (state-slots state)))
    (when (plusp (length slots))
      (or (find-if (lambda (slot)
                     (<= (slot-top slot) y
                         (+ (slot-top slot)
                            (* (state-scale state) (slot-height slot))
                            *gap*)))
                   slots)
          (if (< y 0) (aref slots 0) (aref slots (1- (length slots))))))))

;;; Drawing on demand

(defun wanted-slots (state)
  "Return the slots that are seen, or near enough to be drawn, those that
are seen first."
  (multiple-value-bind (value size) (adjustment-values (adjustment state :v))
    (let ((seen '()) (near '()))
      (loop :for slot :across (state-slots state)
            :for top := (slot-top slot)
            :for bottom := (+ top (* (state-scale state) (slot-height slot)))
            :do (cond ((and (< top (+ value size)) (> bottom value))
                       (push slot seen))
                      ((and (< top (+ value (* 2 size)))
                            (> bottom (- value size)))
                       (push slot near))))
      (values (nreverse seen) (nreverse near)))))

(defun pump (view state buffer generation)
  "Draw the next page that is wanted and has not been drawn, and go on
with the next between events, until there is none or the work was begun
again, which GENERATION tells."
  (when (and (eql generation (state-generation state))
             (eq buffer (pane-buffer view)))
    (multiple-value-bind (seen near) (wanted-slots state)
      (let ((slot (find-if-not #'slot-pixels (append seen near))))
        (when slot
          (handler-case (draw-slot state buffer slot)
            (error (condition)
              (setf (slot-pixels slot) nil)
              (alert-pane view (remove #\Newline
                                       (princ-to-string condition)))))
          (when (slot-pixels slot)
            (call-later view 1
                        (lambda () (pump view state buffer generation)))))))))

(defun update-visible (view state buffer)
  "Let go of the pages that are far from what is seen, and begin to draw
those that are near."
  (multiple-value-bind (seen near) (wanted-slots state)
    (let ((keep (append seen near)))
      (loop :for slot :across (state-slots state)
            :unless (member slot keep)
              :do (release-slot slot))))
  (pump view state buffer (incf (state-generation state))))

(defun scroll-to (state y)
  "Scroll the window of STATE to the height Y, in pixels from the top of
the pages, as far as it goes."
  (let ((adjustment (adjustment state :v)))
    (multiple-value-bind (value size upper) (adjustment-values adjustment)
      (declare (ignore value))
      (gir:invoke (adjustment 'set-value)
                  (float (max 0 (min y (max 0 (- upper size)))) 1d0)))))

(defun relayout (view state buffer &key keep)
  "Make the layout again, and draw what is seen. With KEEP, the share of
the pages that is in the middle of the window stays there."
  (let ((share (and keep (center-share state))))
    (layout state buffer)
    (update-visible view state buffer)
    (when share
      (call-later view 30 (lambda () (restore-share state share))))))

(defun center-share (state)
  "Return how far down the pages the middle of the window is, from 0 to 1."
  (multiple-value-bind (value size upper)
      (adjustment-values (adjustment state :v))
    (if (plusp upper) (/ (+ value (/ size 2)) upper) 0)))

(defun restore-share (state share)
  "Scroll the window of STATE to have the share SHARE of the pages in its
middle."
  (multiple-value-bind (value size upper)
      (adjustment-values (adjustment state :v))
    (declare (ignore value))
    (scroll-to state (- (* share upper) (/ size 2)))))

;;; Selection

(defun place-in (state buffer slot x y)
  "Return the place (PAGE . PLACE) of the text that the point (X, Y), in
pixels from the top left of the picture of SLOT, is at."
  (let ((scale (state-scale state)))
    (cons (slot-index slot)
          (pdf-buffer-place-at buffer (slot-index slot)
                               (/ x scale)
                               (- (slot-height slot) (/ y scale))))))

(defun place-after-drag (state buffer start x y dx dy)
  "Return the place that a drag that began at (X, Y) of the picture of
the slot START, and has gone by (DX, DY) is at, over any page."
  (let* ((scale (state-scale state))
         (absolute (+ (slot-top start) y dy))
         (slot (slot-at state absolute))
         (shift (/ (- (* scale (slot-width start))
                      (* scale (slot-width slot)))
                   2)))
    (place-in state buffer slot (+ x dx shift) (- absolute (slot-top slot)))))

(defun refresh-marks (state buffer)
  "Draw again the pages that are drawn, with the marks they have now."
  (loop :for slot :across (state-slots state)
        :do (show-slot buffer slot)))

(defun click-count (state slot place)
  "Return how many clicks in a row the click that is now at PLACE on SLOT
is, up to 3, and note it."
  (let* ((now (get-internal-real-time))
         (last (state-click state))
         (count (if (and last
                         (eq (first last) slot)
                         (< (- now (second last))
                            (* 0.45 internal-time-units-per-second))
                         (< (abs (- (cdr place) (third last))) 3))
                    (min 3 (1+ (fourth last)))
                    1)))
    (setf (state-click state) (list slot now (cdr place) count))
    count))

(defun attach-selection (view state slot)
  "Make dragging on the picture of SLOT select text of the PDF that the
pane VIEW shows, and two clicks and three select a word and a line."
  (let* ((picture (slot-picture slot))
         (drag (make-gesture-drag))
         (begin nil))
    (connect drag "drag-begin"
             (lambda (gesture x y)
               (declare (ignore gesture))
               (let ((buffer (pane-buffer view)))
                 (widget-grab-focus (state-scroller state))
                 (when (typep buffer 'pdf-buffer)
                   (let ((place (place-in state buffer slot x y)))
                     (setf begin (list x y place))
                     (pdf-buffer-clear-selection buffer)
                     (refresh-marks state buffer))))))
    (connect drag "drag-update"
             (lambda (gesture dx dy)
               (declare (ignore gesture))
               (let ((buffer (pane-buffer view)))
                 (when (and begin (typep buffer 'pdf-buffer)
                            (or (> (abs dx) 3) (> (abs dy) 3)))
                   (pdf-buffer-select
                    buffer (third begin)
                    (place-after-drag state buffer slot (first begin)
                                      (second begin) dx dy))
                   (refresh-marks state buffer)))))
    (connect drag "drag-end"
             (lambda (gesture dx dy)
               (declare (ignore gesture))
               (let ((buffer (pane-buffer view)))
                 (when (and begin (typep buffer 'pdf-buffer)
                            (<= (abs dx) 3) (<= (abs dy) 3))
                   (let* ((place (third begin))
                          (count (click-count state slot place)))
                     (case count
                       (2 (pdf-buffer-select-word buffer (car place)
                                                  (cdr place)))
                       (3 (pdf-buffer-select-line buffer (car place)
                                                  (cdr place))))
                     (refresh-marks state buffer)))
                 (setf begin nil))))
    (widget-add-controller picture drag)
    (ignore-errors
     (gir:invoke (picture 'set-cursor-from-name) "text"))))

;;; The window

(defun make-slot-for (view state buffer index)
  "Make the slot for the page INDEX of BUFFER, with its picture in the box
of STATE, or NIL when the page is not there."
  (let ((page (pdf-buffer-page buffer index)))
    (when page
      (multiple-value-bind (w h) (page-size page)
        (let* ((picture (gir:invoke ((gtk-namespace) "Picture" 'new)))
               (slot (make-slot :index index :width (float (max w 1))
                                :height (float (max h 1))
                                :picture picture)))
          (gir:invoke (picture 'set-can-shrink) t)
          (gir:invoke (picture 'set-halign) 3)
          (gir:invoke (picture 'set-valign) 1)
          (gir:invoke ((state-box state) 'append) picture)
          (attach-selection view state slot)
          slot)))))

(defun build-slots (view state buffer)
  "Make the pictures for the pages of BUFFER in the window of STATE, in
the place of those there are, and lay them out."
  (loop :for slot :across (state-slots state)
        :do (gir:invoke ((state-box state) 'remove) (slot-picture slot)))
  (setf (state-slots state) (vector))
  (let ((slots (loop :for i :below (pdf-buffer-page-count buffer)
                     :for slot := (make-slot-for view state buffer i)
                     :when slot :collect slot)))
    (setf (state-slots state) (coerce slots 'vector))
    (when (zerop (length slots))
      (alert-pane view (or (pdf-buffer-error buffer)
                           "The file has no pages")))
    (layout state buffer)
    (update-visible view state buffer)))

(defun state-of (view)
  "Return the state of the PDF that the pane VIEW shows, or NIL."
  (let ((editor (gethash (pane-buffer view) (pane-editors view))))
    (and editor (values (gethash editor *states*)))))

(defun pdf-shown-p (view)
  "True when the pane VIEW shows a PDF."
  (and (typep (pane-buffer view) 'pdf-buffer) (state-of view) t))

(defun current-from-scroll (view state buffer)
  "Make the page at the top of the window the current page of BUFFER, and
say which it is once the window has been still for a moment."
  (let ((slot (slot-at state (+ (adjustment-value state)
                                (/ (viewport-height state) 3)))))
    (when slot
      (setf (pdf-buffer-current buffer) (slot-index slot))
      (call-later view 400
                  (lambda ()
                    (when (and (eq buffer (pane-buffer view))
                               (not (eql (state-said state)
                                         (pdf-buffer-current buffer))))
                      (setf (state-said state) (pdf-buffer-current buffer))
                      (say-pane view
                                (format nil "Page ~D of ~D"
                                        (1+ (pdf-buffer-current buffer))
                                        (pdf-buffer-page-count
                                         buffer)))))))))

(defun adjustment-value (state)
  "Return how far down the window of STATE is scrolled."
  (values (adjustment-values (adjustment state :v))))

(defun viewport-height (state)
  "Return the height of the window of STATE."
  (nth-value 1 (adjustment-values (adjustment state :v))))

(defun watch-window (view state buffer)
  "Draw and let go of pages as the window of STATE scrolls, and lay the
pages out again when its size changes."
  (let ((v (adjustment state :v)))
    (connect v "value-changed"
             (lambda (adjustment)
               (declare (ignore adjustment))
               (when (eq buffer (pane-buffer view))
                 (update-visible view state buffer)
                 (current-from-scroll view state buffer))))
    (flet ((resized (adjustment)
             (declare (ignore adjustment))
             (when (eq buffer (pane-buffer view))
               (multiple-value-bind (vw vh) (viewport-size state)
                 (unless (equal (state-viewport state) (cons vw vh))
                   (call-later view 1
                               (lambda ()
                                 (relayout view state buffer))))))))
      (connect v "changed" #'resized)
      (connect (adjustment state :h) "changed" #'resized))))

(defun zoom-pdf (view state factor)
  "Zoom the PDF of the pane VIEW by FACTOR, from the scale it is at, and
keep the middle of what is seen."
  (let ((buffer (pane-buffer view)))
    (setf (viewer-buffer-zoom buffer)
          (clamp-zoom (* factor (state-scale state))))
    (relayout view state buffer :keep t)))

(defun attach-wheel (view state)
  "Make Control and the wheel zoom the PDF in the pane VIEW."
  (let ((wheel (gir:invoke ((gtk-namespace) "EventControllerScroll" 'new)
                           1)))
    (connect wheel "scroll"
             (lambda (controller dx dy)
               (declare (ignore dx))
               (let ((mask (gir:invoke
                            (controller 'get-current-event-state))))
                 (when (if (integerp mask)
                           (logtest mask 4)
                           (member :control-mask mask))
                   (zoom-pdf view state (if (minusp dy)
                                            *zoom-step*
                                            (/ *zoom-step*)))
                   t))))
    (widget-add-controller (state-scroller state) wheel)))

(defmethod make-viewer-page (view (buffer pdf-buffer) name)
  (let* ((scroller (make-scrolled-window))
         (box (gir:invoke ((gtk-namespace) "Box" 'new) 1 *gap*))
         (state (make-state :scroller scroller :box box :view view)))
    (gir:invoke (box 'set-margin-top) *gap*)
    (gir:invoke (box 'set-margin-bottom) *gap*)
    (gir:invoke (box 'set-margin-start) *gap*)
    (gir:invoke (box 'set-margin-end) *gap*)
    (gir:invoke (box 'set-halign) 3)
    (setf (scrolled-window-child scroller) box
          (gethash scroller *states*) state)
    (gir:invoke (scroller 'set-focusable) t)
    (gir:invoke (scroller 'set-hexpand) t)
    (gir:invoke (scroller 'set-vexpand) t)
    (attach-wheel view state)
    (stack-add-named (browser-view-entry-stack view) scroller name)
    (watch-window view state buffer)
    (handler-case (build-slots view state buffer)
      (error (condition)
        (alert-pane view (format nil "~A: ~A" (viewer-buffer-path buffer)
                                 (remove #\Newline
                                         (princ-to-string condition))))))
    scroller))

;;; Toolkit generics

(defmethod adjust-viewer :around ((view browser-view) action)
  (if (not (pdf-shown-p view))
      (call-next-method)
      (let ((state (state-of view))
            (buffer (pane-buffer view)))
        (ecase action
          (:zoom-in (zoom-pdf view state *zoom-step*))
          (:zoom-out (zoom-pdf view state (/ *zoom-step*)))
          (:fit (setf (viewer-buffer-zoom buffer) nil)
           (relayout view state buffer :keep t))
          (:actual (setf (viewer-buffer-zoom buffer) 1.0)
           (relayout view state buffer :keep t))))))

(defmethod reload-viewer :around ((view browser-view))
  (if (not (pdf-shown-p view))
      (call-next-method)
      (let ((state (state-of view))
            (buffer (pane-buffer view)))
        (handler-case (progn (build-slots view state buffer)
                             (scroll-to state 0))
          (error (condition)
            (alert-pane view (remove #\Newline
                                     (princ-to-string condition))))))))

(defun scroll-to-match (state buffer)
  "Scroll to the current hit of the search of BUFFER, when it is not seen."
  (let* ((slot (aref (state-slots state) (pdf-buffer-current buffer)))
         (rect (find-if #'fifth
                        (pdf-buffer-match-rects buffer
                                                (slot-index slot)))))
    (when rect
      (let ((y (+ (slot-top slot)
                  (* (state-scale state)
                     (- (slot-height slot) (fourth rect))))))
        (multiple-value-bind (value size) (adjustment-values
                                           (adjustment state :v))
          (when (or (< y (+ value 20)) (> y (- (+ value size) 60)))
            (scroll-to state (- y (/ size 3)))))))))

(defmethod show-pdf-state ((view browser-view) what)
  (when (pdf-shown-p view)
    (let ((state (state-of view))
          (buffer (pane-buffer view)))
      (when (plusp (length (state-slots state)))
        (ecase what
          (:page
           (layout state buffer)
           (let ((slot (aref (state-slots state)
                             (min (pdf-buffer-current buffer)
                                  (1- (length (state-slots state)))))))
             (scroll-to state (- (slot-top slot) *gap*))
             (call-later view 40
                         (lambda ()
                           (scroll-to state (- (slot-top slot) *gap*))
                           (update-visible view state buffer)))))
          (:match
           (refresh-marks state buffer)
           (scroll-to-match state buffer)
           (call-later view 40
                       (lambda () (scroll-to-match state buffer))))
          (:marks
           (refresh-marks state buffer)))))))

(defmethod scroll-pdf ((view browser-view) action)
  (when (pdf-shown-p view)
    (let* ((state (state-of view))
           (adjustment (adjustment state :v)))
      (multiple-value-bind (value size) (adjustment-values adjustment)
        (scroll-to state (+ value (* (if (eq action :screen-down) 0.9 -0.9)
                                     size)))))))

(defmethod copy-pdf-text ((view browser-view) text)
  (let ((state (state-of view)))
    (when state
      (gir:invoke ((gir:invoke ((state-scroller state) 'get-clipboard))
                   'set-text)
                  text))))
