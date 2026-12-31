(defpackage :yogi/ui/gtk/viewer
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
  (:import-from :yogi/core/viewer
                #:viewer-buffer-path
                #:viewer-buffer-turns
                #:viewer-buffer-zoom)
  (:import-from :yogi/workbench/viewer
                #:adjust-viewer
                #:reload-viewer
                #:viewer-key)
  (:import-from :yogi/workbench/pane
                #:alert-pane
                #:call-later
                #:pane-buffer
                #:pane-editors
                #:pane-frame
                #:resolve-view)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-entry-stack)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/workbench/frame
                #:frame-prefix)
  (:export #:make-viewer-page
           #:connect-viewer-keys
           #:*zoom-step*
           #:*zoom-limits*)
  (:documentation "The page of an image in a pane: a picture in a scrolled
window.

While the file is fit to the pane the picture is as big as the pane lets it
be and the window does not scroll. Zoomed, the picture has the size of the
image times the zoom, which the window scrolls over: by its scroll bars and
the wheel, and by dragging the picture. Control and the wheel zoom, about
the middle of what is seen. The image is read by gdk-pixbuf, once for each
file, and turned by quarter turns as the buffer says. What gdk-pixbuf has
no loader for is said in the pane, and what it reads of a file with several
frames is the first."))

(in-package :yogi/ui/gtk/viewer)

;;; Code:

(defparameter *zoom-step* 1.25
  "What the zoom is multiplied by for a step in, and divided by for a
step out.")

(defparameter *zoom-limits* '(0.02 . 40.0)
  "The least and the greatest zoom, as numbers of times the size of the
image.")

(defstruct (viewer-page (:conc-name page-)
                        (:constructor make-page-state)
                        (:copier nil))
  "The widgets and what is read for the page of a viewer buffer."
  (scroller nil)
  (picture nil)
  (path nil)
  (pixbuf nil)
  (turned nil)
  (width 0 :type integer)
  (height 0 :type integer))

(defvar *pages* (make-hash-table :test 'eq :weakness :key)
  "The page of each scrolled window made for a viewer buffer.")

(defun gtk-namespace ()
  "Return the Gtk namespace of gir."
  (gir:require-namespace "Gtk" "4.0"))

(defun pixbuf-namespace ()
  "Return the GdkPixbuf namespace of gir."
  (gir:require-namespace "GdkPixbuf" "2.0"))

(defun gdk-namespace ()
  "Return the Gdk namespace of gir."
  (gir:require-namespace "Gdk" "4.0"))

;;; Reading

(defun read-pixbuf (path)
  "Return the image in the file at PATH, as gdk-pixbuf reads it, with the
turn that the file says it has taken in. Signal an error when it cannot be
read."
  (let ((pixbuf (gir:invoke ((pixbuf-namespace) "Pixbuf" 'new-from-file)
                            path)))
    (or (gir:invoke (pixbuf 'apply-embedded-orientation)) pixbuf)))

(defun turn-pixbuf (pixbuf turns)
  "Return PIXBUF turned TURNS quarter turns to the right."
  (if (zerop turns)
      pixbuf
      (gir:invoke (pixbuf 'rotate-simple)
                  (ecase turns (1 270) (2 180) (3 90)))))

(defun turned-image (page buffer)
  "Return the image of the file of BUFFER, turned as the buffer says, read
again only when the file is not the one that PAGE has."
  (let ((path (viewer-buffer-path buffer)))
    (unless (and (page-pixbuf page) (equal path (page-path page)))
      (setf (page-pixbuf page) (read-pixbuf path)
            (page-path page) path
            (page-turned page) nil))
    (let ((turns (viewer-buffer-turns buffer)))
      (unless (and (page-turned page) (eql turns (car (page-turned page))))
        (setf (page-turned page)
              (cons turns (turn-pixbuf (page-pixbuf page) turns))))
      (cdr (page-turned page)))))

;;; Drawing

(defun fit-scale (page)
  "Return the zoom at which all of the image of PAGE is seen in its
window."
  (let* ((scroller (page-scroller page))
         (width (gir:invoke (scroller 'get-width)))
         (height (gir:invoke (scroller 'get-height))))
    (if (and (plusp width) (plusp height)
             (plusp (page-width page)) (plusp (page-height page)))
        (min (/ width (page-width page) 1.0)
             (/ height (page-height page) 1.0))
        1.0)))

(defun center-of (page)
  "Return the middle of what is seen in the window of PAGE, as the shares
of the width and the height of the picture that are before it."
  (let ((scroller (page-scroller page)))
    (flet ((share (adjustment)
             (let ((upper (gir:invoke (adjustment 'get-upper))))
               (if (plusp upper)
                   (/ (+ (gir:invoke (adjustment 'get-value))
                         (/ (gir:invoke (adjustment 'get-page-size)) 2))
                      upper)
                   0.5))))
      (cons (share (gir:invoke (scroller 'get-hadjustment)))
            (share (gir:invoke (scroller 'get-vadjustment)))))))

(defun restore-center (page center)
  "Scroll the window of PAGE to have CENTER, from CENTER-OF, in its middle."
  (let ((scroller (page-scroller page)))
    (flet ((put (adjustment share)
             (let ((upper (gir:invoke (adjustment 'get-upper)))
                   (size (gir:invoke (adjustment 'get-page-size))))
               (gir:invoke (adjustment 'set-value)
                           (float (max 0 (- (* share upper) (/ size 2)))
                                  1d0)))))
      (put (gir:invoke (scroller 'get-hadjustment)) (car center))
      (put (gir:invoke (scroller 'get-vadjustment)) (cdr center)))))

(defun draw-page (page buffer)
  "Put the image of BUFFER in the picture of PAGE, fit to the window or
zoomed, as the buffer says."
  (let* ((pixbuf (turned-image page buffer))
         (picture (page-picture page))
         (scroller (page-scroller page))
         (zoom (viewer-buffer-zoom buffer)))
    (setf (page-width page) (gir:invoke (pixbuf 'get-width))
          (page-height page) (gir:invoke (pixbuf 'get-height)))
    (gir:invoke (picture 'set-paintable)
                (gir:invoke ((gdk-namespace) "Texture" 'new-for-pixbuf)
                            pixbuf))
    (cond ((null zoom)
           (setf (scrolled-window-policy scroller)
                 (list +policy-type-never+ +policy-type-never+))
           (gir:invoke (picture 'set-can-shrink) t)
           (gir:invoke (picture 'set-content-fit) 1)
           (gir:invoke (picture 'set-halign) 0)
           (gir:invoke (picture 'set-valign) 0)
           (gir:invoke (picture 'set-size-request) -1 -1))
          (t
           (setf (scrolled-window-policy scroller)
                 (list +policy-type-automatic+ +policy-type-automatic+))
           (gir:invoke (picture 'set-can-shrink) nil)
           (gir:invoke (picture 'set-content-fit) 0)
           (gir:invoke (picture 'set-halign) 3)
           (gir:invoke (picture 'set-valign) 3)
           (gir:invoke (picture 'set-size-request)
                       (max 1 (round (* zoom (page-width page))))
                       (max 1 (round (* zoom (page-height page)))))))))

(defun page-of (view)
  "Return the page of the viewer buffer that the pane VIEW shows, or NIL."
  (let ((editor (gethash (pane-buffer view) (pane-editors view))))
    (and editor (values (gethash editor *pages*)))))

(defun show-page (view page)
  "Draw the page PAGE of the pane VIEW as its buffer says, and say in the
pane what is the matter when the file cannot be read."
  (let ((buffer (pane-buffer view)))
    (handler-case (draw-page page buffer)
      (error (condition)
        (alert-pane view (format nil "~A: ~A"
                                 (viewer-buffer-path buffer)
                                 (remove #\Newline
                                         (princ-to-string condition))))))))

(defun clamp-zoom (zoom)
  "Return ZOOM, kept within *ZOOM-LIMITS*."
  (max (car *zoom-limits*) (min (cdr *zoom-limits*) zoom)))

(defun zoom-page (view page factor)
  "Zoom the image of the pane VIEW by FACTOR, from the zoom it has, or
from the one that fits it, and keep the middle of what is seen."
  (let* ((buffer (pane-buffer view))
         (center (center-of page)))
    (setf (viewer-buffer-zoom buffer)
          (clamp-zoom (* factor (or (viewer-buffer-zoom buffer)
                                    (fit-scale page)))))
    (show-page view page)
    (call-later view 30 (lambda () (restore-center page center)))))

(defmethod adjust-viewer ((view pane-view) action)
  (let ((page (page-of view))
        (buffer (pane-buffer view)))
    (when page
      (ecase action
        (:zoom-in (zoom-page view page *zoom-step*))
        (:zoom-out (zoom-page view page (/ *zoom-step*)))
        (:fit (setf (viewer-buffer-zoom buffer) nil)
         (show-page view page))
        (:actual (setf (viewer-buffer-zoom buffer) 1.0)
         (show-page view page))))))

(defmethod reload-viewer ((view pane-view))
  (let ((page (page-of view)))
    (when page
      (show-page view page))))

;;; Page

(defun state-has-control-p (state)
  "True when the modifier STATE, a list of keywords or a number, has
Control in it."
  (if (integerp state)
      (logtest state 4)
      (and (member :control-mask state) t)))

(defun attach-wheel (view page)
  "Make Control and the wheel zoom the image of PAGE in the pane VIEW,
which the wheel alone does not, as it scrolls."
  (let ((gtk (gtk-namespace)))
    (let ((wheel (gir:invoke (gtk "EventControllerScroll" 'new) 1)))
      (connect wheel "scroll"
               (lambda (controller dx dy)
                 (declare (ignore dx))
                 (when (state-has-control-p
                        (gir:invoke (controller 'get-current-event-state)))
                   (zoom-page view page
                              (if (minusp dy)
                                  *zoom-step*
                                  (/ *zoom-step*)))
                   t)))
      (widget-add-controller (page-scroller page) wheel))))

(defun attach-drag (page)
  "Make dragging pan the image of PAGE when it is zoomed, and a click give
its window the focus."
  (let* ((scroller (page-scroller page))
         (drag (make-gesture-drag))
         (start nil))
    (connect drag "drag-begin"
             (lambda (gesture x y)
               (declare (ignore gesture x y))
               (widget-grab-focus scroller)
               (setf start
                     (cons (gir:invoke
                            ((gir:invoke (scroller 'get-hadjustment))
                             'get-value))
                           (gir:invoke
                            ((gir:invoke (scroller 'get-vadjustment))
                             'get-value))))))
    (connect drag "drag-update"
             (lambda (gesture x y)
               (declare (ignore gesture))
               (when start
                 (gir:invoke ((gir:invoke (scroller 'get-hadjustment))
                              'set-value)
                             (float (- (car start) x) 1d0))
                 (gir:invoke ((gir:invoke (scroller 'get-vadjustment))
                              'set-value)
                             (float (- (cdr start) y) 1d0)))))
    (widget-add-controller scroller drag)))

(defgeneric make-viewer-page (view buffer name)
  (:documentation "Make the page of the viewer BUFFER for the pane VIEW,
add it to the stack of VIEW as NAME, and return it: a scrolled window that
takes the focus. The file is drawn at once. The methods are for the kinds
of viewer buffer, and this one is for an image."))

(defmethod make-viewer-page (view buffer name)
  (let* ((scroller (make-scrolled-window))
         (picture (gir:invoke ((gtk-namespace) "Picture" 'new)))
         (page (make-page-state :scroller scroller :picture picture)))
    (setf (scrolled-window-child scroller) picture
          (gethash scroller *pages*) page)
    (gir:invoke (scroller 'set-focusable) t)
    (gir:invoke (scroller 'set-hexpand) t)
    (gir:invoke (scroller 'set-vexpand) t)
    (attach-wheel view page)
    (attach-drag page)
    (stack-add-named (pane-view-entry-stack view) scroller name)
    (handler-case (draw-page page buffer)
      (error (condition)
        (alert-pane view (format nil "~A: ~A" (viewer-buffer-path buffer)
                                 (remove #\Newline
                                         (princ-to-string condition))))))
    scroller))

(defun connect-viewer-keys (source window)
  "Make the keys of YOGI/WORKBENCH/VIEWER work in WINDOW for the view that
SOURCE stands for, while it shows a file as it looks and no key of a
prefix, as Control+X, is waited for."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (pane-frame view)))
                    (and (not (and frame (frame-prefix frame)))
                         (viewer-key view keyval state))))))
