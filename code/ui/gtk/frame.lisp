(defpackage :yogi/ui/gtk/frame
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:+propagation-phase-capture+
                #:box-remove
                #:connect
                #:event-controller-propagation-phase
                #:make-gesture-click
                #:make-box
                #:make-paned
                #:make-stack
                #:paned-end-child
                #:paned-position
                #:paned-resize-end-child-p
                #:paned-resize-start-child-p
                #:paned-shrink-end-child-p
                #:paned-shrink-start-child-p
                #:paned-start-child
                #:stack-add-child
                #:stack-remove
                #:stack-visible-child
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-remove-css-class
                #:widget-vexpand-p
                #:widget-width)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-show-hidden-p
                #:make-directory-buffer)
  (:import-from :yogi/core/buffer
                #:unregister-buffer)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/workbench/pane
                #:directory-buffers
                #:focus-entries
                #:pane-active-p
                #:pane-directory
                #:pane-status-line-function
                #:pane-frame
                #:pane-peer
                #:pane-sidebar-list-function
                #:pane-typing-p
                #:pane-zone-function
                #:show-browser)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view-bar
                #:pane-view-nav
                #:pane-view-pane
                #:pane-view-pill)
  (:import-from :yogi/workbench/minibuffer
                #:typing-p)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys
                #:keys-claimed-p)
  (:import-from :yogi/workbench/frame
                #:alert
                #:close-view
                #:frame
                #:frame-key
                #:mark-views
                #:pane-selected
                #:select-view
                #:set-zone
                #:split-frame
                #:swap-views
                #:frame-active
                #:frame-status-line
                #:frame-maker
                #:frame-views
                #:frame-zone)
  (:export #:window-frame
           #:make-frame
           #:start-frame
           #:frame-holder
           #:frame-header
           #:frame-nav
           #:frame-paned
           #:frame-sidebar
           #:frame-dock
           #:frame-focusers
           #:reset-split
           #:frame-lists
           #:connect-frame-keys)
  (:documentation "The widgets of the panes of a window: the holder they
are in, the stack of the bars of the panes that is the header, the paned
that holds two of them, and the sidebar. The state of the panes is in
YOGI/WORKBENCH/PANE.

A pane is a view, which the function given to MAKE-FRAME builds from a
browser, with its PANE and BAR widgets in place."))

(in-package :yogi/ui/gtk/frame)


;;; Code:

(defclass window-frame (frame)
  ((holder :initarg :holder :reader frame-holder
           :documentation "The widget that holds the panes, which is
PANED, with two of them in it, while there are two.")
   (header :initarg :header :reader frame-header
           :documentation "A stack of the bars of the views, and the one
of the active view shows.")
   (nav :initarg :nav :reader frame-nav
        :documentation "A stack of the buttons to move about of the
views, and the one of the active view shows.")
   (paned :initform nil :accessor frame-paned)
   (sidebar :initform nil :accessor frame-sidebar
          :documentation "The sidebar, if there is one.")
   (dock :initform nil :accessor frame-dock
         :documentation "The widgets of the dock along the bottom of the
window, if it has one.")
   (focusers :initform '() :accessor frame-focusers
             :documentation "The pages of the sidebar that can take the
focus, as a list of the name of the page and a function with no
arguments that gives it, which returns true if it did.")
   (lists :initform '() :accessor frame-lists
          :documentation "The lists of the pages of the sidebar that are
not the places, as a list of the name of the page and the list, of which a
page may have more than one."))
  (:documentation "The state of the panes of a window, with the widgets
that hold them."))

(defun make-frame (maker)
  "Return a frame with no panes yet, that makes its views with MAKER, a
function of a browser and a mode."
  (let ((holder (make-box :orientation +orientation-vertical+ :spacing 0))
        (header (make-stack))
        (nav (make-stack)))
    (setf (widget-hexpand-p holder) t
          (widget-vexpand-p holder) t)
    (make-instance 'window-frame :maker maker :holder holder
                                 :header header :nav nav)))

(defmethod pane-typing-p ((view yogi/ui/gtk/pane-view:pane-view))
  (or (typing-p view)
      (and (yogi/ui/gtk/pane-view:pane-view-edit view) t)))

(defmethod set-zone :after ((frame window-frame) zone)
  "Give the widget of the zone the focused class, which shows a border,
and the widgets of the other zones lose it."
  (flet ((mark (widget on)
           (when widget
             (if on
                 (widget-add-css-class widget "focused")
                 (widget-remove-css-class widget "focused")))))
    (dolist (view (frame-views frame))
      (let ((active (eq view (frame-active frame))))
        (mark (pane-view-pane view) (and active (eq zone :pane)))
        (mark (pane-view-pill view) (and active (eq zone :bar)))))
    (mark (frame-sidebar frame) (eq zone :sidebar))))

(defmethod mark-views ((frame window-frame))
  "Tell each pane of FRAME whether it is the active one, and mark the
panes on screen when there are two, with the header to go with the active
one."
  (dolist (view (frame-views frame))
    (let ((active (eq view (frame-active frame))))
      (setf (pane-active-p view) active)
      (flet ((mark (class on)
               (if on
                   (widget-add-css-class (pane-view-pane view) class)
                   (widget-remove-css-class (pane-view-pane view)
                                            class))))
        (mark "active" (and active (rest (frame-views frame))))
        (mark "inactive" (and (not active) (rest (frame-views frame)))))))
  (setf (stack-visible-child (frame-header frame))
        (pane-view-bar (frame-active frame))
        (stack-visible-child (frame-nav frame))
        (pane-view-nav (frame-active frame)))
  (set-zone frame :pane)
  (when (frame-status-line frame)
    (funcall (frame-status-line frame))))

(defun adopt-view (frame view)
  "Tie VIEW to FRAME: the view can tell which zone has the focus, and a
click in its pane gives the pane the keys, and the focus."
  (setf (pane-frame view) frame
        (pane-zone-function view)
        (lambda (zone) (set-zone frame zone))
        (pane-sidebar-list-function view)
        (lambda ()
          (and (eq (frame-zone frame) :sidebar)
               (frame-sidebar frame)
               t))
        (pane-status-line-function view)
        (lambda ()
          (when (and (frame-status-line frame) (eq view (frame-active frame)))
            (funcall (frame-status-line frame)))))
  (let ((gesture (make-gesture-click)))
    (setf (event-controller-propagation-phase gesture)
          +propagation-phase-capture+)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x y))
               (if (eq view (frame-active frame))
                   (progn
                     ;; The click may be on no row, which takes no focus
                     ;; of its own, while the keys are another's.
                     (when (or (not (eq (frame-zone frame) :pane))
                               (keys-claimed-p))
                       (focus-entries view))
                     (set-zone frame :pane)
                     (pane-selected frame))
                   (select-view frame view))))
    (widget-add-controller (pane-view-pane view) gesture)))

(defun start-frame (frame browser)
  "Put the first pane in FRAME, on BROWSER. Return its view."
  (let ((view (funcall (frame-maker frame) browser
                       (setting :left-view-mode))))
    (box-append (frame-holder frame) (pane-view-pane view))
    (stack-add-child (frame-header frame) (pane-view-bar view))
    (stack-add-child (frame-nav frame) (pane-view-nav view))
    (adopt-view frame view)
    (setf (frame-views frame) (list view)
          (frame-active frame) view)
    (mark-views frame)
    view))

(define-setting :split-ratio 0.5
  :type '(real 0.1 0.9)
  :documentation "How much of the width the left pane has of the two when
the window is split, as the user left it by dragging the line between
them.")

(defun apply-split-ratio (paned holder)
  "Put the line of PAGED, between two panes, where the setting says, of
the width of HOLDER."
  (setf (paned-position paned)
        (max 200 (floor (* (setting :split-ratio) (widget-width holder))))))

(defun reset-split (frame)
  "Put the line between the two panes of FRAME, if there are two, in the
middle."
  (when (frame-paned frame)
    (apply-split-ratio (frame-paned frame) (frame-holder frame))))

(defmethod split-frame ((frame window-frame))
  "Split the window of FRAME in two, if it is not, with a new pane to the
right that starts where the active one is, and has a history of its own.
The active pane stays the one the keys are for."
  (unless (rest (frame-views frame))
    (let* ((old (frame-active frame))
           (holder (frame-holder frame))
           (browser (pane-directory old)))
      (handler-case
          (let* ((new (funcall (frame-maker frame)
                               (make-directory-buffer
                                :location (directory-location browser)
                                :show-hidden-p
                                (directory-show-hidden-p browser))
                               (setting :right-view-mode)))
                 (paned (make-paned :orientation +orientation-horizontal+)))
            (setf (pane-active-p new) nil)
            (box-remove holder (pane-view-pane old))
            (setf (paned-start-child paned) (pane-view-pane old)
                  (paned-end-child paned) (pane-view-pane new)
                  (paned-resize-start-child-p paned) t
                  (paned-resize-end-child-p paned) t
                  (paned-shrink-start-child-p paned) t
                  (paned-shrink-end-child-p paned) t
                  (paned-position paned) 0)
            (apply-split-ratio paned holder)
            (connect paned "notify::position"
                     (lambda (paned pspec)
                       (declare (ignore pspec))
                       (let ((width (widget-width holder)))
                         (when (and (plusp width)
                                    (eq paned (frame-paned frame)))
                           (setf (setting :split-ratio)
                                 (max 0.1 (min 0.9
                                               (/ (paned-position paned)
                                                  width 1.0))))))))
            (box-append holder paned)
            (stack-add-child (frame-header frame) (pane-view-bar new))
            (stack-add-child (frame-nav frame) (pane-view-nav new))
            (adopt-view frame new)
            (setf (frame-paned frame) paned
                  (frame-views frame) (list old new)
                  (pane-peer old) new
                  (pane-peer new) old)
            (mark-views frame)
            (show-browser new))
        (error (condition)
          (alert frame (princ-to-string condition)))))))

(defmethod swap-views ((frame window-frame))
  "Put the two panes of FRAME in each other's places, as they are in the
line between them, and in the list of panes."
  (let ((paned (frame-paned frame))
        (views (frame-views frame)))
    (when (and paned (rest views))
      (let ((start (pane-view-pane (first views)))
            (end (pane-view-pane (second views))))
        (setf (paned-start-child paned) nil
              (paned-end-child paned) nil)
        (setf (paned-start-child paned) end
              (paned-end-child paned) start
              (frame-views frame) (reverse views))
        (mark-views frame)))))

(defmethod close-view ((frame window-frame) view)
  "Close the pane VIEW of FRAME, if there are two. The other one takes
the whole window and becomes the active one."
  (when (rest (frame-views frame))
    (let ((survivor (first (remove view (frame-views frame))))
          (paned (frame-paned frame))
          (holder (frame-holder frame)))
      (setf (paned-start-child paned) nil
            (paned-end-child paned) nil)
      (box-remove holder paned)
      (box-append holder (pane-view-pane survivor))
      (stack-remove (frame-header frame) (pane-view-bar view))
      (stack-remove (frame-nav frame) (pane-view-nav view))
      (mapc #'unregister-buffer (directory-buffers view))
      (setf (frame-paned frame) nil
            (frame-views frame) (list survivor)
            (pane-peer survivor) nil
            (pane-peer view) nil)
      (select-view frame survivor))))

(defun connect-frame-keys (frame window)
  "Make the keys of the :FRAME keymap work in WINDOW for the panes of
FRAME: Tab, Control+X with o, 3, 0, 1 and g, and Control+G."
  (connect-keys window
                (lambda (keyval state)
                  (frame-key frame keyval state))))
