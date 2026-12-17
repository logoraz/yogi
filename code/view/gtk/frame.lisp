(defpackage :yogi/view/gtk/frame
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
                #:label-text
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
                #:stack-visible-child-name
                #:stack-visible-child
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-remove-css-class
                #:widget-vexpand-p
                #:widget-width)
  (:import-from :yogi/core/dired
                #:browser-history
                #:browser-location
                #:browser-show-hidden-p
                #:make-browser)
  (:import-from :yogi/core/buffer
                #:unregister-buffer)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:chord-string
                #:dispatch-key
                #:keys-string)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-active-p
                #:browser-view-bar
                #:browser-view-editing-p
                #:browser-view-home
                #:browser-view-echo-function
                #:browser-view-browser
                #:browser-view-mode
                #:focus-entries
                #:browser-view-basket-list
                #:browser-view-pane
                #:browser-view-peer
                #:browser-view-pill
                #:browser-view-prompt
                #:browser-view-status-label
                #:browser-view-frame
                #:browser-view-zone-function
                #:browser-view-shelf-list-function
                #:show-browser
                #:show-status)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:typing-p)
  (:export #:frame
           #:make-frame
           #:start-frame
           #:remember-view-modes
           #:frame-holder
           #:frame-header
           #:frame-views
           #:frame-active
           #:frame-shelf
           #:frame-focusers
           #:frame-lists
           #:pane-selected
           #:frame-prefix
           #:frame-echo
           #:frame-reset
           #:frame-toggle
           #:say
           #:set-zone
           #:frame-history
           #:select-view
           #:*pane-selected-functions*
           #:split-frame
           #:close-view
           #:keep-view
           #:other-view
           #:toggle-split
           #:connect-frame-keys)
  (:documentation "The panes of a window: one directory listing, or two
side by side, each with a browser, a history and marks of its own, as
Emacs has a frame with windows.

One pane is the active one, which is where the keys, the sidebar and the
header are for. Tab, or Control+X and then o, goes to the other pane;
with one pane Tab does nothing, so the focus stays in the list.
Control+X and then 3 splits the window in two, 0 closes the active pane
and 1 closes the other one. Control+X and then g puts the layout of
the window back to its default.

A pane is a view, which the function given to MAKE-FRAME builds from a
browser, with its PANE and BAR widgets in place."))

(in-package :yogi/view/gtk/frame)


;;; Code:

(defstruct (frame (:constructor %make-frame) (:copier nil))
  "The panes of a window. MAKER is a function that returns a view for a
browser and the mode to show its entries in. HOLDER is the widget that
holds the panes, which is PANED, with two of them in it, while there are
two. HEADER is a stack of the bars of the views, and the one of the
active view shows. VIEWS are the panes from left to right, and ACTIVE the
one the keys are for. PREFIX is the chords of the keys of a prefix, such
as Control+X, while the key that goes with it is awaited, or NIL. SHELF
is the
sidebar, if there is one, and ZONE the part of the window that has the
focus: :PANE, :SHELF or :BAR. ECHO is a function with no arguments that
makes the echo area say what it should of the active pane, or NIL.
RESET is a function with no arguments that puts the layout of the window
back to its default, or NIL. TOGGLE is one that shows the sidebar, or
hides it, or NIL. FOCUSERS are the pages of the sidebar that can take
the focus, as a list of the name of the page and a function with no
arguments that gives it, which returns true if it did. LISTS are the
lists of the pages of the sidebar that are not the places, as a list of
the name of the page and the list."
  (focusers '())
  (lists '())
  (maker nil :read-only t)
  (holder nil :read-only t)
  (header nil :read-only t)
  (views '() :type list)
  (active nil)
  (paned nil)
  (prefix nil)
  (shelf nil)
  (zone :pane)
  (echo nil)
  (reset nil)
  (toggle nil))

(defun make-frame (maker)
  "Return a frame with no panes yet, that makes its views with MAKER, a
function of a browser and a mode."
  (let ((holder (make-box :orientation +orientation-vertical+ :spacing 0))
        (header (make-stack)))
    (setf (widget-hexpand-p holder) t
          (widget-vexpand-p holder) t
          (widget-hexpand-p header) t)
    (%make-frame :maker maker :holder holder :header header)))

(defun remember-view-modes (frame)
  "Keep how the panes of FRAME show their entries, as the settings of the
left and the right pane, for the next run to start with. With one pane,
only the left setting changes."
  (let ((views (frame-views frame)))
    (setf (setting :left-view-mode) (browser-view-mode (first views)))
    (when (second views)
      (setf (setting :right-view-mode)
            (browser-view-mode (second views))))))

(defun frame-history (frame)
  "Return the history of the first pane of FRAME, which is the one to
keep from one run to the next."
  (browser-history (browser-view-browser (first (frame-views frame)))))

(defun set-zone (frame zone)
  "Say that ZONE, :PANE, :SHELF or :BAR, has the focus in the window of
FRAME. Its widget gets the focused class, which shows a border, and the
widgets of the other zones lose it."
  (setf (frame-zone frame) zone)
  (flet ((mark (widget on)
           (when widget
             (if on
                 (widget-add-css-class widget "focused")
                 (widget-remove-css-class widget "focused")))))
    (dolist (view (frame-views frame))
      (let ((active (eq view (frame-active frame))))
        (mark (browser-view-pane view) (and active (eq zone :pane)))
        (mark (browser-view-pill view) (and active (eq zone :bar)))))
    (mark (frame-shelf frame) (eq zone :shelf))))

(defun mark-views (frame)
  "Tell each view of FRAME whether it is the active one, and mark the
panes on screen when there are two, with the header to go with the active
one."
  (dolist (view (frame-views frame))
    (let ((active (eq view (frame-active frame))))
      (setf (browser-view-active-p view) active)
      (flet ((mark (class on)
               (if on
                   (widget-add-css-class (browser-view-pane view) class)
                   (widget-remove-css-class (browser-view-pane view)
                                            class))))
        (mark "active" (and active (rest (frame-views frame))))
        (mark "inactive" (and (not active) (rest (frame-views frame)))))))
  (setf (stack-visible-child (frame-header frame))
        (browser-view-bar (frame-active frame)))
  (set-zone frame :pane)
  (when (frame-echo frame)
    (funcall (frame-echo frame))))

(declaim (ftype function select-view))

(defvar *pane-selected-functions* '()
  "Functions called with the frame when the user selects into a pane,
by clicking in it or by going to another, as the rail needs to know to
follow what the pane shows.")

(defun pane-selected (frame)
  "Tell the *PANE-SELECTED-FUNCTIONS* that the user selected into the
active pane of FRAME."
  (dolist (function *pane-selected-functions*)
    (funcall function frame)))

(defun adopt-view (frame view)
  "Tie VIEW to FRAME: the view can tell which zone has the focus, and a
click in its pane gives the pane the keys, and the focus."
  (setf (browser-view-frame view) frame
        (browser-view-zone-function view)
        (lambda (zone) (set-zone frame zone))
        (browser-view-shelf-list-function view)
        (lambda ()
          (and (eq (frame-zone frame) :shelf)
               (frame-shelf frame)
               (member (stack-visible-child-name (frame-shelf frame))
                       '("buffers" "project" "search")
                       :test #'equal)))
        (browser-view-echo-function view)
        (lambda ()
          (when (and (frame-echo frame) (eq view (frame-active frame)))
            (funcall (frame-echo frame)))))
  (let ((gesture (make-gesture-click)))
    (setf (event-controller-propagation-phase gesture)
          +propagation-phase-capture+)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x y))
               (if (eq view (frame-active frame))
                   (progn (set-zone frame :pane)
                          (pane-selected frame))
                   (select-view frame view))))
    (widget-add-controller (browser-view-pane view) gesture)))

(defun start-frame (frame browser)
  "Put the first pane in FRAME, on BROWSER. Return its view."
  (let ((view (funcall (frame-maker frame) browser
                       (setting :left-view-mode))))
    (box-append (frame-holder frame) (browser-view-pane view))
    (stack-add-child (frame-header frame) (browser-view-bar view))
    (adopt-view frame view)
    (setf (frame-views frame) (list view)
          (frame-active frame) view)
    (mark-views frame)
    view))

(defun select-view (frame view)
  "Make VIEW the active pane of FRAME: show it in the header and the
sidebar, and give it the keys."
  (setf (frame-active frame) view)
  (mark-views frame)
  (show-browser view)
  (focus-entries view)
  (pane-selected frame))

(defun other-view (frame)
  "Return the pane of FRAME that is not the active one, or NIL."
  (first (remove (frame-active frame) (frame-views frame))))

(defun say (frame text)
  "Say TEXT on the status line of the active pane of FRAME."
  (setf (label-text (browser-view-status-label (frame-active frame)))
        text))

(defun split-frame (frame)
  "Split the window of FRAME in two, if it is not, with a new pane to the
right that starts where the active one is, and has a history of its own.
The active pane stays the one the keys are for."
  (unless (rest (frame-views frame))
    (let* ((old (frame-active frame))
           (holder (frame-holder frame))
           (browser (browser-view-browser old)))
      (handler-case
          (let* ((new (funcall (frame-maker frame)
                               (make-browser
                                :location (browser-location browser)
                                :show-hidden-p
                                (browser-show-hidden-p browser))
                               (setting :right-view-mode)))
                 (paned (make-paned :orientation +orientation-horizontal+)))
            (setf (browser-view-basket-list new)
                  (browser-view-basket-list old)
                  (browser-view-active-p new) nil)
            (box-remove holder (browser-view-pane old))
            (setf (paned-start-child paned) (browser-view-pane old)
                  (paned-end-child paned) (browser-view-pane new)
                  (paned-resize-start-child-p paned) t
                  (paned-resize-end-child-p paned) t
                  (paned-shrink-start-child-p paned) nil
                  (paned-shrink-end-child-p paned) nil
                  (paned-position paned) (max 200 (floor (widget-width
                                                          holder)
                                                         2)))
            (box-append holder paned)
            (stack-add-child (frame-header frame) (browser-view-bar new))
            (adopt-view frame new)
            (setf (frame-paned frame) paned
                  (frame-views frame) (list old new)
                  (browser-view-peer old) new
                  (browser-view-peer new) old)
            (mark-views frame)
            (show-browser new))
        (error (condition)
          (say frame (princ-to-string condition)))))))

(defun close-view (frame view)
  "Close the pane VIEW of FRAME, if there are two. The other one takes
the whole window and becomes the active one."
  (when (rest (frame-views frame))
    (let ((survivor (first (remove view (frame-views frame))))
          (paned (frame-paned frame))
          (holder (frame-holder frame)))
      (setf (paned-start-child paned) nil
            (paned-end-child paned) nil)
      (box-remove holder paned)
      (box-append holder (browser-view-pane survivor))
      (stack-remove (frame-header frame) (browser-view-bar view))
      (when (browser-view-home view)
        (unregister-buffer (browser-view-home view)))
      (setf (frame-paned frame) nil
            (frame-views frame) (list survivor)
            (browser-view-peer survivor) nil
            (browser-view-peer view) nil)
      (select-view frame survivor))))

(defun keep-view (frame)
  "Close the pane of FRAME that is not the active one, if there is one."
  (let ((other (other-view frame)))
    (when other
      (close-view frame other))))

(defun toggle-split (frame)
  "Split the window of FRAME in two, or if it is, close the other pane."
  (if (rest (frame-views frame))
      (keep-view frame)
      (split-frame frame)))

(define-command :other-pane (frame)
  "Select the other pane, if there are two."
  (when (other-view frame)
    (select-view frame (other-view frame))))

(define-command :split-pane (frame)
  "Split the window in two, with a new pane to the right."
  (split-frame frame))

(define-command :close-pane (frame)
  "Close the active pane, if there are two."
  (close-view frame (frame-active frame)))

(define-command :keep-pane (frame)
  "Close the pane that is not the active one, if there are two."
  (keep-view frame))

(define-command :reset-layout (frame)
  "Put the layout of the window, and the mode of each pane, back to the
default."
  (if (frame-reset frame)
      (funcall (frame-reset frame))
      (say frame "Nothing to reset")))

(define-command :quit (frame)
  "Give up a key that waits for the one that goes with it."
  (say frame "Quit"))

(bind-key :frame "Tab" :other-pane)
(bind-key :frame "C-x o" :other-pane)
(bind-key :frame "C-x 3" :split-pane)
(bind-key :frame "C-x 0" :close-pane)
(bind-key :frame "C-x 1" :keep-pane)
(bind-key :frame "C-x g" :reset-layout)
(bind-key :frame "C-g" :quit)

(defun frame-key (frame keyval state)
  "Do what the key with the key value KEYVAL does for the panes of
FRAME, as the :FRAME keymap has it, if it does anything. Return true if
it did. Nothing is done while the location is being typed or a question
is open. After the keys of a prefix, such as Control+X, the key that goes
with it is awaited; Control+G gives that up."
  (let ((view (frame-active frame)))
    (cond ((or (typing-p view) (browser-view-prompt view)
               (and (browser-view-editing-p view)
                    (null (frame-prefix frame))
                    (equal "Tab" (chord-string keyval state))))
           (setf (frame-prefix frame) nil)
           nil)
          (t
           (when (frame-prefix frame)
             (show-status view))
           (multiple-value-bind (pending used undefined)
               (dispatch-key :frame (frame-prefix frame) keyval state frame)
             (setf (frame-prefix frame) pending)
             (cond (undefined
                    (say frame (if (equal (car (last undefined)) "C-g")
                                   "Quit"
                                   (format nil "~A is undefined"
                                           (keys-string undefined)))))
                   (pending
                    (say frame (format nil "~A -" (keys-string pending)))))
             used)))))

(defun connect-frame-keys (frame window)
  "Make the keys of the :FRAME keymap work in WINDOW for the panes of
FRAME: Tab, Control+X with o, 3, 0, 1 and g, and Control+G."
  (connect-keys window
                (lambda (keyval state)
                  (frame-key frame keyval state))))
