(defpackage :yogi/workbench/frame
  (:use :cl)
  (:import-from :yogi/core/dired
                #:directory-history)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:chord-string
                #:dispatch-key
                #:keys-string
                #:run-command)
  (:import-from :yogi/workbench/pane
                #:pane-listing-p
                #:pane-directory
                #:pane-editing-p
                #:pane-mode
                #:pane-prompt
                #:focus-entries
                #:say-pane
                #:pane-typing-p
                #:show-browser
                #:show-status
                #:alert-pane)
  (:export #:frame
           #:frame-maker
           #:frame-views
           #:frame-layout
           #:frame-layouts
           #:frame-memory
           #:frame-active
           #:frame-zone
           #:frame-prefix
           #:frame-status-line
           #:frame-reset
           #:frame-toggle
           #:frame-rail
           #:rail-show
           #:rail-current
           #:rail-focus
           #:*action-basket*
           #:rail-focus-field
           #:rail-focus-hits
           #:rail-reveal
           #:split-frame
           #:swap-views
           #:close-view
           #:mark-views
           #:set-zone
           #:remember-view-modes
           #:frame-history
           #:*pane-selected-functions*
           #:pane-selected
           #:*pane-located-functions*
           #:pane-located
           #:say
           #:alert
           #:select-view
           #:other-view
           #:keep-view
           #:toggle-split
           #:frame-key)
  (:documentation "The state of the panes of a window: the frame, with its
panes, the part that has the focus, the rail, and the commands that split,
close and switch panes."))

(in-package :yogi/workbench/frame)


;;; Code:

;;; Frame

(defclass frame ()
  ((maker :initarg :maker :initform nil :reader frame-maker
          :documentation "A function that returns a pane for a
directory buffer and the mode to show its entries in.")
   (views :initform '() :accessor frame-views
          :documentation "The panes, from left to right.")
   (active :initform nil :accessor frame-active
           :documentation "The pane the keys are for.")
   (prefix :initform nil :accessor frame-prefix
           :documentation "The chords of the keys of a prefix, such as
Control+X, while the key that goes with it is awaited, or NIL.")
   (zone :initform :pane :accessor frame-zone
         :documentation "The part of the window that has the focus:
:PANE, :SIDEBAR or :BAR.")
   (status-line :initform nil :accessor frame-status-line
            :documentation "A function with no arguments that makes the
status line say what it should of the active pane, or NIL.")
   (reset :initform nil :accessor frame-reset
          :documentation "A function with no arguments that puts the
layout of the window back to its default, or NIL.")
   (toggle :initform nil :accessor frame-toggle
           :documentation "A function with no arguments that shows the
sidebar, or hides it, or NIL.")
   (rail :initform '() :accessor frame-rail
         :documentation "The views of the rail, the rail entries of the
core, each with the basket of this window.")
   (layout :initform "places" :accessor frame-layout
           :documentation "The name of the view of the rail that the
panes of the window are laid out for, as ENTER-RAIL-VIEW of the landings
keeps it.")
   (memory :initform (make-hash-table :test #'equal)
           :accessor frame-memory
           :documentation "The file that the main area showed when a view
was left, by the name of the view, to bring it back when the view is
entered again. A view that showed no file has none.")
   (layouts :initform (make-hash-table :test #'equal)
            :accessor frame-layouts
            :documentation "What the second pane showed when a view was
left with the window split, by the name of the view, to bring it back
when the view is entered again."))
  (:documentation "The state of the panes of a window."))


;;; What a toolkit draws

(defgeneric rail-show (frame name)
  (:documentation "Show the page called NAME in the sidebar of FRAME, which
is shown if it was hidden. Return true, or NIL when there is no sidebar."))

(defgeneric rail-current (frame)
  (:documentation "Return the name of the page that the sidebar of FRAME
shows, or NIL when there is no sidebar or it is hidden."))

(defgeneric rail-focus (frame name)
  (:documentation "Give the focus to the page called NAME of FRAME: to the
line of a search, or to the row chosen, or the first one. Return true when
there was something to give it to."))

(defvar *action-basket* nil
  "The basket of the page that an action is being done for, while it is
done, so that a command can tell which part of a page it was asked from,
or NIL when it was not asked from a page, as by a key.")

(defgeneric rail-focus-field (frame name key)
  (:documentation "Give the focus to the input KEY of the page called NAME
of FRAME, as the box to write a message in. Return true when it was there.")
  (:method (frame name key)
    (declare (ignore frame name key))
    nil))

(defgeneric rail-focus-hits (frame name)
  (:documentation "Give the focus to the first row of the list of the page
called NAME of FRAME. Return true when there is one."))

(defgeneric rail-reveal (frame name group)
  (:documentation "Open the GROUP of the fields of the page called NAME
of FRAME."))

(defgeneric split-frame (frame)
  (:documentation "Split the window of FRAME in two, if it is not, with a
new pane to the right that starts where the active one is, and has a
history of its own. The active pane stays the one the keys are for."))

(defgeneric swap-views (frame)
  (:documentation "Put the two panes of FRAME, if there are two, in each
other's places, the left one on the right. The active pane stays the one
the keys are for.")
  (:method ((frame frame))
    nil))

(defgeneric close-view (frame view)
  (:documentation "Close the pane VIEW of FRAME, if there are two. The
other one takes the whole window and becomes the active one."))

(defgeneric mark-views (frame)
  (:documentation "Tell each pane of FRAME whether it is the active one,
and show which, with the header to go with it."))

(defgeneric set-zone (frame zone)
  (:documentation "Say that ZONE, :PANE, :SIDEBAR or :BAR, has the focus in
the window of FRAME, and show it.")
  (:method ((frame frame) zone)
    (setf (frame-zone frame) zone)))


;;; State

(defun remember-view-modes (frame)
  "Keep how the panes of FRAME show their entries, as the settings of the
left and the right pane, for the next run to start with. With one pane,
only the left setting changes."
  (let ((views (frame-views frame)))
    (setf (setting :left-view-mode) (pane-mode (first views)))
    (when (second views)
      (setf (setting :right-view-mode) (pane-mode (second views))))))

(defun frame-history (frame)
  "Return the history of the first pane of FRAME, which is the one to
keep from one run to the next."
  (directory-history (pane-directory (first (frame-views frame)))))

(defvar *pane-selected-functions* '()
  "Functions called with the frame when the user selects into a pane,
by clicking in it or by going to another, as the rail needs to know to
follow what the pane shows.")

(defun pane-selected (frame)
  "Tell the *PANE-SELECTED-FUNCTIONS* that the user selected into the
active pane of FRAME."
  (dolist (function *pane-selected-functions*)
    (funcall function frame)))

(defvar *pane-located-functions* '()
  "Functions called with the frame when its active pane shows another
location, which is what the places that follow the directory of the
window, as Yogit follows its repository, need to know.")

(defun pane-located (frame)
  "Tell the *PANE-LOCATED-FUNCTIONS* that the active pane of FRAME shows
another location."
  (dolist (function *pane-located-functions*)
    (funcall function frame)))

(defun say (frame text)
  "Echo TEXT on the status line of the active pane of FRAME: what a
command did, which the status line shows for a few seconds."
  (say-pane (frame-active frame) text))

(defun alert (frame text)
  "Say TEXT as an alert, in the active pane of FRAME. See ALERT-PANE."
  (alert-pane (frame-active frame) text))

(defun select-view (frame view)
  "Make VIEW the active pane of FRAME: show it in the header and the
sidebar, and give it the keys."
  (setf (frame-active frame) view)
  (mark-views frame)
  (show-browser view)
  (focus-entries view)
  (pane-selected frame)
  (pane-located frame))

(defun other-view (frame)
  "Return the pane of FRAME that is not the active one, or NIL."
  (first (remove (frame-active frame) (frame-views frame))))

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


;;; Commands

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
  "Give up a key that waits for the one that goes with it. In a listing
with marks, or a run of marks, take them off first, as C-g does in Emacs."
  (let ((view (frame-active frame)))
    (unless (and (pane-listing-p view)
                 (run-command :clear-marks view))
      (say frame "Quit"))))

(bind-key :frame "Tab" :other-pane)
(bind-key :frame "C-x 3" :split-pane)
(bind-key :frame "C-x 0" :close-pane)
(bind-key :frame "C-x 1" :keep-pane)
(bind-key :frame "C-x g" :reset-layout)
(bind-key :frame-base "C-g" :quit)

(defun frame-key (frame keyval state)
  "Do what the key with the key value KEYVAL does for the panes of
FRAME, as the :FRAME keymap has it, if it does anything. Return true if
it did. Nothing is done while the location is being typed or a question
is open. After the keys of a prefix, such as Control+X, the key that goes
with it is awaited; Control+G gives that up."
  (let ((view (frame-active frame)))
    (cond ((or (pane-typing-p view) (pane-prompt view)
               (and (pane-editing-p view)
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
