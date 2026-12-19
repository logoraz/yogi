(defpackage :yogi/view/frame
  (:use :cl)
  (:import-from :yogi/core/dired
                #:directory-history)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:chord-string
                #:dispatch-key
                #:keys-string)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/view/pane
                #:focus-entries
                #:pane-active-p
                #:pane-directory
                #:pane-editing-p
                #:pane-mode
                #:pane-peer
                #:pane-prompt
                #:pane-typing-p
                #:say-pane
                #:show-browser
                #:show-status)
  (:export #:rail-show
           #:rail-focus
           #:rail-focus-hits
           #:rail-reveal #:frame
           #:frame-maker
           #:frame-views
           #:frame-active
           #:frame-zone
           #:frame-prefix
           #:frame-echelon
           #:frame-reset
           #:frame-toggle
           #:frame-rail
           #:frame-history
           #:remember-view-modes
           #:say
           #:set-zone
           #:mark-views
           #:select-view
           #:other-view
           #:keep-view
           #:toggle-split
           #:split-frame
           #:close-view
           #:*pane-selected-functions*
           #:pane-selected
           #:frame-key)
  (:documentation "The panes of a window, whatever draws them: one
directory listing, or two side by side, each with a browser, a history
and marks of its own, as Emacs has a frame with windows.

One pane is the active one, which is where the keys, the sidebar and the
header are for. Tab, or Control+X and then o, goes to the other pane;
with one pane Tab does nothing, so the focus stays in the list.
Control+X and then 3 splits the window in two, 0 closes the active pane
and 1 closes the other one. Control+X and then g puts the layout of
the window back to its default.

A toolkit subclasses FRAME to add its widgets, and defines methods of
SPLIT-FRAME, CLOSE-VIEW, MARK-VIEWS and SET-ZONE, which are what has to
be drawn."))

(in-package :yogi/view/frame)


;;; Code:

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
:PANE, :SHELF or :BAR.")
   (echelon :initform nil :accessor frame-echelon
            :documentation "A function with no arguments that makes the
echelon say what it should of the active pane, or NIL.")
   (reset :initform nil :accessor frame-reset
          :documentation "A function with no arguments that puts the
layout of the window back to its default, or NIL.")
   (toggle :initform nil :accessor frame-toggle
           :documentation "A function with no arguments that shows the
sidebar, or hides it, or NIL.")
   (rail :initform '() :accessor frame-rail
         :documentation "The views of the rail, the rail entries of the
core, each with the basket of this window."))
  (:documentation "The state of the panes of a window."))


;;; What a toolkit draws

(defgeneric rail-show (frame name)
  (:documentation "Show the page called NAME in the sidebar of FRAME, which
is shown if it was hidden. Return true, or NIL when there is no sidebar."))

(defgeneric rail-focus (frame name)
  (:documentation "Give the focus to the page called NAME of FRAME: to the
line of a search, or to the row chosen, or the first one. Return true when
there was something to give it to."))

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

(defgeneric close-view (frame view)
  (:documentation "Close the pane VIEW of FRAME, if there are two. The
other one takes the whole window and becomes the active one."))

(defgeneric mark-views (frame)
  (:documentation "Tell each pane of FRAME whether it is the active one,
and show which, with the header to go with it."))

(defgeneric set-zone (frame zone)
  (:documentation "Say that ZONE, :PANE, :SHELF or :BAR, has the focus in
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

(defun say (frame text)
  "Say TEXT on the status line of the active pane of FRAME."
  (say-pane (frame-active frame) text))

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
