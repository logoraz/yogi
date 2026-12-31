(defpackage :yogi/workbench/dock
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:the-messages-buffer)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/core/undo
                #:record-undo)
  (:import-from :yogi/workbench/pane
                #:focus-entries)
  (:import-from :yogi/workbench/frame
                #:other-view
                #:pane-selected
                #:say
                #:select-view
                #:set-zone
                #:frame-active
                #:frame-views
                #:frame-zone)
  (:export #:*dock-tabs*
           #:*dock-watchers*
           #:dock-tab
           #:dock-tab-buffer-function
           #:dock-tab-name
           #:dock-tab-note
           #:dock-tab-title
           #:dock-tab-widget-function
           #:define-dock-tab
           #:remove-dock-tab
           #:find-dock-tab
           #:dock-tab-names
           #:notify-dock
           #:dock-visible-p
           #:dock-focused-p
           #:focus-dock
           #:show-dock
           #:hide-dock)
  (:documentation "The dock, the panel along the bottom of the window, as
the panel of VS Code is: a row of tabs over what the tab that is chosen
shows, whatever draws the window.

A tab is what an extension adds to it, with DEFINE-DOCK-TAB, as it adds a
command: a name, a title, and what it shows, which is a buffer, or a
widget that the extension makes for the toolkit, or just a line that says
that there is nothing yet. The tabs that yogi has are Output, Messages,
MREPL and Terminal. A tab that is added while an extension starts goes
again when it stops.

The window shows the dock when the setting :DOCK-VISIBLE says so, as high
as :DOCK-HEIGHT, on the tab that :DOCK-TAB names; the toolkit says whether
it can."))

(in-package :yogi/workbench/dock)

;;; Code:

(define-setting :dock-visible nil
  :type 'boolean
  :documentation "True when the dock, along the bottom of the window, is
shown.")

(define-setting :dock-height 240
  :type '(integer 80 2000)
  :documentation "The height, in pixels, of the dock when it is shown.")

(define-setting :dock-tab :output
  :type 'keyword
  :documentation "The name of the tab of the dock that was chosen last.")


;;; Tabs

(defstruct (dock-tab (:copier nil))
  "A tab of the dock: its NAME, a keyword, its TITLE, what it shows, and
what to say when it has nothing to show. BUFFER-FUNCTION is a function
with no arguments that returns the buffer it shows, or NIL. WIDGET-FUNCTION
is a function of the frame that returns what the toolkit draws in it, or
NIL; it is for a tab that draws itself, as a terminal does."
  (name nil :type keyword :read-only t)
  (title "" :type string :read-only t)
  (buffer-function nil :read-only t)
  (widget-function nil :read-only t)
  (note nil :read-only t))

(defvar *dock-tabs* '()
  "The tabs of the dock, from left to right.")

(defvar *dock-watchers* '()
  "The functions with no arguments that are called whenever the tabs
change, as a window does that shows them.")

(defun notify-dock ()
  "Call the functions that watch the tabs. An error in one is ignored, as
a window that has gone may be one of them."
  (dolist (function *dock-watchers*)
    (ignore-errors (funcall function))))

(defun find-dock-tab (name)
  "Return the tab called NAME, or NIL."
  (find name *dock-tabs* :key #'dock-tab-name))

(defun dock-tab-names ()
  "Return the names of the tabs, from left to right."
  (mapcar #'dock-tab-name *dock-tabs*))

(defun define-dock-tab (name title &key buffer widget note)
  "Add the tab NAME, a keyword, with TITLE, at the end of the dock, or put
it in the place of the tab that has the name. BUFFER is a function with no
arguments that returns the buffer that the tab shows, WIDGET a function of
the frame that returns what the toolkit draws in it, and NOTE what the tab
says while it has nothing. The undo log keeps how it was. Return NAME."
  (check-type name keyword)
  (check-type title string)
  (let ((tab (make-dock-tab :name name :title title
                            :buffer-function buffer
                            :widget-function widget :note note))
        (old (find-dock-tab name)))
    (setf *dock-tabs* (if old
                          (substitute tab old *dock-tabs*)
                          (append *dock-tabs* (list tab))))
    (record-undo (lambda ()
                   (setf *dock-tabs* (if old
                                         (substitute old tab *dock-tabs*)
                                         (remove tab *dock-tabs*)))
                   (notify-dock)))
    (notify-dock)
    name))

(defun remove-dock-tab (name)
  "Take the tab NAME off the dock, and keep in the undo log, if there is
one, that it is to be put back. Return true when there was such a tab."
  (let ((before *dock-tabs*)
        (old (find-dock-tab name)))
    (when old
      (setf *dock-tabs* (remove old *dock-tabs*))
      (record-undo (lambda ()
                     (setf *dock-tabs* before)
                     (notify-dock)))
      (notify-dock)
      t)))

(define-dock-tab :output "Output"
  :note "Nothing has written any output.")

(define-dock-tab :messages "Messages"
  :buffer #'the-messages-buffer)

(define-dock-tab :mrepl "MREPL"
  :note "No REPL is connected.")

(define-dock-tab :terminal "Terminal"
  :note "No terminal is running.")


;;; What a toolkit draws

(defgeneric dock-visible-p (frame)
  (:documentation "True when the dock of the window of FRAME is shown.")
  (:method ((frame t))
    nil))

(defgeneric show-dock (frame &optional tab)
  (:documentation "Show the dock of the window of FRAME, on the tab TAB,
a name, when it is given, which is kept for the next time. Return true,
or NIL when the window has no dock.")
  (:method ((frame t) &optional tab)
    (declare (ignore tab))
    nil))

(defgeneric dock-focused-p (frame)
  (:documentation "True when the focus is in the dock of the window of
FRAME.")
  (:method ((frame t))
    nil))

(defgeneric focus-dock (frame)
  (:documentation "Show the dock of the window of FRAME, if it is hidden,
and give the focus to the page of its tab. Return true, or NIL when the
window has no dock.")
  (:method ((frame t))
    nil))

(defgeneric hide-dock (frame)
  (:documentation "Hide the dock of the window of FRAME. Return true, or
NIL when the window has no dock.")
  (:method ((frame t))
    nil))


;;; Commands

(define-command :toggle-dock (frame)
  "Show the dock along the bottom of the window, or hide it."
  (cond ((dock-visible-p frame) (hide-dock frame))
        ((show-dock frame))
        (t :pass)))

(bind-key :window "C-`" :toggle-dock)

(define-command :focus-dock (frame)
  "Give the focus to the dock, showing it first if it is hidden."
  (unless (focus-dock frame)
    (say frame "There is no dock")))

(bind-key :frame-base "C-x l" :focus-dock)

(define-command :focus-pane (frame)
  "Give the focus to the active pane, from the sidebar or the dock."
  (focus-entries (frame-active frame))
  (set-zone frame :pane)
  (pane-selected frame))

(bind-key :frame-base "C-x w" :focus-pane)

(define-command :cycle-focus (frame)
  "Move the focus on, round and round: from the first pane to the other
one when there are two, then to the dock when it is shown, then to the
sidebar, and from the sidebar back to the first pane."
  (let ((zone (if (dock-focused-p frame) :dock (frame-zone frame))))
    (case zone
      (:dock (run-command :focus-sidebar frame))
      (:sidebar (select-view frame (first (frame-views frame))))
      (t
       (let ((other (other-view frame)))
         (cond ((and other
                     (eq (frame-active frame) (first (frame-views frame))))
                (select-view frame other))
               ((dock-visible-p frame) (focus-dock frame))
               (t (run-command :focus-sidebar frame))))))))

(bind-key :frame-base "C-x o" :cycle-focus)
