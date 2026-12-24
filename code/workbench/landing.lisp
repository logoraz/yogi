;;; The landing of each view of the rail.

(defpackage :yogi/workbench/landing
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:the-messages-buffer
                #:the-scratch-buffer
                #:the-welcome-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/rail
                #:rail-entry-name)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/window
                #:frame-active
                #:frame-rail
                #:pane-buffer
                #:pane-directory
                #:rail-current
                #:rail-focus
                #:rail-show
                #:say)
  (:export #:enter-rail-view
           #:jump-to-rail
           #:rail-view-of
           #:step-rail)
  (:documentation "What goes with each view of the rail: the landing
buffer that the active pane shows when the view is chosen, and the
buffers that the view owns, which is how the view that goes with a buffer
is found.

Choosing a view from outside it, with its button on the rail, with C-x v
and a letter or with C-Tab and C-S-Tab, enters it: the landing buffer is
shown in the active pane, if the pane shows a buffer that some view owns.
A file that is being edited, a terminal or any other buffer that no view
owns is never taken from the pane. What is done inside a view, such as
looking at the buffers of the Buffers view, enters nothing. The other way,
a pane that shows a buffer that a view owns makes the sidebar show that
view, which is FOLLOW-PANE of the toolkit.

C-x v d, s, b, p and e jump to Dired, Search, Buffers, Scribe and
Extensions, and C-Tab and C-S-Tab go to the next and the previous one,
round the rail."))

(in-package :yogi/workbench/landing)


;;; Code:

(defstruct (landing (:copier nil))
  "What a view of the rail shows and owns. VIEW is its name on the rail.
BUFFER is a function of the frame that returns the buffer that is its
landing, or NIL for none. OWNS is a function of a buffer that is true for
the buffers that belong to the view."
  (view "" :type string :read-only t)
  (buffer (constantly nil) :type function :read-only t)
  (owns (constantly nil) :type function :read-only t))

(defun directory-landing (frame)
  "Return the directory that the active pane of FRAME browses."
  (pane-directory (frame-active frame)))

(defun scribe-landing (frame)
  "Return the welcome buffer, or the scratch buffer when the setting
:SHOW-WELCOME is off."
  (declare (ignore frame))
  (if (setting :show-welcome)
      (the-welcome-buffer)
      (the-scratch-buffer)))

(defun messages-landing (frame)
  "Return the messages buffer."
  (declare (ignore frame))
  (the-messages-buffer))

(defparameter *landings*
  (list (make-landing
         :view "places" :buffer #'directory-landing
         :owns (lambda (buffer) (eq (buffer-kind buffer) :directory)))
        (make-landing :view "search")
        (make-landing
         :view "buffers" :buffer #'messages-landing
         :owns (lambda (buffer) (eq (buffer-kind buffer) :messages)))
        (make-landing
         :view "project" :buffer #'scribe-landing
         :owns (lambda (buffer)
                 (or (eq (buffer-kind buffer) :welcome)
                     (eq buffer (the-scratch-buffer)))))
        (make-landing :view "extensions"))
  "The landings of the views of the rail, in the order of the rail.")

(defun rail-view-of (buffer)
  "Return the name of the view of the rail that owns BUFFER, or NIL when
none does."
  (let ((landing (find-if (lambda (landing)
                            (funcall (landing-owns landing) buffer))
                          *landings*)))
    (and landing (landing-view landing))))

(defun enter-rail-view (frame name)
  "Enter the view NAME of the rail of FRAME: show its landing buffer in
the active pane, if the view has one, and the pane shows a buffer that
some view owns. Nothing else is taken from the pane."
  (let* ((landing (find name *landings* :key #'landing-view
                                        :test #'string=))
         (buffer (and landing (funcall (landing-buffer landing) frame)))
         (view (frame-active frame)))
    (when (and buffer
               (not (eq buffer (pane-buffer view)))
               (rail-view-of (pane-buffer view)))
      (show-buffer view buffer))))

(defun jump-to-rail (frame name)
  "Show the view NAME of the rail of FRAME, in the sidebar, which is shown
if it was hidden, enter it, and give the focus to it."
  (cond ((not (rail-show frame name))
         (say frame "There is no sidebar"))
        (t
         (enter-rail-view frame name)
         (unless (rail-focus frame name)
           (say frame "Nothing to focus here")))))

(defun step-rail (frame step)
  "Go STEP views along the rail of FRAME from the one that the sidebar
shows, round to the other end, and jump to it. With no view shown, a step
forward goes to the first one and a step back to the last."
  (let* ((names (mapcar #'rail-entry-name (frame-rail frame)))
         (count (length names))
         (at (position (rail-current frame) names :test #'equal)))
    (when (plusp count)
      (jump-to-rail frame
                    (nth (mod (cond (at (+ at step))
                                    ((plusp step) 0)
                                    (t -1))
                              count)
                         names)))))

(define-command :jump-places (frame)
  "Jump to the Dired view of the rail."
  (jump-to-rail frame "places"))

(define-command :jump-search (frame)
  "Jump to the Search view of the rail."
  (jump-to-rail frame "search"))

(define-command :jump-buffers (frame)
  "Jump to the Buffers view of the rail."
  (jump-to-rail frame "buffers"))

(define-command :jump-project (frame)
  "Jump to the Scribe view of the rail."
  (jump-to-rail frame "project"))

(define-command :jump-extensions (frame)
  "Jump to the Extensions view of the rail."
  (jump-to-rail frame "extensions"))

(define-command :next-rail-view (frame)
  "Jump to the next view of the rail, from the last one to the first."
  (step-rail frame 1))

(define-command :previous-rail-view (frame)
  "Jump to the previous view of the rail, from the first one to the last."
  (step-rail frame -1))

(bind-key :frame "C-x v d" :jump-places)

(bind-key :frame "C-x v s" :jump-search)

(bind-key :frame "C-x v b" :jump-buffers)

(bind-key :frame "C-x v p" :jump-project)

(bind-key :frame "C-x v e" :jump-extensions)

(bind-key :frame "C-Tab" :next-rail-view)

(bind-key :frame "C-S-Tab" :previous-rail-view)
