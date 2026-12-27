(defpackage :yogi-tests/harness/pane
  (:use :cl)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/workbench/window
                #:call-later
                #:entry-at-point
                #:focus-entries
                #:pane
                #:pane-active-p
                #:pane-buffer
                #:pane-mode
                #:say-pane
                #:show-browser
                #:show-home
                #:show-status
                #:status-text
                #:toggle-view-mode)
  (:import-from :yogi/workbench/echelon
                #:close-prompt
                #:open-prompt
                #:prompt-input
                #:show-completion)
  (:export #:fake-pane
           #:make-fake-pane
           #:fake-pane-said
           #:fake-pane-events
           #:fake-pane-typed
           #:fake-pane-later)
  (:documentation "A pane that draws nothing, to test what YOGI/WORKBENCH does
with no toolkit. It notes what it is asked to show."))

(in-package :yogi-tests/harness/pane)


;;; Code:

(defclass fake-pane (pane)
  ((said :initform '() :accessor fake-pane-said
         :documentation "What was said on the status line, last first.")
   (events :initform '() :accessor fake-pane-events
           :documentation "What it was asked to do, last first.")
   (typed :initform "" :accessor fake-pane-typed
          :documentation "What is typed in its question.")
   (later :initform '() :accessor fake-pane-later
          :documentation "The functions asked to be called later."))
  (:documentation "A pane that draws nothing."))

(defun make-fake-pane (&key (location "/tmp"))
  "Return a fake pane that browses LOCATION."
  (let ((buffer (make-directory-buffer :location location)))
    (make-instance 'fake-pane :directory buffer :buffer buffer)))

(defun note (view event)
  "Note that VIEW was asked for EVENT."
  (push event (fake-pane-events view)))

(defmethod focus-entries ((view fake-pane)) (note view :focus))
(defmethod show-browser ((view fake-pane)) (note view :browser))
(defmethod show-home ((view fake-pane)) (note view :home))
(defmethod show-status ((view fake-pane)) (note view :status))
(defmethod say-pane ((view fake-pane) text) (push text (fake-pane-said view)))
(defmethod status-text ((view fake-pane))
  (or (first (fake-pane-said view)) ""))
(defmethod entry-at-point ((view fake-pane)) nil)
(defmethod toggle-view-mode ((view fake-pane))
  (setf (pane-mode view) (if (eq (pane-mode view) :grid) :list :grid)))
(defmethod call-later ((view fake-pane) milliseconds function)
  (declare (ignore milliseconds))
  (push function (fake-pane-later view)))
(defmethod open-prompt ((view fake-pane) prompt text)
  (declare (ignore prompt))
  (note view :open-prompt)
  (setf (fake-pane-typed view) (or text "")))
(defmethod close-prompt ((view fake-pane) prompt)
  (declare (ignore prompt))
  (note view :close-prompt))
(defmethod prompt-input ((view fake-pane)) (fake-pane-typed view))
(defmethod show-completion ((view fake-pane) text question)
  (declare (ignore question))
  (setf (fake-pane-typed view) text))
