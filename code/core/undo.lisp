(defpackage :yogi/core/undo
  (:use :cl)
  (:export #:make-undo-log
           #:undo-log-size
           #:call-with-undo-log
           #:record-undo
           #:undo-log-run
           #:add-hook
           #:remove-hook)
  (:documentation "A record of what a piece of code did, so that it can
be taken back.

An extension is switched off by undoing what it did when it was switched
on. The parts of yogi that register something, commands, keys, modes,
lexers and settings, call RECORD-UNDO with a function that puts things
back as they were. While CALL-WITH-UNDO-LOG runs some code, those
functions are kept in an undo log. UNDO-LOG-RUN calls them, the last one
first.

Outside CALL-WITH-UNDO-LOG nothing is kept, so the core of yogi, which
is never switched off, pays nothing for it.

ADD-HOOK and REMOVE-HOOK put a function on a list of functions, such as
*SAVED-FUNCTIONS*, and take it off, and make the first of them
undoable."))

(in-package :yogi/core/undo)

;;; Code:

(defstruct (undo-log (:constructor make-undo-log ()) (:copier nil))
  "The functions that take back what was done, the last one first."
  (functions '()))

(defvar *recording* nil
  "The undo log that RECORD-UNDO adds to, or NIL when none is being
kept.")

(defun undo-log-size (log)
  "Return how many things LOG would take back."
  (length (undo-log-functions log)))

(defun call-with-undo-log (log function)
  "Call FUNCTION with no arguments, keeping in LOG what the parts of yogi
that register things say they would undo. Return what FUNCTION returns."
  (let ((*recording* log))
    (funcall function)))

(defun record-undo (function)
  "Keep FUNCTION, which takes no arguments and puts back what was just
changed, in the undo log being kept, if there is one. Return FUNCTION."
  (when *recording*
    (push function (undo-log-functions *recording*)))
  function)

(defun undo-log-run (log)
  "Call the functions kept in LOG, the last one first, and forget them. A
function that fails does not keep the others from being called. Return
the list of the errors, as texts, in the order they happened."
  (let ((problems '())
        (functions (undo-log-functions log)))
    (setf (undo-log-functions log) '())
    (dolist (function functions)
      (handler-case (funcall function)
        (error (condition)
          (push (princ-to-string condition) problems))))
    (nreverse problems)))

(defmacro add-hook (place function)
  "Put FUNCTION on the list of functions that PLACE holds, unless it is
there, and keep in the undo log, if one is being kept, that it is to be
taken off again. Return FUNCTION."
  (let ((new (gensym "FUNCTION"))
        (added (gensym "ADDED")))
    `(let* ((,new ,function)
            (,added (not (member ,new ,place))))
       (when ,added
         (push ,new ,place)
         (record-undo (lambda ()
                        (setf ,place (remove ,new ,place)))))
       ,new)))

(defmacro remove-hook (place function)
  "Take FUNCTION off the list of functions that PLACE holds. Return
NIL."
  `(progn (setf ,place (remove ,function ,place))
          nil))
