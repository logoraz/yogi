(defpackage :yogi/workbench/special
  (:use :cl)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:export #:view-special-buffer
           #:special-next
           #:special-previous
           #:special-open
           #:special-leave
           #:special-refresh)
  (:documentation "What the keys that every special buffer has do. A
special buffer is what the keys of a basket, or of the Command Palette,
work on while it has them. The commands here are generic: each finds the
special buffer that has the keys, and a class of special buffer says,
with methods of the generics, what next, previous, open, leave and
refresh mean for it. The toolkit says which special buffer has the keys,
with a method of VIEW-SPECIAL-BUFFER, and adds the methods that need it."))

(in-package :yogi/workbench/special)

;;; Code:

(defgeneric view-special-buffer (view)
  (:documentation "Return the special buffer that has the keys of the
window of VIEW now, or NIL when none has them.")
  (:method (view)
    (declare (ignore view))
    nil))

(defgeneric special-next (buffer view)
  (:documentation "Go to the row after the chosen one of the special
BUFFER, for VIEW. Return :PASS when there is nothing to go to.")
  (:method (buffer view)
    (declare (ignore buffer view))
    :pass))

(defgeneric special-previous (buffer view)
  (:documentation "Go to the row before the chosen one of the special
BUFFER, for VIEW. Return :PASS when there is nothing to go to.")
  (:method (buffer view)
    (declare (ignore buffer view))
    :pass))

(defgeneric special-open (buffer view)
  (:documentation "Do what the chosen row of the special BUFFER says, for
VIEW. Return :PASS when it has nothing to do.")
  (:method (buffer view)
    (declare (ignore buffer view))
    :pass))

(defgeneric special-leave (buffer view)
  (:documentation "Give the keys back to the pane of VIEW, from the
special BUFFER.")
  (:method (buffer view)
    (declare (ignore buffer view))
    :pass))

(defgeneric special-refresh (buffer view)
  (:documentation "Make the rows of the special BUFFER again, for VIEW.
Return :PASS when it has nothing to make.")
  (:method (buffer view)
    (declare (ignore buffer view))
    :pass))

(defmacro define-special-command (name function documentation)
  "Define the command NAME, for a view, which runs the generic FUNCTION on
the special buffer that has the keys, and gives :PASS when none has them.
DOCUMENTATION says what it does."
  `(define-command ,name (view)
     ,documentation
     (let ((buffer (view-special-buffer view)))
       (if buffer
           (,function buffer view)
           :pass))))

(define-special-command :special-next special-next
  "Choose the next row of the special buffer that has the keys.")

(define-special-command :special-previous special-previous
  "Choose the previous row of the special buffer that has the keys.")

(define-special-command :special-open special-open
  "Do what the chosen row of the special buffer that has the keys says.")

(define-special-command :special-leave special-leave
  "Give the keys back to the pane from the special buffer that has them.")

(define-special-command :special-refresh special-refresh
  "Make the rows of the special buffer that has the keys again.")

(bind-key :special "C-n" :special-next)
(bind-key :special "C-p" :special-previous)
(bind-key :special "Escape" :special-leave)
(bind-key :special "C-g" :special-leave)

(bind-key :special-list "Down" :special-next)
(bind-key :special-list "Up" :special-previous)
(bind-key :special-list "n" :special-next)
(bind-key :special-list "p" :special-previous)
(bind-key :special-list "Return" :special-open)
(bind-key :special-list "g" :special-refresh)
