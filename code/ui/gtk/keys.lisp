(defpackage :yogi/ui/gtk/keys
  (:use :cl)
  (:import-from :gtk
                #:+propagation-phase-capture+
                #:connect
                #:event-controller-propagation-phase
                #:make-event-controller-focus
                #:make-event-controller-key
                #:widget-add-controller)
  (:import-from :yogi/core/keymap
                #:chord-string
                #:run-command)
  (:export #:claim-keys
           #:cancel-key-p
           #:keys-claimed-p
           #:connect-keys
           #:cycle-key-handler)
  (:documentation "Key plumbing of a GTK window: widgets that claim their
keys, the handlers of a window that leave them alone, and the keys that
cycle the panes."))

(in-package :yogi/ui/gtk/keys)


;;; Code:

(defvar *key-owners* (make-hash-table :test #'eq :weakness :key)
  "The widgets that claimed their keys and have the focus now.")

(defun claim-keys (widget)
  "Have the keys typed while WIDGET has the focus be its own: the key
handlers of a window that are connected with CONNECT-KEYS do not see
them, so that what WIDGET takes as text is not taken for commands."
  (let ((focus (make-event-controller-focus)))
    (connect focus "enter"
             (lambda (controller)
               (declare (ignore controller))
               (setf (gethash widget *key-owners*) t)))
    (connect focus "leave"
             (lambda (controller)
               (declare (ignore controller))
               (remhash widget *key-owners*)))
    (widget-add-controller widget focus)))

(defun cancel-key-p (keyval state)
  "True when the key KEYVAL, pressed with the modifiers STATE, is one that
gives up what is being typed: Escape, or Control+G as in Emacs."
  (or (= keyval 65307)
      (and (member keyval '(103 71))
           (if (integerp state)
               (logtest state 4)
               (member :control-mask state))
           t)))

(defun keys-claimed-p ()
  "True when a widget that claimed its keys has the focus."
  (plusp (hash-table-count *key-owners*)))

(defun connect-keys (widget handler &key (owned t))
  "Call HANDLER with the key value and modifiers of each key pressed on
WIDGET, before the widgets inside it see it. The key is used up when
HANDLER returns true. No key goes to HANDLER while a widget that claimed
its keys has the focus, unless OWNED is NIL."
  (let ((keys (make-event-controller-key)))
    (setf (event-controller-propagation-phase keys)
          +propagation-phase-capture+)
    (connect keys "key-pressed"
             (lambda (controller keyval keycode state)
               (declare (ignore controller keycode))
               (and (not (and owned (keys-claimed-p)))
                    (funcall handler keyval state)
                    t)))
    (widget-add-controller widget keys)))

(defvar *cycle-pending* (make-hash-table :test #'eq :weakness :key)
  "The widgets that have had C-x typed on them, and nothing since.")

(defparameter *jump-keys*
  '(("o" . :cycle-focus) ("b" . :focus-sidebar) ("w" . :focus-pane)
    ("l" . :focus-dock) ("a" . :focus-minibuffer))
  "The keys that go after C-x, in a widget that takes its own keys, with
the command of each.")

(defparameter *rail-jump-keys*
  '(("d" . :jump-places) ("s" . :jump-search) ("b" . :jump-buffers)
    ("p" . :jump-scribe) ("g" . :jump-yogit) ("e" . :jump-extensions))
  "The keys that go after C-x v, in a widget that takes its own keys, with
the command of each.")

(defparameter *ring-keys*
  '(("C-Tab" . :next-rail-view) ("C-S-Tab" . :previous-rail-view))
  "The keys that go round the rail, in a widget that takes its own keys,
with the command of each.")

(defun cycle-key-handler (widget frame &optional replay)
  "Return a key handler, for CONNECT-KEYS, for WIDGET, which takes its own
keys: C-x and a key of *JUMP-KEYS*, C-x v and a key of *RAIL-JUMP-KEYS*,
and the keys of *RING-KEYS* run the command of FRAME for them, as
anywhere else in the window, and the handler returns true for them and
for the C-x and the v that it held back. Any other key after C-x is not
used up, after REPLAY, a function, was called to give the widget the
C-x."
  (lambda (keyval state)
    (let* ((chord (chord-string keyval state))
           (pending (gethash widget *cycle-pending*))
           (command (cdr (assoc chord
                                (case pending
                                  ((nil) *ring-keys*)
                                  (:prefix *jump-keys*)
                                  (:rail *rail-jump-keys*))
                                :test #'equal))))
      (remhash widget *cycle-pending*)
      (cond (command
             (run-command command frame)
             t)
            ((and (eq pending :prefix) (equal chord "v"))
             (setf (gethash widget *cycle-pending*) :rail)
             t)
            ((and (not pending) (equal chord "C-x"))
             (setf (gethash widget *cycle-pending*) :prefix)
             t)
            (t
             (when (and pending replay)
               (funcall replay))
             nil)))))
