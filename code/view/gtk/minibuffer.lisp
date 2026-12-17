(defpackage :yogi/view/gtk/minibuffer
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:box-append
                #:connect
                #:editable-position
                #:editable-text
                #:label-text
                #:make-box
                #:make-entry
                #:make-label
                #:make-stack
                #:stack-add-named
                #:stack-visible-child-name
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-visible-p)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:complete-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:modifier-key-p
                #:run-key)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-directory
                #:focus-entries
                #:refresh-echo
                #:browser-view-minibuffer
                #:browser-view-prompt
                #:browser-view-prompt-entry
                #:browser-view-prompt-label
                #:browser-view-status-label
                #:resolve-view
                #:show-status)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:matches-text)
  (:export #:make-minibuffer
           #:ask-yes-or-no
           #:ask-path
           #:ask-secret
           #:ask-text
           #:connect-minibuffer-keys)
  (:documentation "The line at the bottom of the window, which is the
status line until a question needs asking. A question is either one to
answer with a key, y or n, or one to answer with a path, typed in an
entry where Tab completes, Enter gives the answer and Escape or Control+G
gives up. A secret, such as a password, is typed in the same way, with
no completion and with the letters hidden. While one is open, no other
key does anything."))

(in-package :yogi/view/gtk/minibuffer)


;;; Code:

(defstruct (prompt (:copier nil))
  "A question being asked: its KIND, :CONFIRM, :PATH, :TEXT or :SECRET,
the QUESTION, and the FUNCTION to call with the answer, which for :PATH,
:TEXT and :SECRET is the text typed and for :CONFIRM nothing."
  (kind :confirm :read-only t)
  (question "" :type string :read-only t)
  (function nil :read-only t))

(defun fit-minibuffer (view)
  "Show the minibuffer of VIEW only while a question is being asked in
it. What the status line says is said in the echo area."
  (let ((stack (browser-view-minibuffer view)))
    (setf (widget-visible-p stack)
          (equal (stack-visible-child-name stack) "prompt"))))

(defun make-minibuffer (view)
  "Return the minibuffer of VIEW, which shows the status line of VIEW
until a question is asked."
  (let ((stack (make-stack))
        (box (make-box :orientation +orientation-horizontal+ :spacing 8))
        (label (make-label :str ""))
        (entry (make-entry)))
    (setf (widget-margin-start box) 12
          (widget-margin-end box) 12
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2
          (widget-hexpand-p entry) t)
    (box-append box label)
    (box-append box entry)
    (stack-add-named stack (browser-view-status-label view) "status")
    (stack-add-named stack box "prompt")
    (setf (stack-visible-child-name stack) "status"
          (browser-view-minibuffer view) stack
          (browser-view-prompt-label view) label
          (browser-view-prompt-entry view) entry)
    (flet ((fit (&rest arguments)
             (declare (ignore arguments))
             (fit-minibuffer view)))
      (connect (browser-view-status-label view) "notify::label"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (refresh-echo view)))
      (connect stack "notify::visible-child-name" #'fit))
    (fit-minibuffer view)
    (connect entry "activate"
             (lambda (entry)
               (finish-prompt view t (editable-text entry))))
    stack))

(defun typed-prompt-p (prompt)
  "True when PROMPT is answered with text typed in the entry."
  (member (prompt-kind prompt) '(:path :text :secret)))

(defun hide-letters (entry hidden)
  "Make ENTRY show dots in place of the letters typed in it when HIDDEN,
and the letters when not."
  (setf (gir:property entry "visibility") (not hidden)))

(defun start-prompt (view prompt text)
  "Show PROMPT in the minibuffer of VIEW. For a typed question, the entry
holds TEXT to begin with and has the focus, and hides what is typed in
it if the question is for a secret."
  (let ((entry (browser-view-prompt-entry view))
        (path-p (typed-prompt-p prompt)))
    (hide-letters entry (eq (prompt-kind prompt) :secret))
    (setf (browser-view-prompt view) prompt
          (label-text (browser-view-prompt-label view))
          (prompt-question prompt)
          (widget-visible-p entry) path-p
          (stack-visible-child-name (browser-view-minibuffer view))
          "prompt")
    (when path-p
      (setf (editable-text entry) text)
      (widget-grab-focus entry)
      (setf (editable-position entry) -1))))

(defun finish-prompt (view accepted &optional text)
  "Close the question being asked in VIEW. When ACCEPTED, call its
function with TEXT, if it is a question for typed text. What goes wrong
there is said on the status line. What was typed for a secret is wiped
from the entry."
  (let ((prompt (browser-view-prompt view)))
    (when prompt
      (when (eq (prompt-kind prompt) :secret)
        (setf (editable-text (browser-view-prompt-entry view)) "")
        (hide-letters (browser-view-prompt-entry view) nil))
      (setf (browser-view-prompt view) nil
            (stack-visible-child-name (browser-view-minibuffer view))
            "status")
      (focus-entries view)
      (show-status view)
      (when accepted
        (handler-case (if (typed-prompt-p prompt)
                          (funcall (prompt-function prompt) text)
                          (funcall (prompt-function prompt)))
          (error (condition)
            (setf (label-text (browser-view-status-label view))
                  (princ-to-string condition))))))))

(defun ask-yes-or-no (view question function)
  "Ask QUESTION in VIEW, to be answered with y or n, and call FUNCTION,
with no arguments, if the answer is y."
  (start-prompt view
                (make-prompt :kind :confirm
                             :question (format nil "~A (y or n)" question)
                             :function function)
                nil))

(defun ask-path (view question text function)
  "Ask QUESTION in VIEW, to be answered with a path typed in an entry that
starts out holding TEXT, and call FUNCTION with what was typed."
  (start-prompt view
                (make-prompt :kind :path :question question
                             :function function)
                text))

(defun ask-text (view question function)
  "Ask QUESTION in VIEW, to be answered with any text typed in an entry,
and call FUNCTION with what was typed. Tab does not complete it."
  (start-prompt view
                (make-prompt :kind :text :question question
                             :function function)
                ""))

(defun ask-secret (view question function)
  "Ask QUESTION in VIEW, to be answered with a secret typed in an entry
that shows no letters, and call FUNCTION with what was typed."
  (start-prompt view
                (make-prompt :kind :secret :question question
                             :function function)
                ""))

(defun complete-prompt (view)
  "Complete the path in the entry of VIEW, as Tab does, and list the
directories that match after the question. Text and a secret are not
completed."
  (let ((entry (browser-view-prompt-entry view))
        (question (prompt-question (browser-view-prompt view))))
    (when (member (prompt-kind (browser-view-prompt view))
                  '(:text :secret))
      (return-from complete-prompt nil))
    (multiple-value-bind (text matches)
        (complete-path (editable-text entry)
                       (directory-location (browser-view-directory view)))
      (setf (editable-text entry) text
            (editable-position entry) -1
            (label-text (browser-view-prompt-label view))
            (if (rest matches)
                (format nil "~A  [~A]" question (matches-text matches))
                question)))))

(define-command :complete-prompt (view)
  "Complete the path typed in the question, as far as it goes."
  (complete-prompt view))

(define-command :cancel-prompt (view)
  "Give up the question."
  (finish-prompt view nil))

(bind-key :prompt "Tab" :complete-prompt)
(bind-key :prompt "Escape" :cancel-prompt)
(bind-key :prompt "C-g" :cancel-prompt)

(defun connect-minibuffer-keys (source window)
  "Make the keys in WINDOW answer the question being asked in the view
that SOURCE stands for. A question for a key is answered by y, or given
up with any other key. One for a path takes the keys of the :PROMPT
keymap here, Tab, Escape and Control+G; the rest go to the entry.
Without a question, no key is used."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (prompt (browser-view-prompt view)))
                    (when prompt
                      (cond ((modifier-key-p keyval) nil)
                            ((eq (prompt-kind prompt) :confirm)
                             (finish-prompt view (member keyval '(121 89)))
                             t)
                            (t
                             (run-key :prompt keyval state view))))))))
