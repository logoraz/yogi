(defpackage :yogi/view/minibuffer
  (:use :cl)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:complete-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:modifier-key-p
                #:run-key)
  (:import-from :yogi/view/pane
                #:focus-entries
                #:pane-directory
                #:pane-prompt
                #:say-pane
                #:show-status)
  (:export #:prompt
           #:make-prompt
           #:prompt-kind
           #:prompt-question
           #:prompt-function
           #:typed-prompt-p
           #:matches-text
           #:open-prompt
           #:close-prompt
           #:prompt-input
           #:show-completion
           #:finish-prompt
           #:prompt-key
           #:ask-yes-or-no
           #:ask-path
           #:ask-secret
           #:ask-text)
  (:documentation "The questions a pane asks, whatever draws them. A
question is either one to answer with a key, y or n, or one to answer
with a path, typed in an entry where Tab completes, Enter gives the
answer and Escape or Control+G gives up. A secret, such as a password, is
typed in the same way, with no completion and with the letters hidden.
While one is open, no other key does anything.

A toolkit shows the question, with methods of OPEN-PROMPT, CLOSE-PROMPT,
PROMPT-INPUT and SHOW-COMPLETION, and sends the keys to PROMPT-KEY."))

(in-package :yogi/view/minibuffer)


;;; Code:

(defstruct (prompt (:copier nil))
  "A question being asked: its KIND, :CONFIRM, :PATH, :TEXT or :SECRET,
the QUESTION, and the FUNCTION to call with the answer, which for :PATH,
:TEXT and :SECRET is the text typed and for :CONFIRM nothing."
  (kind :confirm :read-only t)
  (question "" :type string :read-only t)
  (function nil :read-only t))

(defun typed-prompt-p (prompt)
  "True when PROMPT is answered with text typed in an entry."
  (member (prompt-kind prompt) '(:path :text :secret)))

(defun matches-text (matches)
  "Return the names MATCHES as a line for the status bar, no more than
eight of them."
  (format nil "~{~A~^  ~}~:[~; ...~]"
          (subseq matches 0 (min 8 (length matches)))
          (> (length matches) 8)))


;;; What a toolkit draws

(defgeneric open-prompt (view prompt text)
  (:documentation "Show PROMPT in VIEW. For a typed question, the entry
holds TEXT to begin with and has the focus, and hides what is typed in it
if the question is for a secret."))

(defgeneric close-prompt (view prompt)
  (:documentation "Take the question PROMPT away from VIEW, and wipe what
was typed for a secret."))

(defgeneric prompt-input (view)
  (:documentation "Return the text typed in the question of VIEW."))

(defgeneric show-completion (view text question)
  (:documentation "Put TEXT in the entry of the question of VIEW, with the
cursor at its end, and say QUESTION as the question."))


;;; Asking

(defun start-prompt (view prompt text)
  "Show PROMPT in VIEW, with TEXT in the entry if it takes typing."
  (setf (pane-prompt view) prompt)
  (open-prompt view prompt text))

(defun finish-prompt (view accepted &optional text)
  "Close the question being asked in VIEW. When ACCEPTED, call its
function with TEXT, if it is a question for typed text. What goes wrong
there is said on the status line."
  (let ((prompt (pane-prompt view)))
    (when prompt
      (close-prompt view prompt)
      (setf (pane-prompt view) nil)
      (focus-entries view)
      (show-status view)
      (when accepted
        (handler-case (if (typed-prompt-p prompt)
                          (funcall (prompt-function prompt) text)
                          (funcall (prompt-function prompt)))
          (error (condition)
            (say-pane view (princ-to-string condition))))))))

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
  (let ((question (prompt-question (pane-prompt view))))
    (when (member (prompt-kind (pane-prompt view)) '(:text :secret))
      (return-from complete-prompt nil))
    (multiple-value-bind (text matches)
        (complete-path (prompt-input view)
                       (directory-location (pane-directory view)))
      (show-completion view text
                       (if (rest matches)
                           (format nil "~A  [~A]" question
                                   (matches-text matches))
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

(defun prompt-key (view keyval state)
  "Answer the question being asked in VIEW with the key KEYVAL. A
question for a key is answered by y, or given up with any other key. One
for a path takes the keys of the :PROMPT keymap, Tab, Escape and
Control+G; the rest go to the entry. Return true when the key was used,
and NIL when there is no question or the key is for the entry."
  (let ((prompt (pane-prompt view)))
    (when prompt
      (cond ((modifier-key-p keyval) nil)
            ((eq (prompt-kind prompt) :confirm)
             (finish-prompt view (member keyval '(121 89)))
             t)
            (t
             (run-key :prompt keyval state view))))))
