(defpackage :yogi/workbench/result
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap
                #:run-command
                #:run-key)
  (:import-from :yogi/core/result
                #:open-result-buffer
                #:result-buffer-current
                #:result-buffer-matches
                #:result-buffer-path)
  (:import-from :yogi/workbench/basket
                #:perform-action
                #:select-match)
  (:import-from :yogi/workbench/buffer
                #:forget-editor
                #:open-text-file
                #:show-buffer)
  (:import-from :yogi/workbench/frame
                #:frame-active
                #:frame-views)
  (:import-from :yogi/workbench/pane
                #:pane-buffer
                #:pane-frame
                #:pane-prompt
                #:pane-typing-p
                #:say-pane)
  (:export #:result-key
           #:step-result
           #:show-search-result)
  (:documentation "What a click on a file of the results of a search does:
the file is shown whole in the active pane, read only, with every match
marked, and at the first. The keys are those of the :RESULT keymap, which
work while such a file is shown: n goes to the next match and p to the one
before, e edits the file at the match that is shown, and q goes back. What
draws the file answers STEP-RESULT."))

(in-package :yogi/workbench/result)

;;; Code:

(define-keymap :result
  "Keys for a pane that shows a file that a search found, which do nothing
while a question is open. The context is the view of the pane.")

(defgeneric step-result (view step)
  (:documentation "Go STEP matches on, or back when it is negative, in the
file of the result buffer that the pane VIEW shows, scroll to that match
and draw it as the current one."))

(defun show-search-result (frame path matches)
  "Show the file at PATH, whose MATCHES are (LINE START END), whole in the
active pane of FRAME, at the first. The pane draws it again when the file
was open already."
  (let ((view (frame-active frame)))
    (multiple-value-bind (buffer)
        (open-result-buffer path matches)
      (dolist (pane (frame-views frame))
        (forget-editor pane buffer))
      (show-buffer view buffer))))

(defmethod perform-action ((kind (eql :result)) frame &rest arguments)
  (destructuring-bind (path matches) arguments
    (show-search-result frame path matches)))

(defun result-pane-p (view)
  "True when the pane VIEW shows a file that a search found."
  (eq (buffer-kind (pane-buffer view)) :result))

(defun result-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :RESULT
keymap has it, if it does anything. Return true if it did. Nothing is done
while the location is being typed or a question is open, or when the pane
shows no such file."
  (and (result-pane-p view)
       (not (pane-typing-p view))
       (not (pane-prompt view))
       (run-key :result keyval state view)))

(define-command :result-next (view)
  "Go to the next match of the file that a search found."
  (step-result view 1))

(define-command :result-previous (view)
  "Go to the match before this one, in the file that a search found."
  (step-result view -1))

(define-command :result-edit (view)
  "Edit the file that a search found, with the cursor at the match that is
shown."
  (let* ((buffer (pane-buffer view))
         (match (nth (result-buffer-current buffer)
                     (result-buffer-matches buffer)))
         (path (result-buffer-path buffer)))
    (when (open-text-file view path)
      (when match
        (destructuring-bind (line start end) match
          (select-match view path line start end))))))

(define-command :result-quit (view)
  "Close the file that a search found, going back to where it was opened."
  (run-command :close-buffer (pane-frame view)))

(bind-key :result "n" :result-next)
(bind-key :result "p" :result-previous)
(bind-key :result "e" :result-edit)
(bind-key :result "q" :result-quit)
