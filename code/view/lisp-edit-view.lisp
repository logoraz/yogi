(defpackage :yogi/view/lisp-edit-view
  (:use :cl)
  (:import-from :yogi/base/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/base/lisp-edit
                #:backspace
                #:backward-down-list
                #:backward-sexp
                #:backward-up-list
                #:barf-backward
                #:barf-forward
                #:close-paren
                #:comment-edits
                #:delete-forward
                #:double-quote
                #:down-list
                #:forward-sexp
                #:forward-up-list
                #:join
                #:kill-line-region
                #:kill-sexp-region
                #:open-paren
                #:raise
                #:slurp-backward
                #:slurp-forward
                #:splice
                #:split
                #:wrap-round)
  (:import-from :yogi/view/browser-view
                #:browser-view-buffer
                #:browser-view-frame)
  (:import-from :yogi/view/buffer-view
                #:emit)
  (:import-from :yogi/view/editor
                #:*delete-char-hook*
                #:*kill-line-hook*
                #:buffer-string
                #:cursor-offset
                #:do-edits
                #:editor-buffer
                #:editor-of
                #:give-up-mark
                #:iter-at
                #:place-cursor
                #:selection-offsets)
  (:import-from :yogi/view/frame
                #:frame-active
                #:say)
  (:import-from :yogi/view/lisp-mode
                #:lisp-buffer-p)
  (:documentation "Editing Lisp by its structure, as paredit does, and
commenting lines. It works in the text of Lisp, and elsewhere the keys
are what they are.

( and \" come as pairs, ) goes to the end of the list, and BackSpace and
C-d take an empty pair together, and move over a delimiter that is not
empty. C-k kills so that the parentheses stay balanced. C-) and C-}
slurp and barf forward, C-( and C-{ backward. M-( wraps the form after
the cursor, M-r raises it in place of the list it is in, C-c s splices a
list, C-c S splits one in two, and C-c j joins two. C-M-f, C-M-b, C-M-u,
C-M-d, C-M-n and C-M-p move over forms and up and down lists, and C-M-k
kills a form. C-; and M-; comment the line, or the lines of the region,
or take the comments away."))

(in-package :yogi/view/lisp-edit-view)


;;; Code:

(defun lisp-editor (view)
  "Return the widget that edits the text of VIEW when that is Lisp, or
NIL."
  (let ((buffer (browser-view-buffer view)))
    (and buffer (lisp-buffer-p buffer) (editor-of view))))

(defun act (view function &optional (selected t))
  "Do what FUNCTION asks for at the cursor in the text of VIEW, when it is
Lisp: the edits, and then where the cursor goes. With SELECTED false
nothing is done while text is selected. Return true if anything was done."
  (let ((editor (lisp-editor view)))
    (when editor
      (let* ((sbuf (editor-buffer editor))
             (answer (and (or selected (not (selection-offsets sbuf)))
                          (funcall function (buffer-string sbuf)
                                   (cursor-offset sbuf)))))
        (when answer
          (destructuring-bind (edits cursor) answer
            (when edits (do-edits sbuf edits))
            (place-cursor sbuf cursor))
          t)))))

(defun kill-by (view function)
  "Kill what FUNCTION gives the start and end of at the cursor in the text
of VIEW, when it is Lisp, to the clipboard. Return true if it did."
  (let ((editor (lisp-editor view)))
    (when editor
      (let* ((sbuf (editor-buffer editor))
             (region (funcall function (buffer-string sbuf)
                              (cursor-offset sbuf))))
        (when region
          (give-up-mark editor)
          (gir:invoke (sbuf 'select-range) (iter-at sbuf (second region))
                      (iter-at sbuf (first region)))
          (emit editor "cut-clipboard")
          t)))))

(defmacro define-structural (name keys documentation function
                             &key (selected t))
  "Define the command NAME, for a view, that does what FUNCTION asks for
in Lisp, and give :PASS when it asks for nothing, so that the key is what
it is. Bind it to KEYS in the :EDITOR keymap. It does nothing while text
is selected unless SELECTED is true."
  `(progn
     (define-command ,name (view) ,documentation
       (if (act view #',function ,selected) t :pass))
     (bind-key :editor ,keys ,name)))

(define-structural :lisp-open-paren "(" "Insert a pair of parentheses."
  open-paren :selected nil)
(define-structural :lisp-close-paren ")"
  "Move to the end of the list, and close it there." close-paren
  :selected nil)
(define-structural :lisp-double-quote "\""
  "Insert a pair of quotes, or move over the one that closes a string."
  double-quote :selected nil)
(define-structural :lisp-backspace "BackSpace"
  "Delete back, but keep the parentheses balanced." backspace
  :selected nil)

(setf *delete-char-hook* (lambda (view) (act view #'delete-forward nil))
      *kill-line-hook* (lambda (view) (kill-by view #'kill-line-region)))

(define-command :lisp-kill-sexp (view)
  "Kill the form after the cursor."
  (if (kill-by view #'kill-sexp-region) t :pass))

(bind-key :editor "C-M-k" :lisp-kill-sexp)

(define-structural :lisp-slurp-forward "C-)"
  "Move the parenthesis that closes the list past the form after it."
  slurp-forward)
(define-structural :lisp-barf-forward "C-}"
  "Move the parenthesis that closes the list before its last form."
  barf-forward)
(define-structural :lisp-slurp-backward "C-("
  "Move the parenthesis that opens the list before the form before it."
  slurp-backward)
(define-structural :lisp-barf-backward "C-{"
  "Move the parenthesis that opens the list after its first form."
  barf-backward)
(define-structural :lisp-wrap-round "M-("
  "Put parentheses around the form after the cursor." wrap-round)
(define-structural :lisp-raise "M-r"
  "Put the form after the cursor in place of the list it is in." raise)

(define-structural :lisp-forward-sexp "C-M-f"
  "Move forward over a form." forward-sexp)
(define-structural :lisp-backward-sexp "C-M-b"
  "Move back over a form." backward-sexp)
(define-structural :lisp-backward-up-list "C-M-u"
  "Move back out of the list the cursor is in." backward-up-list)
(define-structural :lisp-forward-up-list "C-M-n"
  "Move forward out of the list the cursor is in." forward-up-list)
(define-structural :lisp-down-list "C-M-d"
  "Move forward into a list." down-list)
(define-structural :lisp-backward-down-list "C-M-p"
  "Move back into a list." backward-down-list)

(defmacro define-frame-structural (name keys documentation function)
  "Define the command NAME, for a frame, that does what FUNCTION asks for
in Lisp in its active pane, and say so when it asks for nothing. Bind it
to KEYS in the :FRAME keymap."
  `(progn
     (define-command ,name (frame) ,documentation
       (unless (act (frame-active frame) #',function)
         (say frame "Nothing to do here"))
       t)
     (bind-key :frame ,keys ,name)))

(define-frame-structural :lisp-splice "C-c s"
  "Take away the parentheses of the list the cursor is in." splice)
(define-frame-structural :lisp-split "C-c S"
  "Split the list, or the string, the cursor is in into two." split)
(define-frame-structural :lisp-join "C-c j"
  "Join the two lists, or strings, either side of the cursor." join)


;;; Comments

(defun line-start (text line)
  "Return where line number LINE, counted from 0, starts in TEXT, or the
end of TEXT when there are fewer lines."
  (let ((at 0))
    (dotimes (n line at)
      (declare (ignorable n))
      (let ((stop (position #\Newline text :start at)))
        (setf at (if stop (1+ stop) (return (length text))))))))

(define-command :lisp-comment-lines (view)
  "Comment the line the cursor is in, and go to the next, or comment the
lines of the region, or take the comments away when they are comments
already."
  (let ((editor (lisp-editor view)))
    (if (null editor)
        :pass
        (let* ((sbuf (editor-buffer editor))
               (text (buffer-string sbuf)))
          (multiple-value-bind (from to) (selection-offsets sbuf)
            (let* ((cursor (cursor-offset sbuf))
                   (edits (comment-edits text (or from cursor)
                                         (or to cursor))))
              (when edits
                (do-edits sbuf edits))
              (give-up-mark editor)
              (unless from
                (place-cursor sbuf
                              (line-start (buffer-string sbuf)
                                          (1+ (count #\Newline text
                                                     :end cursor)))))))
          t))))

(bind-key :editor "C-;" :lisp-comment-lines)
(bind-key :editor "M-;" :lisp-comment-lines)
