(defpackage :yogi/view/gtk/lisp-edit-view
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-edits
                #:buffer-string
                #:editor-buffer
                #:editor-point)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/lisp
                #:backspace
                #:backward-down-list
                #:backward-sexp
                #:backward-up-list
                #:barf-backward
                #:barf-forward
                #:close-paren
                #:block-comment-edits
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
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-buffer
                #:browser-view-frame)
  (:import-from :yogi/view/gtk/buffer-view
                #:editor-state
                #:emit)
  (:import-from :yogi/view/gtk/editor
                #:*delete-char-hook*
                #:*kill-line-hook*
                #:editor-of
                #:give-up-mark
                #:place-point
                #:select-offsets
                #:selection-offsets)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:say)
  (:import-from :yogi/view/gtk/lisp-mode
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

(in-package :yogi/view/gtk/lisp-edit-view)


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
      (let* ((state (editor-state editor))
             (buffer (editor-buffer state))
             (answer (and (or selected (not (selection-offsets editor)))
                          (funcall function (buffer-string buffer)
                                   (editor-point state)))))
        (when answer
          (destructuring-bind (edits cursor) answer
            (when edits (buffer-edits buffer edits))
            (place-point editor cursor))
          t)))))

(defun kill-by (view function)
  "Kill what FUNCTION gives the start and end of at the cursor in the text
of VIEW, when it is Lisp, to the clipboard. Return true if it did."
  (let ((editor (lisp-editor view)))
    (when editor
      (let* ((state (editor-state editor))
             (region (funcall function
                              (buffer-string (editor-buffer state))
                              (editor-point state))))
        (when region
          (give-up-mark editor)
          (select-offsets editor (second region) (first region))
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

(defun shifted-offset (offset edits)
  "Return where OFFSET is after EDITS, each (AT DELETE INSERT), are done.
Text put in at OFFSET itself goes after it, so that a cursor at the start
of a line stays at the start, before a comment that is put there."
  (+ offset
     (loop :for (at delete insert) :in edits
           :when (< at offset)
             :sum (- (length insert) (min delete (- offset at))))))

(defun after-block-end (edits)
  "Return where the cursor goes when EDITS put a block comment in: right
after the |# that they put in, as the text is then, or NIL when they put
none in."
  (loop :for (at nil insert) :in edits
        :for mark := (search "|#" insert)
        :when mark
          :return (+ (shifted-offset at edits) mark 2)))

(defun comment-text (view function region-end-p)
  "Comment, with FUNCTION, one of COMMENT-EDITS and BLOCK-COMMENT-EDITS,
the line of the cursor in VIEW, or the lines of its region, or take the
comments away when they are comments already. The cursor stays where it
was in the text, before what is put in at it, unless REGION-END-P is true
and there is a region: then it goes to the end of the region. Return
true, or :PASS when VIEW is not Lisp."
  (let ((editor (lisp-editor view)))
    (if (null editor)
        :pass
        (let* ((state (editor-state editor))
               (buffer (editor-buffer state)))
          (multiple-value-bind (from to) (selection-offsets editor)
            (let* ((cursor (editor-point state))
                   (edits (funcall function (buffer-string buffer)
                                   (or from cursor)
                                   (or to cursor))))
              (when edits
                (buffer-edits buffer edits))
              (give-up-mark editor)
              (place-point editor
                           (or (and region-end-p (after-block-end edits))
                               (shifted-offset
                                (if (and region-end-p to) to cursor)
                                edits)))))
          t))))

(define-command :lisp-comment-line (view)
  "Comment the line the cursor is in, or the lines of the region, or take
the comments away. The cursor stays where it is."
  (comment-text view #'comment-edits nil))

(define-command :lisp-comment-block (view)
  "Put the lines of the region, or the line the cursor is in, between #|
and |#, or take those away. The cursor goes after the |#, outside of the
comment, or to the end of the region when they are taken away."
  (comment-text view #'block-comment-edits t))

(define-command :lisp-comment-line-frame (frame)
  "Do what :LISP-COMMENT-LINE does in the active pane of FRAME."
  (comment-text (frame-active frame) #'comment-edits nil)
  t)

(bind-key :editor "C-;" :lisp-comment-line)
(bind-key :editor "M-;" :lisp-comment-block)
(bind-key :frame "C-x C-;" :lisp-comment-line-frame)
