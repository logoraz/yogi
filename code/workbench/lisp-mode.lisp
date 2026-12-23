(defpackage :yogi/workbench/lisp-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-edits
                #:buffer-insert
                #:buffer-string
                #:editor-buffer
                #:editor-point
                #:text-buffer-path
                #:with-change-group)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p)
  (:import-from :yogi/core/lisp
                #:*eval-package*
                #:backspace
                #:backward-down-list
                #:backward-sexp
                #:backward-up-list
                #:barf-backward
                #:barf-forward
                #:block-comment-edits
                #:close-paren
                #:comment-edits
                #:common-prefix
                #:complete-symbol
                #:delete-forward
                #:double-quote
                #:down-list
                #:eval-text
                #:forward-sexp
                #:forward-up-list
                #:indentation
                #:join
                #:kill-line-region
                #:kill-sexp-region
                #:last-sexp
                #:line-indents
                #:open-paren
                #:raise
                #:slurp-backward
                #:slurp-forward
                #:splice
                #:split
                #:toplevel-form
                #:wrap-round)
  (:import-from :yogi/workbench/window
                #:alert
                #:frame-active
                #:pane-buffer
                #:pane-editors
                #:pane-frame
                #:say)
  (:import-from :yogi/workbench/editor
                #:*delete-char-hook*
                #:*kill-line-hook*
                #:editor-of
                #:editor-state
                #:give-up-mark
                #:kill-offsets
                #:place-point
                #:selection-offsets)
  (:import-from :yogi/workbench/faces
                #:*palettes*
                #:define-palette)
  (:export #:lisp-buffer-p)
  (:documentation "The Lisp mode: its colors, evaluation, completion and
indent, and the keys that edit Lisp by its forms.

Lisp in the text of a pane, as Emacs has it. The text
of a Lisp file, and of the scratch buffer, is colored by the palette of
vsclide: purple for definers and macros, gray-blue for the name that is
defined, olive for strings, and so on, with no color for what a theme
colors, as calls and variables. Nothing is set but the colors of tokens.

C-x C-e evaluates the form before the cursor and says what it gave,
C-M-x evaluates the top level form the cursor is in, and C-M-i completes
the symbol before the cursor from the symbols of the running image, as
far as the names agree, or says which there are. Tab indents the line, or
the lines of the region, as Emacs does Lisp, and Return starts the next
line at its indent. In the scratch buffer,
the Lisp Interaction mode, C-j evaluates the form before the cursor and
prints the value after it. All of it happens in the image that yogi runs
in.

Editing Lisp by its structure, as paredit does, and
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

(in-package :yogi/workbench/lisp-mode)


;;; Code:

(defparameter *palette*
  '((:comment . "#707070") (:string . "#b0c870") (:character . "#e8b068")
    (:number . "#e8b068") (:quote . "#b0b0b0") (:reader . "#b0b0b0")
    (:keyword . "#b8d0f8") (:uninterned . "#b0c8f0")
    (:lambda-keyword . "#e8b068") (:special . "#e0a8e8")
    (:definer . "#e0a8e8") (:defined . "#80a8c8")
    (:package-keyword . "#f8d078") (:feature-test . "#e0a8e8")
    (:namespace . "#b8d0f8"))
  "The color of each kind of token of Lisp, as vsclide has them for a dark
theme.")

(defun lisp-buffer-p (buffer)
  "True when the text BUFFER is Lisp: its mode is Lisp, or one built on
it, as the scratch buffer and the config file have."
  (and (buffer-in-mode-p buffer :lisp) t))

;;; Colors

(define-palette :lisp *palette*)
(define-palette :elisp *palette*)
(define-palette :scheme *palette*)

;; The blocks of Lisp in Markdown are colored as Lisp is.
(define-palette
    :markdown
  (remove-duplicates (append (gethash :markdown *palettes*) *palette*)
                     :key #'car :from-end t))


;;; Evaluating

(defun lisp-editor (view)
  "Return the editor of the core for the text that VIEW shows, when it is
Lisp, and the widget that edits it, or NIL."
  (let ((buffer (pane-buffer view)))
    (let ((widget (and (lisp-buffer-p buffer)
                       (gethash buffer (pane-editors view)))))
      (when widget
        (values (editor-state widget) widget)))))

(defun report (frame text)
  "Say TEXT in FRAME as an alert, which is kept in the messages."
  (alert frame text))

(defun eval-package (frame)
  "Return the package to evaluate in for the pane of FRAME that is active:
YOGI-USER when it shows the config file, else the one that is."
  (let ((buffer (pane-buffer (frame-active frame))))
    (if (buffer-in-mode-p buffer :config)
        (find-package :yogi-user)
        *eval-package*)))

(defun evaluate (frame buffer start end)
  "Evaluate the text of BUFFER from START to END, say what came of it, and
return the text of that. The config file is evaluated in YOGI-USER, the
package it is read in, and the rest where EVAL-TEXT does."
  (let ((text (buffer-string buffer start end))
        (*eval-package* (eval-package frame)))
    (multiple-value-bind (result errorp) (eval-text text)
      (report frame (format nil "~:[=> ~;Error: ~]~A" errorp result))
      result)))

(define-command :eval-last-sexp (frame)
  "Evaluate the form before the cursor, and say what it gave."
  (let ((state (lisp-editor (frame-active frame))))
    (if state
        (let ((buffer (editor-buffer state)))
          (multiple-value-bind (start end)
              (last-sexp (buffer-string buffer) (editor-point state))
            (if start
                (evaluate frame buffer start end)
                (say frame "No form before the cursor"))))
        (say frame "Not Lisp"))))

(define-command :eval-defun (view)
  "Evaluate the top level form the cursor is in, and say what it gave."
  (let ((state (lisp-editor view)))
    (if state
        (let ((buffer (editor-buffer state)))
          (multiple-value-bind (start end)
              (toplevel-form (buffer-string buffer) (editor-point state))
            (if start
                (progn (evaluate (pane-frame view) buffer start
                                 end)
                       t)
                (progn (say (pane-frame view) "No form here")
                       t))))
        :pass)))

(define-command :eval-print-last-sexp (view)
  "In the scratch buffer, evaluate the form before the cursor and print
the value after it, on a line of its own, as Lisp Interaction mode does.
Elsewhere it does nothing, and the key is a new line, as it is."
  (let ((state (lisp-editor view)))
    (if (and state (null (text-buffer-path (pane-buffer view))))
        (let ((buffer (editor-buffer state)))
          (multiple-value-bind (start end)
              (last-sexp (buffer-string buffer) (editor-point state))
            (when start
              (let ((result (evaluate (pane-frame view) buffer
                                      start end)))
                (buffer-insert buffer (editor-point state)
                               (format nil "~%~A~%" result))))
            t))
        :pass)))

(bind-key :frame "C-x C-e" :eval-last-sexp)
(bind-key :lisp "C-M-x" :eval-defun)
(bind-key :lisp "C-j" :eval-print-last-sexp)


;;; Completing

(defun symbol-start (text end)
  "Return the start of the symbol in TEXT that ends at END."
  (let ((i end))
    (loop :while (and (> i 0)
                      (not (member (char text (1- i))
                                   '(#\Space #\Tab #\Newline #\( #\)
                                     #\" #\' #\` #\, #\;))))
          :do (decf i))
    i))

(define-command :complete-symbol (view)
  "Complete the symbol before the cursor from the image: as far as the
names agree, and when they do not, say which there are."
  (let ((state (lisp-editor view)))
    (if (null state)
        :pass
        (let* ((frame (pane-frame view))
               (buffer (editor-buffer state))
               (end (editor-point state))
               (start (symbol-start (buffer-string buffer) end))
               (prefix (buffer-string buffer start end))
               (names (complete-symbol prefix))
               (common (common-prefix names)))
          (cond ((null names) (say frame "No completions"))
                ((> (length common) (length prefix))
                 (buffer-edits buffer
                               (list (list start (- end start) common)))
                 (when (null (rest names))
                   (say frame "Sole completion")))
                ((null (rest names)) (say frame "Sole completion"))
                (t (alert frame
                          (format nil "~{~A~^  ~}~:[~; ...~]"
                                  (subseq names 0 (min 12 (length names)))
                                  (> (length names) 12)))))
          t))))

(bind-key :lisp "C-M-i" :complete-symbol)


;;; Indenting

(defun apply-indents (buffer indents)
  "Do INDENTS, a list of (START OLD NEW) as LINE-INDENTS gives, in BUFFER
as one change: the blanks of each line, OLD characters, are put in place
of by NEW blanks."
  (when indents
    (buffer-edits buffer
                  (loop :for (start old new) :in indents
                        :collect (list start old
                                       (make-string
                                        new :initial-element #\Space))))))

(defun indent-width (text line)
  "Return the number of blanks that the line of TEXT starting at LINE
begins with."
  (let ((end (or (position #\Newline text :start line) (length text))))
    (- (or (position-if-not (lambda (c) (member c '(#\Space #\Tab)))
                            text :start line :end end)
           end)
       line)))

(define-command :indent-line (view)
  "In Lisp, indent the line the cursor is in, or the lines of the region,
by the rules of Emacs, and move the cursor after the indent when it was
in it. In text that is not Lisp the key is left alone."
  (multiple-value-bind (state editor) (lisp-editor view)
    (if (null state)
        :pass
        (let* ((buffer (editor-buffer state))
               (text (buffer-string buffer))
               (cursor (editor-point state)))
          (multiple-value-bind (from to) (selection-offsets editor)
            (let* ((from (or from cursor))
                   (to (if (and to (> to from)
                                (char= #\Newline (char text (1- to))))
                           (1- to)
                           (or to cursor)))
                   (indents (line-indents text from to))
                   (line (let ((p (position #\Newline text :end cursor
                                                          :from-end t)))
                           (if p (1+ p) 0))))
              (apply-indents buffer indents)
              (when (null (selection-offsets editor))
                (let* ((own (find line indents :key #'first))
                       (old (if own (second own)
                                (indent-width text line)))
                       (new (if own (third own) old)))
                  (when (<= cursor (+ line old))
                    (place-point editor (+ line new))))))
            t)))))

(define-command :newline-and-indent (view)
  "In Lisp, start a new line at the indent that Emacs gives it. In text
that is not Lisp the key is a new line, as it is."
  (let ((state (lisp-editor view)))
    (if (null state)
        :pass
        (let ((buffer (editor-buffer state)))
          (with-change-group (buffer)
            (buffer-insert buffer (editor-point state)
                           (string #\Newline))
            (let ((column (indentation (buffer-string buffer)
                                       (editor-point state))))
              (when (and column (plusp column))
                (buffer-insert buffer (editor-point state)
                               (make-string column
                                            :initial-element #\Space)))))
          t))))

(bind-key :lisp "Tab" :indent-line)
(bind-key :lisp "Return" :newline-and-indent)


;;; Lisp Edit View

(defun lisp-widget (view)
  "Return the widget that edits the text of VIEW when that is Lisp, or
NIL."
  (let ((buffer (pane-buffer view)))
    (and (lisp-buffer-p buffer) (editor-of view))))

(defun act (view function &optional (selected t))
  "Do what FUNCTION asks for at the cursor in the text of VIEW, when it is
Lisp: the edits, and then where the cursor goes. With SELECTED false
nothing is done while text is selected. Return true if anything was done."
  (let ((editor (lisp-widget view)))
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
of VIEW, when it is Lisp, onto the kill ring. Return true if it did."
  (let ((editor (lisp-widget view)))
    (when editor
      (let* ((state (editor-state editor))
             (region (funcall function
                              (buffer-string (editor-buffer state))
                              (editor-point state))))
        (when region
          (kill-offsets editor (first region) (second region))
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
     (bind-key :lisp ,keys ,name)))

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

(bind-key :lisp "C-M-k" :lisp-kill-sexp)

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
  (let ((editor (lisp-widget view)))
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

(bind-key :lisp "C-;" :lisp-comment-line)
(bind-key :lisp "M-;" :lisp-comment-block)
(bind-key :frame "C-x C-;" :lisp-comment-line-frame)
