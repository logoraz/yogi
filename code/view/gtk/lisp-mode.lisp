(defpackage :yogi/view/gtk/lisp-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*lisp-types*
                #:buffer-edits
                #:buffer-insert
                #:buffer-kind
                #:buffer-string
                #:editor-buffer
                #:editor-point
                #:with-change-group
                #:log-message
                #:text-buffer-path
                #:the-messages-buffer)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/lisp
                #:common-prefix
                #:complete-symbol
                #:*eval-package*
                #:eval-text
                #:indentation
                #:last-sexp
                #:line-indents
                #:scan
                #:toplevel-form)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-buffer
                #:browser-view-editors
                #:browser-view-frame)
  (:import-from :yogi/view/gtk/buffer-view
                #:*source-buffer-functions*
                #:editor-state
                #:iter-at)
  (:import-from :yogi/view/gtk/editor
                #:place-point
                #:selection-offsets)
  (:import-from :yogi/view/gtk/config
                #:config-buffer-p)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:say)
  (:export #:lisp-buffer-p)
  (:documentation "Lisp in the text of a pane, as Emacs has it. The text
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
in."))

(in-package :yogi/view/gtk/lisp-mode)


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
  "True when the text BUFFER is Lisp: the scratch buffer, or a file of a
type of Lisp."
  (and (eq (buffer-kind buffer) :text)
       (let ((path (text-buffer-path buffer)))
         (or (null path)
             (member (pathname-type path) *lisp-types*
                     :test #'equalp)))))

(defun make-tags (sbuf)
  "Add a tag for each kind of token to SBUF, and return a list of the
kind and its tag for each."
  (let ((gtk (gir:require-namespace "Gtk" "4.0"))
        (table (gir:invoke (sbuf 'get-tag-table))))
    (loop :for (kind . color) :in *palette*
          :collect (let ((tag (gir:invoke (gtk "TextTag" 'new) nil)))
                     (setf (gir:property tag "foreground") color)
                     (gir:invoke (table 'add) tag)
                     (cons kind tag)))))

(defun color-buffer (buffer sbuf tags)
  "Color the Lisp of BUFFER in SBUF again, all of it, with TAGS, a list of
the kind of a token and its tag."
  (let ((text (buffer-string buffer)))
    (gir:invoke (sbuf 'remove-all-tags)
                (iter-at sbuf 0) (iter-at sbuf (length text)))
    (loop :for (start end kind) :in (scan text)
          :for tag := (cdr (assoc kind tags))
          :when tag
            :do (gir:invoke (sbuf 'apply-tag) tag
                            (iter-at sbuf start) (iter-at sbuf end)))))

(defun enter-lisp-mode (buffer sbuf)
  "Give SBUF, the GtkSource buffer of BUFFER, the colors of Lisp when
BUFFER is Lisp, and keep them as it changes: when the main loop is idle,
once for any number of changes before then."
  (when (lisp-buffer-p buffer)
    (let ((tags (make-tags sbuf))
          (pending nil))
      (gir:invoke (sbuf 'set-highlight-syntax) nil)
      (gtk:connect sbuf "changed"
                   (lambda (changed)
                     (declare (ignore changed))
                     (unless pending
                       (setf pending t)
                       (glib:idle-add
                        (lambda ()
                          (setf pending nil)
                          (color-buffer buffer sbuf tags)
                          nil)))))
      (color-buffer buffer sbuf tags))))

(pushnew 'enter-lisp-mode *source-buffer-functions*)


;;; Evaluating

(defun lisp-editor (view)
  "Return the editor of the core for the text that VIEW shows, when it is
Lisp, and the widget that edits it, or NIL."
  (let ((buffer (browser-view-buffer view)))
    (let ((widget (and (lisp-buffer-p buffer)
                       (gethash buffer (browser-view-editors view)))))
      (when widget
        (values (editor-state widget) widget)))))

(defun report (frame text)
  "Say TEXT on the status line of FRAME, and keep it in the messages."
  (say frame text)
  (log-message (the-messages-buffer) text))

(defun eval-package (frame)
  "Return the package to evaluate in for the pane of FRAME that is active:
YOGI-USER when it shows the config file, else the one that is."
  (let ((buffer (browser-view-buffer (frame-active frame))))
    (if (and (eq (buffer-kind buffer) :text) (config-buffer-p buffer))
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
                (progn (evaluate (browser-view-frame view) buffer start
                                 end)
                       t)
                (progn (say (browser-view-frame view) "No form here")
                       t))))
        :pass)))

(define-command :eval-print-last-sexp (view)
  "In the scratch buffer, evaluate the form before the cursor and print
the value after it, on a line of its own, as Lisp Interaction mode does.
Elsewhere it does nothing, and the key is a new line, as it is."
  (let ((state (lisp-editor view)))
    (if (and state (null (text-buffer-path (browser-view-buffer view))))
        (let ((buffer (editor-buffer state)))
          (multiple-value-bind (start end)
              (last-sexp (buffer-string buffer) (editor-point state))
            (when start
              (let ((result (evaluate (browser-view-frame view) buffer
                                      start end)))
                (buffer-insert buffer (editor-point state)
                               (format nil "~%~A~%" result))))
            t))
        :pass)))

(bind-key :frame "C-x C-e" :eval-last-sexp)
(bind-key :editor "C-M-x" :eval-defun)
(bind-key :editor "C-j" :eval-print-last-sexp)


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
        (let* ((frame (browser-view-frame view))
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
                (t (say frame
                        (format nil "~{~A~^  ~}~:[~; ...~]"
                                (subseq names 0 (min 12 (length names)))
                                (> (length names) 12)))))
          t))))

(bind-key :editor "C-M-i" :complete-symbol)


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

(bind-key :editor "Tab" :indent-line)
(bind-key :editor "Return" :newline-and-indent)
