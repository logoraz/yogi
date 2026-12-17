(defpackage :yogi/view/gtk/lisp-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*lisp-types*
                #:buffer-kind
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
                #:source-buffer)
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

(defun iter-at (sbuf offset)
  "Return the iterator of SBUF at the character OFFSET."
  (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset) offset)))

(defun buffer-string (sbuf)
  "Return the text of SBUF."
  (gir:property sbuf "text"))

(defun color-buffer (sbuf tags)
  "Color the Lisp in SBUF again, all of it, with TAGS, a list of the kind
of a token and its tag."
  (let ((text (buffer-string sbuf)))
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
                          (color-buffer sbuf tags)
                          nil)))))
      (color-buffer sbuf tags))))

(pushnew 'enter-lisp-mode *source-buffer-functions*)


;;; Evaluating

(defun source-of (view)
  "Return the GtkSource buffer of the text that VIEW shows, when it is
Lisp, and the yogi buffer with it, or NIL."
  (let ((buffer (browser-view-buffer view)))
    (when (and buffer (lisp-buffer-p buffer)
               (gethash buffer (browser-view-editors view)))
      (values (source-buffer buffer) buffer))))

(defun cursor-offset (sbuf)
  "Return the offset of the cursor in SBUF."
  (gir:property sbuf "cursor-position"))

(defun report (frame text)
  "Say TEXT on the status line of FRAME, and keep it in the messages."
  (say frame text)
  (log-message (the-messages-buffer) text))

(defun eval-package (frame)
  "Return the package to evaluate in for the pane of FRAME that is active:
YOGI-USER when it shows the config file, else the one that is."
  (let ((buffer (browser-view-buffer (frame-active frame))))
    (if (and buffer (config-buffer-p buffer))
        (find-package :yogi-user)
        *eval-package*)))

(defun evaluate (frame sbuf start end)
  "Evaluate the text of SBUF from START to END, say what came of it, and
return the text of that. The config file is evaluated in YOGI-USER, the
package it is read in, and the rest where EVAL-TEXT does."
  (let ((text (subseq (buffer-string sbuf) start end))
        (*eval-package* (eval-package frame)))
    (multiple-value-bind (result errorp) (eval-text text)
      (report frame (format nil "~:[=> ~;Error: ~]~A" errorp result))
      result)))

(define-command :eval-last-sexp (frame)
  "Evaluate the form before the cursor, and say what it gave."
  (let ((sbuf (source-of (frame-active frame))))
    (if sbuf
        (multiple-value-bind (start end)
            (last-sexp (buffer-string sbuf) (cursor-offset sbuf))
          (if start
              (evaluate frame sbuf start end)
              (say frame "No form before the cursor")))
        (say frame "Not Lisp"))))

(define-command :eval-defun (view)
  "Evaluate the top level form the cursor is in, and say what it gave."
  (let ((sbuf (source-of view)))
    (if sbuf
        (multiple-value-bind (start end)
            (toplevel-form (buffer-string sbuf) (cursor-offset sbuf))
          (if start
              (progn (evaluate (browser-view-frame view) sbuf start end)
                     t)
              (progn (say (browser-view-frame view) "No form here") t)))
        :pass)))

(define-command :eval-print-last-sexp (view)
  "In the scratch buffer, evaluate the form before the cursor and print
the value after it, on a line of its own, as Lisp Interaction mode does.
Elsewhere it does nothing, and the key is a new line, as it is."
  (let ((sbuf (source-of view)))
    (if (and sbuf (null (text-buffer-path (browser-view-buffer view))))
        (multiple-value-bind (start end)
            (last-sexp (buffer-string sbuf) (cursor-offset sbuf))
          (when start
            (let ((result (evaluate (browser-view-frame view) sbuf
                                    start end)))
              (gir:invoke (sbuf 'insert-at-cursor)
                          (format nil "~%~A~%" result) -1)))
          t)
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
  (let ((sbuf (source-of view)))
    (if (null sbuf)
        :pass
        (let* ((frame (browser-view-frame view))
               (end (cursor-offset sbuf))
               (start (symbol-start (buffer-string sbuf) end))
               (prefix (subseq (buffer-string sbuf) start end))
               (names (complete-symbol prefix))
               (common (common-prefix names)))
          (cond ((null names) (say frame "No completions"))
                ((> (length common) (length prefix))
                 (gir:invoke (sbuf 'delete) (iter-at sbuf start)
                             (iter-at sbuf end))
                 (gir:invoke (sbuf 'insert-at-cursor) common -1)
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

(defun set-indent (sbuf start old new)
  "Give the line of SBUF that starts at the offset START, whose blanks are
OLD characters long, an indent of NEW columns."
  (gir:invoke (sbuf 'delete) (iter-at sbuf start)
              (iter-at sbuf (+ start old)))
  (gir:invoke (sbuf 'insert) (iter-at sbuf start)
              (make-string new :initial-element #\Space) -1))

(defun apply-indents (sbuf indents)
  "Do INDENTS, a list of (START OLD NEW) as LINE-INDENTS gives, in SBUF as
one change, last line first so that the offsets stay right."
  (when indents
    (gir:invoke (sbuf 'begin-user-action))
    (loop :for (start old new) :in (reverse indents)
          :do (set-indent sbuf start old new))
    (gir:invoke (sbuf 'end-user-action))))

(defun selection-offsets (sbuf)
  "Return the start and end offsets of the selection of SBUF, or NIL."
  (let ((bounds (multiple-value-list
                 (gir:invoke (sbuf 'get-selection-bounds)))))
    (when (first bounds)
      (values (gir:invoke ((second bounds) 'get-offset))
              (gir:invoke ((third bounds) 'get-offset))))))

(define-command :indent-line (view)
  "In Lisp, indent the line the cursor is in, or the lines of the region,
by the rules of Emacs, and move the cursor after the indent when it was
in it. In text that is not Lisp the key is left alone."
  (let ((sbuf (source-of view)))
    (if (null sbuf)
        :pass
        (let* ((text (buffer-string sbuf))
               (cursor (cursor-offset sbuf)))
          (multiple-value-bind (from to) (selection-offsets sbuf)
            (let* ((from (or from cursor))
                   (to (if (and to (> to from)
                                (char= #\Newline (char text (1- to))))
                           (1- to)
                           (or to cursor)))
                   (indents (line-indents text from to))
                   (line (let ((p (position #\Newline text :end cursor
                                                          :from-end t)))
                           (if p (1+ p) 0))))
              (apply-indents sbuf indents)
              (let ((own (and (null (selection-offsets sbuf))
                              (find line indents :key #'first))))
                (when own
                  (when (<= cursor (+ line (second own)))
                    (let ((at (iter-at sbuf (+ line (third own)))))
                      (gir:invoke (sbuf 'place-cursor) at))))))
            t)))))

(define-command :newline-and-indent (view)
  "In Lisp, start a new line at the indent that Emacs gives it. In text
that is not Lisp the key is a new line, as it is."
  (let ((sbuf (source-of view)))
    (if (null sbuf)
        :pass
        (progn
          (gir:invoke (sbuf 'begin-user-action))
          (gir:invoke (sbuf 'insert-at-cursor) (string #\Newline) -1)
          (let* ((at (cursor-offset sbuf))
                 (column (indentation (buffer-string sbuf) at)))
            (when (and column (plusp column))
              (gir:invoke (sbuf 'insert-at-cursor)
                          (make-string column :initial-element #\Space)
                          -1)))
          (gir:invoke (sbuf 'end-user-action))
          t))))

(bind-key :editor "Tab" :indent-line)
(bind-key :editor "Return" :newline-and-indent)
