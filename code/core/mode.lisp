(defpackage :yogi/core/mode
  (:use :cl)
  (:import-from :yogi/core/undo
                #:record-undo)
  (:import-from :yogi/core/custom
                #:check-setting
                #:define-setting
                #:setting)
  (:import-from :yogi/core/keymap
                #:define-keymap
                #:find-keymap)
  (:import-from :yogi/core/buffer
                #:*lisp-types*
                #:*mode-hooks-function*
                #:buffer-explicit-mode
                #:buffer-kind
                #:buffer-locals
                #:scratch-buffer
                #:text-buffer-path)
  (:export #:mode
           #:open-in-yogi-p
           #:define-mode
           #:find-mode
           #:mode-names
           #:mode-name
           #:mode-label
           #:mode-parent
           #:mode-chain
           #:mode-keymaps
           #:mode-lexer
           #:path-lexer-name
           #:mode-derived-p
           #:add-mode-hook
           #:remove-mode-hook
           #:mode-setting
           #:reset-mode-setting
           #:buffer-mode
           #:set-buffer-mode
           #:buffer-in-mode-p
           #:buffer-setting
           #:buffer-setting-source
           #:buffer-local-p
           #:reset-buffer-setting)
  (:documentation "What kind of text a buffer holds, and the settings
that are its own.

A mode is what Emacs calls a major mode: a name and a label for it, the
mode it is built on, a test that tells which buffers are in it, the
keymap that is added to the keys of the editor while a buffer is in it,
the functions to call after each change of such a buffer, and a value for
the settings that are not what everything else has. A mode built on
another has all of what that one has, and may change it. DEFINE-MODE
makes one; the mode of a buffer is the last defined whose test it passes,
unless one was chosen for it with SET-BUFFER-MODE.

A setting has the value of the buffer if the buffer was given one, else
that of its mode, or of the mode it is built on, else the one it has for
all, as SETTING gives it. So the setting :WORD-WRAP may be on for
Markdown, off for everything else, and be turned off for one Markdown
buffer, and each of the three can change on its own. Nothing here needs a
window; the view reads these values and shows them."))

(in-package :yogi/core/mode)

;;; Code:


;;; The settings of editing

(define-setting :tab-width 8
  :type '(integer 1 32) :kind :config
  :documentation "How many columns wide a tab character is shown.")

(define-setting :indent-width 2
  :type '(integer 1 32) :kind :config
  :documentation "How many columns one step of indenting is.")

(define-setting :indent-with-tabs nil
  :type 'boolean :kind :config
  :documentation "True to indent with tab characters, false to indent
with spaces.")

(define-setting :word-wrap nil
  :type 'boolean :kind :config
  :documentation "True to wrap a line that is longer than the window at
the word that does not fit, false to let it run on.")

(define-setting :line-numbers t
  :type 'boolean :kind :config
  :documentation "True to number the lines in the margin of a text.")

(define-setting :scroll-beyond-last-line t
  :type 'boolean :kind :config
  :documentation "True to leave blank room under the last line of a text,
as high as the window, so that the last line can be scrolled up to the top
and the text does not move when the window is made higher or lower. False
to stop the scrolling at the end of the text.")

(define-setting :fill-column 80
  :type '(integer 10 1000) :kind :config
  :documentation "The column that a line is filled to, which is shown by
a line in the margin when :SHOW-FILL-COLUMN is true.")

(define-setting :auto-fill nil
  :type 'boolean :kind :config
  :documentation "True to break a line at the fill column as it is typed,
which is hard wrapping, in comments and docstrings for Lisp.")

(define-setting :fill-style :text
  :type '(member :text :markdown :lisp) :kind :config
  :documentation "What a paragraph is, when a line is broken or M-q fills
it: of plain text, of Markdown, or of Lisp, which fills comments and
docstrings.")

(define-setting :show-fill-column nil
  :type 'boolean :kind :config
  :documentation "True to show a line at the fill column.")

(define-setting :max-colored-line 10000
  :type '(integer 100 1000000) :kind :config
  :documentation "The longest line, in characters, that is colored. A
longer one is left plain, so that a text of a few huge lines is as quick
to open and to edit as any other.")

(define-setting :max-wrapped-line 10000
  :type '(integer 100 1000000) :kind :config
  :documentation "The longest line, in characters, that a text may have and
still be wrapped at the window when :WORD-WRAP is true. A text with a longer
one is not wrapped, as wrapping a huge line makes everything slow.")


;;; Modes

(defclass mode ()
  ((name :initarg :name :reader mode-name :type keyword
         :documentation "What the mode is called, a keyword.")
   (label :initarg :label :accessor mode-label :type string
          :documentation "The words that say which mode it is, as a status
line has them.")
   (parent :initarg :parent :accessor %mode-parent
           :documentation "The name of the mode this one is built on, or
NIL.")
   (match :initarg :match :accessor mode-match
          :documentation "NIL, or a function of a buffer that is true when
the buffer is in this mode if no mode was chosen for it.")
   (keymap :initarg :keymap :accessor mode-keymap
           :documentation "The name of the keymap that works in the buffers
of this mode, or NIL.")
   (lexer :initarg :lexer :initform nil :accessor %mode-lexer
          :documentation "The name of the lexer that reads the text of
this mode for colors, as YOGI/CORE/HIGHLIGHT has them, or NIL.")
   (hooks :initform '() :accessor mode-hooks
          :documentation "The functions called after each change of a
buffer in this mode.")
   (settings :initform (make-hash-table :test #'eq)
             :reader mode-settings
             :documentation "The settings this mode has a value for, by
name."))
  (:documentation "A kind of text, with its own keys, hooks and settings."))

(defmethod print-object ((mode mode) stream)
  (print-unreadable-object (mode stream :type t)
    (format stream "~S" (mode-name mode))))

(defvar *modes* '()
  "The modes there are, the last defined first, which is the order they
are tried in.")

(defun find-mode (name)
  "Return the mode called NAME, or the mode itself when it is one, or NIL
when there is none."
  (if (typep name 'mode)
      name
      (find name *modes* :key #'mode-name)))

(defun mode-names ()
  "Return the names of the modes, in the order they were defined."
  (reverse (mapcar #'mode-name *modes*)))

(defun define-mode (name &key (label (string-capitalize name)) parent match
                           keymap lexer)
  "Define the mode NAME, a keyword, whose LABEL is the words that name it,
built on the mode called PARENT, which must be there. MATCH is a function
of a buffer that is true when the buffer is in this mode, and KEYMAP the
name of a keymap, made if it is not there, whose keys work in its
buffers, and LEXER the name of the lexer that colors them. Defining a
mode again changes what it was and keeps its hooks and settings. Return
the mode."
  (check-type name keyword)
  (when (and parent (null (find-mode parent)))
    (error "There is no mode ~S to build ~S on." parent name))
  (when keymap
    (define-keymap keymap (format nil "Keys for ~A. The context is the view ~
of the pane." label)))
  (let ((old (find-mode name)))
    (cond (old
           (let ((was (list (mode-label old) (%mode-parent old)
                            (mode-match old) (mode-keymap old)
                            (%mode-lexer old))))
             (record-undo (lambda ()
                            (setf (mode-label old) (first was)
                                  (%mode-parent old) (second was)
                                  (mode-match old) (third was)
                                  (mode-keymap old) (fourth was)
                                  (%mode-lexer old) (fifth was)))))
           (setf (mode-label old) label
                 (%mode-parent old) parent
                 (mode-match old) match
                 (mode-keymap old) keymap
                 (%mode-lexer old) lexer)
           old)
          (t
           (let ((mode (make-instance 'mode :name name :label label
                                            :parent parent :match match
                                            :keymap keymap :lexer lexer)))
             (push mode *modes*)
             (record-undo (lambda ()
                            (setf *modes* (remove mode *modes*))))
             mode)))))

(defun mode-parent (mode)
  "Return the mode that MODE is built on, or NIL."
  (let ((mode (find-mode mode)))
    (and mode (%mode-parent mode) (find-mode (%mode-parent mode)))))

(defun mode-chain (mode)
  "Return MODE and the modes it is built on, the nearest first."
  (loop :for each := (find-mode mode) :then (mode-parent each)
        :while each
        :collect each))

(defun mode-derived-p (mode name)
  "True when MODE is the mode called NAME, or is built on it."
  (and (find-mode name)
       (member (find-mode name) (mode-chain mode)) t))

(defun mode-keymaps (mode)
  "Return the keymaps that work in a buffer in MODE, the nearest mode
first."
  (loop :for each :in (mode-chain mode)
        :when (mode-keymap each)
          :collect (find-keymap (mode-keymap each))))

(defun mode-lexer (mode)
  "Return the name of the lexer that colors the text of MODE, which is the
one of the nearest mode that has one, or NIL."
  (loop :for each :in (mode-chain mode)
        :when (%mode-lexer each)
          :return (%mode-lexer each)))

(defun add-mode-hook (mode function)
  "Have FUNCTION called after each change of a buffer in MODE, or in a
mode built on it, with the buffer, the start of the change, the text that
was taken out, the text that was put in and the origin, as the hooks of a
buffer are. Return FUNCTION."
  (let ((mode (find-mode mode)))
    (check-type mode mode)
    (unless (member function (mode-hooks mode))
      (push function (mode-hooks mode))
      (record-undo (lambda ()
                     (setf (mode-hooks mode)
                           (remove function (mode-hooks mode))))))
    function))

(defun remove-mode-hook (mode function)
  "Stop calling FUNCTION after the changes of the buffers in MODE."
  (let ((mode (find-mode mode)))
    (check-type mode mode)
    (setf (mode-hooks mode) (remove function (mode-hooks mode)))
    nil))


;;; The mode of a buffer

(defun buffer-mode (buffer)
  "Return the mode of BUFFER: the one chosen for it, else the last defined
whose test it passes, or NIL when it is in none, as a directory is."
  (or (buffer-explicit-mode buffer)
      (find-if (lambda (mode)
                 (and (mode-match mode) (funcall (mode-match mode) buffer)))
               *modes*)))

(defun set-buffer-mode (buffer mode)
  "Choose MODE, a mode or its name, for BUFFER, or NIL to let what it
holds tell. Return the mode it has now."
  (let ((found (and mode (find-mode mode))))
    (when (and mode (null found))
      (error "There is no mode ~S." mode))
    (setf (buffer-explicit-mode buffer) found)
    (buffer-mode buffer)))

(defun buffer-in-mode-p (buffer name)
  "True when BUFFER is in the mode called NAME, or in one built on it."
  (let ((mode (buffer-mode buffer)))
    (and mode (mode-derived-p mode name))))

(defun buffer-mode-hooks (buffer)
  "Return the hooks of the mode of BUFFER and of the modes it is built
on, those of the farthest first, and each in the order it was added."
  (let ((mode (buffer-mode buffer)))
    (and mode
         (loop :for each :in (reverse (mode-chain mode))
               :append (reverse (mode-hooks each))))))

(setf *mode-hooks-function* #'buffer-mode-hooks)


;;; Settings of a mode and of a buffer

(defun mode-setting (mode name)
  "Return the value that MODE has for the setting NAME, and true, or the
value of the mode it is built on; else NIL and false, which is to say it
has none."
  (dolist (each (mode-chain mode) (values nil nil))
    (multiple-value-bind (value found) (gethash name (mode-settings each))
      (when found
        (return (values value t))))))

(defun (setf mode-setting) (value mode name)
  "Make VALUE the value of the setting NAME for the buffers of MODE, a
mode or its name. Signal an error when there is no such setting or mode,
or VALUE is not of its type."
  (let ((found (find-mode mode)))
    (unless found
      (error "There is no mode ~S." mode))
    (check-setting name value)
    (setf (gethash name (mode-settings found)) value)))

(defun reset-mode-setting (mode name)
  "Take away the value that MODE has of its own for the setting NAME, so
that it has the one of the mode it is built on, or the one for all."
  (let ((found (find-mode mode)))
    (unless found
      (error "There is no mode ~S." mode))
    (remhash name (mode-settings found))
    nil))

(defun buffer-local-p (buffer name)
  "True when BUFFER has a value of its own for the setting NAME."
  (let ((locals (buffer-locals buffer)))
    (and locals (nth-value 1 (gethash name locals)))))

(defun buffer-setting-source (buffer name)
  "Return where the value of the setting NAME in BUFFER comes from: :BUFFER,
:MODE or :GLOBAL."
  (cond ((buffer-local-p buffer name) :buffer)
        ((and (buffer-mode buffer)
              (nth-value 1 (mode-setting (buffer-mode buffer) name)))
         :mode)
        (t :global)))

(defun buffer-setting (buffer name)
  "Return the value of the setting NAME in BUFFER: the one it was given,
else that of its mode, else the one it has for all. Signal an error when
there is no such setting."
  (let ((locals (buffer-locals buffer)))
    (multiple-value-bind (value found)
        (if locals (gethash name locals) (values nil nil))
      (if found
          value
          (multiple-value-bind (value found)
              (let ((mode (buffer-mode buffer)))
                (if mode (mode-setting mode name) (values nil nil)))
            (if found value (setting name)))))))

(defun (setf buffer-setting) (value buffer name)
  "Give BUFFER the value VALUE for the setting NAME, whatever its mode or
the others have. Signal an error when there is no such setting, or VALUE
is not of its type."
  (check-setting name value)
  (unless (buffer-locals buffer)
    (setf (buffer-locals buffer) (make-hash-table :test #'eq)))
  (setf (gethash name (buffer-locals buffer)) value))

(defun reset-buffer-setting (buffer name)
  "Take the value of its own that BUFFER has for the setting NAME away, so
that it has the one of its mode, or the one for all."
  (check-setting name (setting name))
  (when (buffer-locals buffer)
    (remhash name (buffer-locals buffer)))
  nil)


;;; The modes of yogi

(define-mode :text :label "Text"
  :match (lambda (buffer) (eq (buffer-kind buffer) :text)))

(define-mode :lisp :label "Lisp" :parent :text :keymap :lisp
  :lexer :lisp
  :match (lambda (buffer)
           (and (eq (buffer-kind buffer) :text)
                (let ((path (text-buffer-path buffer)))
                  (and path
                       (member (pathname-type path) *lisp-types*
                               :test #'equalp)
                       t)))))

(defvar *markdown-types* '("md" "markdown" "mkd")
  "The file types, without the dot, of Markdown.")

(define-mode :markdown :label "Markdown" :parent :text :keymap :markdown
  :lexer :markdown
  :match (lambda (buffer)
           (and (eq (buffer-kind buffer) :text)
                (let ((path (text-buffer-path buffer)))
                  (and path
                       (member (pathname-type path) *markdown-types*
                               :test #'equalp)
                       t)))))

(defvar *html-types* '("html" "htm" "xhtml")
  "The file types, without the dot, of HTML.")

(defvar *css-types* '("css")
  "The file types, without the dot, of style sheets.")

(defvar *elisp-types* '("el")
  "The types of the files of Emacs Lisp.")

(defvar *scheme-types* '("scm" "ss" "sld" "sls")
  "The types of the files of Scheme.")

(defun path-type-matcher (types)
  "Return a function of a buffer that is true for a text whose file has
one of TYPES, the symbol of a list."
  (lambda (buffer)
    (and (eq (buffer-kind buffer) :text)
         (let ((path (text-buffer-path buffer)))
           (and path
                (member (pathname-type path) (symbol-value types)
                        :test #'equalp)
                t)))))

(define-mode :html :label "HTML" :parent :text
  :match (path-type-matcher '*html-types*))

(define-mode :css :label "CSS" :parent :text
  :match (path-type-matcher '*css-types*))

(define-mode :elisp :label "Emacs Lisp" :parent :lisp :lexer :elisp
  :match (path-type-matcher '*elisp-types*))

(define-mode :scheme :label "Scheme" :parent :lisp :lexer :scheme
  :match (path-type-matcher '*scheme-types*))

(defun path-lexer-name (path)
  "Return the name of the lexer that colors the file at PATH by its type,
as a buffer of it would be, or NIL when it has none."
  (let ((type (and path (pathname-type (pathname path)))))
    (flet ((is (types)
             (member type types :test #'equalp)))
      (cond ((null type) nil)
            ((is *elisp-types*) :elisp)
            ((is *scheme-types*) :scheme)
            ((is *lisp-types*) :lisp)
            ((is *markdown-types*) :markdown)))))

(define-mode :lisp-interaction :label "Lisp Interaction" :parent :lisp
  :match (lambda (buffer)
           (and (typep buffer 'scratch-buffer)
                (null (text-buffer-path buffer)))))


;;; What the modes set

(setf (mode-setting :text :auto-fill) t
      (mode-setting :lisp :fill-style) :lisp
      (mode-setting :markdown :fill-style) :markdown)


;;; The files that yogi opens itself

(define-setting :open-types
    (append *lisp-types* *markdown-types* *elisp-types* *scheme-types*
            *html-types* *css-types*
            '("txt" "text" "org" "sexp" "json" "toml" "yaml" "yml"
              "ini" "conf" "cfg" "sh" "bash" "py" "c" "h" "cpp" "hpp"
              "js" "ts" "rs" "go" "log"))
  :type 'list :kind :config
  :documentation "The types of the files, such as \"md\", that a double
click or Return in a listing opens in yogi, as text. Any other file goes
to the program that the desktop has chosen for it.")

(defun open-in-yogi-p (path)
  "True when the file at PATH is of a type that yogi opens itself, as the
setting :OPEN-TYPES says."
  (let ((type (pathname-type (pathname path))))
    (and (stringp type)
         (member type (setting :open-types) :test #'string-equal)
         t)))
