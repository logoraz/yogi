(defpackage :yogi-tests/core/mode
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-insert
                #:make-scratch-buffer
                #:make-text-buffer
                #:the-scratch-buffer)
  (:import-from :yogi/core/highlight
                #:find-lexer)
  (:import-from :yogi/core/custom
                #:reset-setting
                #:setting)
  (:import-from :yogi/core/mode
                #:add-mode-hook
                #:buffer-in-mode-p
                #:buffer-local-p
                #:buffer-mode
                #:buffer-setting
                #:buffer-setting-source
                #:define-mode
                #:find-mode
                #:mode-chain
                #:mode-derived-p
                #:mode-keymaps
                #:mode-lexer
                #:mode-label
                #:mode-name
                #:mode-names
                #:open-in-yogi-p
                #:mode-setting
                #:remove-mode-hook
                #:reset-buffer-setting
                #:reset-mode-setting
                #:set-buffer-mode)
  (:documentation "Tests for YOGI/CORE/MODE."))

(in-package :yogi-tests/core/mode)

;;; Code:

(in-suite core-suite)

(defun label (buffer)
  "Return the label of the mode of BUFFER, or NIL."
  (let ((mode (buffer-mode buffer)))
    (and mode (mode-label mode))))

(defmacro with-clean-settings (&body body)
  "Do BODY, and put the setting :WORD-WRAP and the mode settings of :TEXT
and :LISP back as they were."
  `(unwind-protect (progn ,@body)
     (reset-setting :word-wrap)
     (reset-setting :fill-column)
     (reset-mode-setting :text :word-wrap)
     (reset-mode-setting :lisp :word-wrap)
     (reset-mode-setting :text :fill-column)))

(test the-mode-is-told-by-the-file
  "The scratch buffer is Lisp Interaction, a Lisp file is Lisp, and any
other text is Text."
  (let ((*buffers* '()))
    (is (string= "Lisp Interaction" (label (the-scratch-buffer))))
    (is (string= "Lisp" (label (make-text-buffer "/tmp/a.lisp"))))
    (is (string= "Lisp" (label (make-text-buffer "/tmp/a.ASD"))))
    (is (string= "Text" (label (make-text-buffer "/tmp/a.txt"))))))

(test modes-are-built-on-modes
  "Lisp Interaction is built on Lisp, which is built on Text."
  (let ((mode (find-mode :lisp-interaction)))
    (is (equal '(:lisp-interaction :lisp :text)
               (mapcar #'mode-name (mode-chain mode))))
    (is (mode-derived-p mode :text))
    (is (not (mode-derived-p :text :lisp)))
    (is (buffer-in-mode-p (make-scratch-buffer) :lisp))
    (is (buffer-in-mode-p (make-text-buffer "/tmp/a.lisp") :text))
    (is (not (buffer-in-mode-p (make-text-buffer "/tmp/a.txt") :lisp)))))

(test a-mode-chosen-for-a-buffer-wins
  "SET-BUFFER-MODE chooses a mode, and NIL lets the file tell again."
  (let ((buffer (make-text-buffer "/tmp/a.txt")))
    (is (eq :lisp (mode-name (set-buffer-mode buffer :lisp))))
    (is (buffer-in-mode-p buffer :lisp))
    (is (eq :text (mode-name (set-buffer-mode buffer nil))))
    (signals error (set-buffer-mode buffer :no-such-mode))))

(test the-last-mode-defined-is-tried-first
  "A mode defined later that matches takes the buffer from the others, and
defining it again changes it in place."
  (let ((mode (define-mode :test-notes :label "Notes" :parent :text
                :match (lambda (buffer)
                         (declare (ignore buffer))
                         t))))
    (unwind-protect
         (let ((buffer (make-text-buffer "/tmp/a.lisp")))
           (is (eq mode (buffer-mode buffer)))
           (is (eq mode (define-mode :test-notes :label "Notes"
                          :parent :text :match nil)))
           (is (eq :lisp (mode-name (buffer-mode buffer))))
           (is (= 1 (count :test-notes (mode-names)))))
      (setf yogi/core/mode::*modes*
            (remove :test-notes yogi/core/mode::*modes*
                    :key #'mode-name)))))

(test a-mode-needs-the-mode-it-is-built-on
  "Building a mode on one that is not there is an error."
  (signals error (define-mode :test-orphan :parent :no-such-mode)))

(test the-room-under-the-last-line-is-on-by-default
  "As in VS Code, a text can be scrolled past its last line, until the
setting says it cannot."
  (with-clean-settings
    (let ((buffer (make-text-buffer "/tmp/a.lisp")))
      (is (eq t (buffer-setting buffer :scroll-beyond-last-line)))
      (setf (setting :scroll-beyond-last-line) nil)
      (is (null (buffer-setting buffer :scroll-beyond-last-line))))))

(test a-setting-is-the-buffer-then-the-mode-then-all
  "The value is the buffer's own when it has one, else the mode's, else
the one for all, and each can be taken away."
  (with-clean-settings
    (let ((buffer (make-text-buffer "/tmp/a.lisp")))
      (is (null (buffer-setting buffer :word-wrap)))
      (is (eq :global (buffer-setting-source buffer :word-wrap)))
      (setf (setting :word-wrap) t)
      (is (eq t (buffer-setting buffer :word-wrap)))
      (setf (mode-setting :text :word-wrap) nil)
      (is (null (buffer-setting buffer :word-wrap)))
      (is (eq :mode (buffer-setting-source buffer :word-wrap)))
      (setf (mode-setting :lisp :word-wrap) t)
      (is (eq t (buffer-setting buffer :word-wrap)))
      (setf (buffer-setting buffer :word-wrap) nil)
      (is (null (buffer-setting buffer :word-wrap)))
      (is (buffer-local-p buffer :word-wrap))
      (is (eq :buffer (buffer-setting-source buffer :word-wrap)))
      (reset-buffer-setting buffer :word-wrap)
      (is (not (buffer-local-p buffer :word-wrap)))
      (is (eq t (buffer-setting buffer :word-wrap))))))

(test a-mode-takes-the-setting-of-the-mode-it-is-built-on
  "Lisp has the value that Text has, unless it has its own."
  (with-clean-settings
    (let ((buffer (make-text-buffer "/tmp/a.lisp"))
          (other (make-text-buffer "/tmp/a.txt")))
      (setf (mode-setting :text :fill-column) 60)
      (is (= 60 (buffer-setting buffer :fill-column)))
      (is (= 60 (buffer-setting other :fill-column)))
      (setf (mode-setting :lisp :fill-column) 100)
      (is (= 100 (buffer-setting buffer :fill-column)))
      (is (= 60 (buffer-setting other :fill-column)))
      (reset-mode-setting :lisp :fill-column)
      (is (= 60 (buffer-setting buffer :fill-column)))
      (is (= 80 (setting :fill-column))))))

(test the-settings-of-one-buffer-are-its-own
  "A value given to one buffer is not seen in another."
  (with-clean-settings
    (let ((one (make-text-buffer "/tmp/a.txt"))
          (two (make-text-buffer "/tmp/b.txt")))
      (setf (buffer-setting one :word-wrap) t)
      (is (eq t (buffer-setting one :word-wrap)))
      (is (null (buffer-setting two :word-wrap)))
      (is (not (buffer-local-p two :word-wrap))))))

(test settings-are-checked
  "A name that is no setting, or a value of the wrong type, is an error."
  (let ((buffer (make-text-buffer "/tmp/a.txt")))
    (signals error (buffer-setting buffer :no-such-setting))
    (signals error (setf (buffer-setting buffer :word-wrap) 3))
    (signals error (setf (buffer-setting buffer :tab-width) 0))
    (signals error (setf (mode-setting :text :fill-column) :wide))
    (signals error (reset-buffer-setting buffer :no-such-setting))
    (is (= 8 (buffer-setting buffer :tab-width)))
    (is (= 2 (buffer-setting buffer :indent-width)))
    (is (eq t (buffer-setting buffer :line-numbers)))))

(test a-directory-has-no-mode
  "A buffer that is not a text is in no mode, and has the settings for
all."
  (let ((buffer (yogi/core/dired:make-directory-buffer
                 :location "/tmp/")))
    (is (null (buffer-mode buffer)))
    (is (not (buffer-in-mode-p buffer :text)))
    (is (eq t (buffer-setting buffer :line-numbers)))))

(test a-mode-has-hooks-for-the-changes-of-its-buffers
  "A hook of a mode is called after a change of a buffer in it, and of
one in a mode built on it, but not of another buffer."
  (let* ((seen '())
         (lisp (make-text-buffer "/tmp/a.lisp"))
         (text (make-text-buffer "/tmp/a.txt"))
         (hook (lambda (buffer start deleted inserted origin)
                 (push (list (yogi/core/buffer:buffer-name buffer) start
                             deleted inserted origin)
                       seen))))
    (add-mode-hook :lisp hook)
    (unwind-protect
         (progn
           (buffer-insert lisp 0 "(a)")
           (buffer-insert text 0 "b")
           (is (equal '(("a.lisp" 0 "" "(a)" :program)) seen))
           (remove-mode-hook :lisp hook)
           (buffer-insert lisp 0 "c")
           (is (= 1 (length seen))))
      (remove-mode-hook :lisp hook))))

(test the-hooks-of-a-parent-mode-run-before-those-of-its-child
  "The hooks of Text are called before those of Lisp, each in the order
it was added."
  (let* ((order '())
         (buffer (make-text-buffer "/tmp/a.lisp"))
         (a (lambda (&rest changes) (declare (ignore changes))
              (push :text-1 order)))
         (b (lambda (&rest changes) (declare (ignore changes))
              (push :lisp order)))
         (c (lambda (&rest changes) (declare (ignore changes))
              (push :text-2 order))))
    (add-mode-hook :lisp b)
    (add-mode-hook :text a)
    (add-mode-hook :text c)
    (unwind-protect
         (progn
           (buffer-insert buffer 0 "x")
           (is (equal '(:text-1 :text-2 :lisp) (reverse order))))
      (remove-mode-hook :lisp b)
      (remove-mode-hook :text a)
      (remove-mode-hook :text c))))

(test a-mode-with-a-keymap-has-it
  "The keymaps of Lisp Interaction are those of its chain."
  (is (equal '(:lisp)
             (mapcar #'yogi/core/keymap::keymap-name
                     (mode-keymaps :lisp-interaction))))
  (is (null (mode-keymaps :text))))

(test the-lexer-of-a-mode-is-the-nearest-one
  "A mode is colored by the lexer it names, or its parent's."
  (is (eq :lisp (mode-lexer :lisp)))
  (is (eq :lisp (mode-lexer :lisp-interaction)))
  (is (null (mode-lexer :text)))
  (is (null (mode-lexer :nonesuch))))

(test hard-wrapping-is-on-in-the-modes-of-text
  "Auto fill is on for text, Lisp and Markdown, each with the style of its
paragraphs, and the column is 80."
  (let ((markdown (make-text-buffer "/nonexistent/locutus.md"))
        (lisp (make-text-buffer "/nonexistent/locutus.lisp"))
        (plain (make-text-buffer "/nonexistent/locutus.txt")))
    (is (buffer-in-mode-p markdown :markdown))
    (is (not (buffer-in-mode-p lisp :markdown)))
    (is (eq :markdown (mode-lexer (buffer-mode markdown))))
    (dolist (buffer (list markdown lisp plain))
      (is (buffer-setting buffer :auto-fill))
      (is (= 80 (buffer-setting buffer :fill-column))))
    (is (eq :markdown (buffer-setting markdown :fill-style)))
    (is (eq :lisp (buffer-setting lisp :fill-style)))
    (is (eq :text (buffer-setting plain :fill-style)))
    (is (not (buffer-setting markdown :word-wrap)))))

(test emacs-lisp-and-scheme-files-have-their-own-modes
  "A .el file is in the mode of Emacs Lisp and a .scm file in that of
Scheme, each built on Lisp, with a lexer of its own."
  (let ((elisp (make-text-buffer "/nonexistent/locutus.el"))
        (scheme (make-text-buffer "/nonexistent/locutus.scm"))
        (lisp (make-text-buffer "/nonexistent/locutus.lisp")))
    (is (eq :elisp (mode-name (buffer-mode elisp))))
    (is (eq :scheme (mode-name (buffer-mode scheme))))
    (is (eq :lisp (mode-name (buffer-mode lisp))))
    (is (buffer-in-mode-p elisp :lisp))
    (is (buffer-in-mode-p scheme :lisp))
    (is (eq :elisp (mode-lexer (buffer-mode elisp))))
    (is (eq :scheme (mode-lexer (buffer-mode scheme))))
    (is (find-lexer :elisp))
    (is (find-lexer :scheme))))

(test yogi-opens-the-files-of-its-types
  "Text, Lisp and Markdown files are for yogi to open, other files go to
the desktop, and a change of the setting changes which."
  (is (open-in-yogi-p "/nonexistent/locutus.md"))
  (is (open-in-yogi-p "/nonexistent/locutus.EL"))
  (is (open-in-yogi-p "/nonexistent/locutus.scm"))
  (is (not (open-in-yogi-p "/nonexistent/locutus.pdf")))
  (is (not (open-in-yogi-p "/nonexistent/locutus")))
  (unwind-protect
       (progn
         (setf (setting :open-types) '("pdf"))
         (is (open-in-yogi-p "/nonexistent/locutus.pdf"))
         (is (not (open-in-yogi-p "/nonexistent/locutus.md"))))
    (reset-setting :open-types)))
