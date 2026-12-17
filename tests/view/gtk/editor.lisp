(defpackage :yogi/tests/view/gtk/editor
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/keymap
                #:command-context
                #:lookup-key)
  (:import-from :yogi/view/gtk/history-view
                #:palette-commands)
  (:import-from :yogi/view/gtk/editor)
  (:import-from :yogi/view/gtk/lisp-mode)
  (:documentation "Tests for YOGI/VIEW/GTK/EDITOR."))

(in-package :yogi/tests/view/gtk/editor)

(in-suite view-suite)


;;; Code:

(defparameter *keys*
  '(("C-f" :editor-forward-char) ("C-b" :editor-backward-char)
    ("C-n" :editor-next-line) ("C-p" :editor-previous-line)
    ("C-a" :editor-line-start) ("C-e" :editor-line-end)
    ("M-f" :editor-forward-word) ("M-b" :editor-backward-word)
    ("C-v" :editor-page-down) ("M-v" :editor-page-up)
    ("M-<" :editor-buffer-start) ("M->" :editor-buffer-end)
    ("C-d" :editor-delete-char) ("C-k" :editor-kill-line)
    ("C-w" :editor-kill-region) ("M-w" :editor-copy-region)
    ("C-y" :editor-yank) ("C-/" :editor-undo)
    ("C-SPC" :editor-set-mark) ("C-g" :editor-quit))
  "The Emacs keys of the editor, and the commands they are bound to.")

(defparameter *lisp-keys*
  '(("C-M-x" :eval-defun) ("C-j" :eval-print-last-sexp)
    ("C-M-i" :complete-symbol) ("Tab" :indent-line)
    ("Return" :newline-and-indent) ("(" :lisp-open-paren))
  "The keys that work in a text of Lisp only, and their commands.")

(test emacs-keys-are-bound
  "Each of the Emacs keys runs its command, which is for a view."
  (loop :for (keys command) :in *keys*
        :do (is (eq command (lookup-key :editor (list keys))))
            (is (eq :view (command-context command)))))

(test lisp-keys-are-the-keys-of-the-lisp-mode
  "The keys of Lisp are in the keymap of the Lisp mode, not in the
:EDITOR keymap, which every text has."
  (loop :for (keys command) :in *lisp-keys*
        :do (is (eq command (lookup-key :lisp (list keys))))
            (is (null (lookup-key :editor (list keys))))
            (is (eq :view (command-context command)))))

(test word-wrap-and-line-numbers-are-for-the-palette
  "The commands that turn the settings of a text around are for a view,
and are not bound to a key, so that the palette lists them."
  (loop :for command :in '(:toggle-word-wrap :toggle-line-numbers)
        :do (is (eq :view (command-context command)))
            (is (member command (palette-commands)))))

(test eval-last-sexp-is-a-frame-key
  "C-x C-e evaluates, and is for the frame, as the C-x keys are."
  (is (eq :eval-last-sexp (lookup-key :frame (list "C-x" "C-e")))))

(test editor-commands-are-not-for-the-palette
  "The palette does not list commands that only work in the text."
  (is (notany (lambda (name)
                (search "EDITOR-" (symbol-name name)))
              (palette-commands))))

(test hard-wrapping-has-its-keys-and-its-toggle
  "M-q fills in the text, the space is the key of the :AUTO-FILL keymap,
which the palette does not list, and the toggle is for the palette."
  (is (eq :fill-paragraph (lookup-key :editor (list "M-q"))))
  (is (eq :auto-fill-space (lookup-key :auto-fill (list "SPC"))))
  (is (member :toggle-auto-fill (palette-commands)))
  (is (not (member :auto-fill-space (palette-commands))))
  (is (eq :view (command-context :toggle-auto-fill))))

(test the-point-follows-the-words-through-a-fill
  "The place after a number of words that are not blank is found again in
the filled text, and a large text is looked at in a part about the point."
  (let ((count (yogi/view/gtk/editor::word-count-before
                (format nil "aa  b~%cc d") 8)))
    (is (= 5 count))
    (is (= 7 (yogi/view/gtk/editor::place-after-words
              (format nil "aa b~%cc d") count))))
  (is (= 0 (yogi/view/gtk/editor::place-after-words "abc" 0))))
