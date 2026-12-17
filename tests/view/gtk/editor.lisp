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
    ("C-SPC" :editor-set-mark) ("C-g" :editor-quit)
    ("C-M-x" :eval-defun) ("C-j" :eval-print-last-sexp)
    ("C-M-i" :complete-symbol))
  "The Emacs keys of the editor, and the commands they are bound to.")

(test emacs-keys-are-bound
  "Each of the Emacs keys runs its command, which is for a view."
  (loop :for (keys command) :in *keys*
        :do (is (eq command (lookup-key :editor (list keys))))
            (is (eq :view (command-context command)))))

(test eval-last-sexp-is-a-frame-key
  "C-x C-e evaluates, and is for the frame, as the C-x keys are."
  (is (eq :eval-last-sexp (lookup-key :frame (list "C-x" "C-e")))))

(test editor-commands-are-not-for-the-palette
  "The palette does not list commands that only work in the text."
  (is (notany (lambda (name)
                (search "EDITOR-" (symbol-name name)))
              (palette-commands))))
