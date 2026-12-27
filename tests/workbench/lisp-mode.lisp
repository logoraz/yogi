(defpackage :yogi-tests/workbench/lisp-mode
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/keymap
                #:command-context
                #:lookup-key)
  (:import-from :yogi/workbench/lisp-mode)
  (:documentation "Tests for the keys of Lisp, in YOGI/WORKBENCH/LISP-MODE."))

(in-package :yogi-tests/workbench/lisp-mode)

(in-suite workbench-suite)


;;; Code:

(defparameter *lisp-keys*
  '(("C-M-x" :eval-defun) ("C-j" :eval-print-last-sexp)
    ("C-M-i" :complete-symbol) ("Tab" :indent-line)
    ("Return" :newline-and-indent) ("(" :lisp-open-paren))
  "The keys that work in a text of Lisp only, and their commands.")

(test lisp-keys-are-the-keys-of-the-lisp-mode
  "The keys of Lisp are in the keymap of the Lisp mode, not in the
:EDITOR keymap, which every text has."
  (loop :for (keys command) :in *lisp-keys*
        :do (is (eq command (lookup-key :lisp (list keys))))
            (is (null (lookup-key :editor (list keys))))
            (is (eq :view (command-context command)))))

(test eval-last-sexp-is-a-frame-key
  "C-x C-e evaluates, and is for the frame, as the C-x keys are."
  (is (eq :eval-last-sexp (lookup-key :frame (list "C-x" "C-e")))))
