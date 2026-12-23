(defpackage :yogi/tests/ui/gtk/shelf
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/keymap
                #:lookup-key)
  
  (:documentation "Tests for the keys of the lists of the sidebar, in
YOGI/UI/GTK/BASKET."))

(in-package :yogi/tests/ui/gtk/shelf)

(in-suite workbench-suite)


;;; Code:

(test shelf-lists-have-emacs-keys
  "n and C-n go down a list of the sidebar, p and C-p go up, and Escape
and C-g leave it."
  (loop :for (keys command) :in '(("n" :shelf-next) ("C-n" :shelf-next)
                                  ("p" :shelf-previous)
                                  ("C-p" :shelf-previous)
                                  ("Escape" :shelf-leave)
                                  ("C-g" :shelf-leave))
        :do (is (eq command (lookup-key :shelf-list (list keys))))))
