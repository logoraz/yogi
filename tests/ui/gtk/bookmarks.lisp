(defpackage :yogi-tests/ui/gtk/bookmarks
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/keymap
                #:lookup-key)
  
  (:documentation "Tests for the keys of the lists of the sidebar, in
YOGI/UI/GTK/BASKET."))

(in-package :yogi-tests/ui/gtk/bookmarks)

(in-suite workbench-suite)


;;; Code:

(test sidebar-lists-have-emacs-keys
  "n and C-n go down a list of the sidebar, p and C-p go up, and Escape
and C-g leave it."
  (loop :for (keys command) :in '(("n" :special-next) ("C-n" :special-next)
                                  ("p" :special-previous)
                                  ("C-p" :special-previous)
                                  ("Return" :special-open)
                                  ("Escape" :special-leave)
                                  ("C-g" :special-leave))
        :do (is (eq command (lookup-key :yogit-basket (list keys))))
            (is (eq command (lookup-key :scribe-basket (list keys))))))
