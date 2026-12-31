(defpackage :yogi-tests/ui/gtk/minibuffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/keys
                #:cancel-key-p)
  (:documentation "Tests for the keys that give up an entry, in
YOGI/UI/GTK/MINIBUFFER."))

(in-package :yogi-tests/ui/gtk/minibuffer)

(in-suite workbench-suite)


;;; Code:

(test escape-and-control-g-give-up-what-is-typed
  "Escape gives up an entry, and so does Control+G, as in Emacs, with the
modifiers as a number or as a list; a plain g does not."
  (is (cancel-key-p 65307 0))
  (is (cancel-key-p 103 4))
  (is (cancel-key-p 71 5))
  (is (cancel-key-p 103 '(:control-mask)))
  (is (not (cancel-key-p 103 0)))
  (is (not (cancel-key-p 103 '()))))
