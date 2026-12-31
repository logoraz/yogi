(defpackage :yogi-tests/ui/gtk/minibuffer-list
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/minibuffer-list
                #:match-markup)
  (:documentation "Tests for YOGI/UI/GTK/MINIBUFFER-LIST, the parts that
need no display."))

(in-package :yogi-tests/ui/gtk/minibuffer-list)

(in-suite workbench-suite)


;;; Code:

(test match-markup
  "The letters at the places are underlined, and the markup is escaped."
  (is (string= "/<u>t</u>mp/<u>m</u>any"
               (match-markup "/tmp/many" '(1 5))))
  (is (string= "a&amp;<u>b</u>&lt;" (match-markup "a&b<" '(2)))))

(test a-path-ends-where-a-name-starts
  "A path that ends in a slash, or a ~ alone, has no part of a name typed."
  (is (yogi/ui/gtk/minibuffer-list::no-name-typed-p "~"))
  (is (yogi/ui/gtk/minibuffer-list::no-name-typed-p "/tmp/"))
  (is (yogi/ui/gtk/minibuffer-list::no-name-typed-p "  ~/docs/ "))
  (is (not (yogi/ui/gtk/minibuffer-list::no-name-typed-p "/tmp/q")))
  (is (not (yogi/ui/gtk/minibuffer-list::no-name-typed-p ""))))
