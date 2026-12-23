(defpackage :yogi/tests/ui/gtk/history-view
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/history-view
                #:match-markup)
  (:documentation "Tests for YOGI/UI/GTK/HISTORY-VIEW, the parts that
need no display."))

(in-package :yogi/tests/ui/gtk/history-view)

(in-suite workbench-suite)


;;; Code:

(test match-markup
  "The letters at the places are underlined, and the markup is escaped."
  (is (string= "/<u>t</u>mp/<u>m</u>any"
               (match-markup "/tmp/many" '(1 5))))
  (is (string= "a&amp;<u>b</u>&lt;" (match-markup "a&b<" '(2)))))
