(defpackage :yogi/tests/view/gtk/location
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/gtk/location
                #:matches-text)
  (:documentation "Tests for YOGI/VIEW/GTK/LOCATION, the parts that
need no display."))

(in-package :yogi/tests/view/gtk/location)

(in-suite view-suite)


;;; Code:

(test matches-text
  "The status line lists the matches, and cuts a long list short."
  (is (string= "a  b" (matches-text '("a" "b"))))
  (is (string= "1  2  3  4  5  6  7  8 ..."
               (matches-text '("1" "2" "3" "4" "5" "6" "7" "8" "9")))))
