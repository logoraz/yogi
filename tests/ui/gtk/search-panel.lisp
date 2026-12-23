(defpackage :yogi/tests/ui/gtk/search-panel
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/search-panel
                #:snippet)
  (:documentation "Tests for YOGI/UI/GTK/SEARCH-PANEL."))

(in-package :yogi/tests/ui/gtk/search-panel)

(in-suite workbench-suite)


;;; Code:

(test snippet-trims-white-space
  "The white space at the start of a line is left off, and the ranges
move with the text."
  (multiple-value-bind (text ranges)
      (snippet "    a locutus here" '((6 . 13)))
    (is (equal "a locutus here" text))
    (is (equal '((2 . 9)) ranges))))

(test snippet-keeps-short-lines
  "A line whose match is near its start is shown whole."
  (multiple-value-bind (text ranges) (snippet "locutus" '((0 . 7)))
    (is (equal "locutus" text))
    (is (equal '((0 . 7)) ranges))))

(test snippet-cuts-far-matches
  "A match far into a line is brought near the start, after an ellipsis."
  (let* ((line (concatenate 'string (make-string 60 :initial-element #\x)
                            "locutus tail"))
         (range (cons 60 67)))
    (multiple-value-bind (text ranges) (snippet line (list range))
      (is (string= "..." text :end2 3))
      (is (equal "locutus" (subseq text (car (first ranges))
                                   (cdr (first ranges))))))))

(test snippet-without-ranges
  "A line with no match is shown from its first character."
  (is (equal "x" (snippet "  x" '()))))
