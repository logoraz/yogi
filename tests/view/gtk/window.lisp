(defpackage :yogi/tests/view/gtk/window
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/dired
                #:browser-entries
                #:make-browser
                #:mark-entry)
  (:import-from :yogi/view/gtk/window
                #:status-text)
  (:documentation "Tests for YOGI/VIEW/GTK/WINDOW, the parts that
need no display."))

(in-package :yogi/tests/view/gtk/window)

(in-suite view-suite)


;;; Code:

(test status-text
  "The status line counts the entries, and agrees with one."
  (with-temp-tree (root '("a" "b"))
    (is (string= "2 items" (status-text (make-browser :location root)))))
  (with-temp-tree (root '("a"))
    (is (string= "1 item" (status-text (make-browser :location root)))))
  (with-temp-tree (root '("a" "b" "c"))
    (let ((browser (make-browser :location root)))
      (is (string= "3 items" (status-text browser)))
      (mark-entry browser (first (browser-entries browser)))
      (mark-entry browser (second (browser-entries browser)))
      (is (string= "3 items, 2 marked" (status-text browser))))))
