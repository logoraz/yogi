(defpackage :yogi/tests/ui/gtk/window
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:make-directory-buffer
                #:mark-entry)
  (:import-from :yogi/ui/gtk/window
                #:status-text)
  (:documentation "Tests for YOGI/UI/GTK/WINDOW, the parts that
need no display."))

(in-package :yogi/tests/ui/gtk/window)

(in-suite workbench-suite)


;;; Code:

(test status-text
  "The status line counts the entries, and agrees with one."
  (with-temp-tree (root '("a" "b"))
    (is (string= "2 items"
                 (status-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a"))
    (is (string= "1 item"
                 (status-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a" "b" "c"))
    (let ((browser (make-directory-buffer :location root)))
      (is (string= "3 items" (status-text browser)))
      (mark-entry browser (first (directory-entries browser)))
      (mark-entry browser (second (directory-entries browser)))
      (is (string= "3 items, 2 marked" (status-text browser))))))
