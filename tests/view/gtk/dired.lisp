(defpackage :yogi/tests/view/gtk/dired
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/view/gtk/dired
                #:describe-entries
                #:result-text)
  (:documentation "Tests for YOGI/VIEW/GTK/DIRED, the parts that need no
display."))

(in-package :yogi/tests/view/gtk/dired)

(in-suite view-suite)


;;; Code:

(test describe-entries
  "One entry is called by name, more by how many there are."
  (let ((a (make-entry :name "a.txt" :path "/x/a.txt"))
        (b (make-entry :name "b.txt" :path "/x/b.txt")))
    (is (string= "a.txt" (describe-entries (list a))))
    (is (string= "2 items" (describe-entries (list a b))))))

(test result-text
  "The result says how many were done, and the first thing that failed."
  (is (string= "Copied 3 items" (result-text "Copied" '(1 2 3) '())))
  (is (string= "Copied 1 item" (result-text "Copied" '(1) '())))
  (is (string= "Moved 1 item; 2 failed, b.txt: Already exists"
               (result-text "Moved" '("/x/a.txt")
                            '(("/x/b.txt" . "Already exists")
                              ("/x/c.txt" . "No such file"))))))
