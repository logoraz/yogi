(defpackage :yogi/tests/view/dired
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/view/dired
                #:describe-entries
                #:entry-icon-name
                #:entry-mtime-text
                #:entry-size-text
                #:result-text)
  (:documentation "Tests for YOGI/VIEW/DIRED, the parts that need no
display."))

(in-package :yogi/tests/view/dired)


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


;;; Listing

(test icon-names
  "Each kind of entry has an icon."
  (is (string= "folder-symbolic"
               (entry-icon-name (make-entry :name "d" :kind :directory))))
  (is (string= "text-x-generic-symbolic"
               (entry-icon-name (make-entry :name "f" :kind :file))))
  (is (string= "dialog-question-symbolic"
               (entry-icon-name (make-entry :name "o" :kind :other)))))

(test size-text
  "A directory shows no size."
  (is (string= "" (entry-size-text
                   (make-entry :name "d" :kind :directory :size 4096))))
  (is (string= "1.5 kB" (entry-size-text
                         (make-entry :name "f" :size 1500)))))

(test mtime-text
  "The time of a change is shown with minutes."
  (is (= 16 (length (entry-mtime-text
                     (make-entry :name "f" :mtime 3900000000))))))
