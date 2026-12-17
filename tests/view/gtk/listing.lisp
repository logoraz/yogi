(defpackage :yogi/tests/view/gtk/listing
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/view/gtk/listing
                #:entry-icon-name
                #:entry-mtime-text
                #:entry-size-text)
  (:documentation "Tests for YOGI/VIEW/GTK/LISTING, the parts that
need no display."))

(in-package :yogi/tests/view/gtk/listing)

(in-suite view-suite)


;;; Code:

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
