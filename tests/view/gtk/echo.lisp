(defpackage :yogi/tests/view/gtk/echo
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
                #:directory-entries
                #:make-directory-buffer
                #:mark-entry)
  (:import-from :yogi/core/files
                #:free-space)
  (:import-from :yogi/view/gtk/echo
                #:items-text
                #:segment-names
                #:segment-text)
  (:documentation "Tests for YOGI/VIEW/GTK/ECHO."))

(in-package :yogi/tests/view/gtk/echo)

(in-suite view-suite)

(test segments-go-from-global-to-pane
  "The left segments are yogi's, the right ones the pane's."
  (is (equal '(:yogi :doas :message) (segment-names :left)))
  (is (equal '(:selection :items :free :hidden :buffer :view-mode
               :mode)
             (segment-names :right))))

(test doas-segment-is-silent-while-doas-is-off
  "The doas segment says nothing until doas is on."
  (is (null (segment-text :doas nil))))

(test free-space-is-a-number-or-nil
  "Free space is a whole number where the path is, else NIL."
  (is (typep (free-space "/tmp") '(or null (integer 0))))
  (is (null (free-space "/no/such/place/here"))))

(test unknown-segment-says-nothing
  "A segment that is not defined says nothing."
  (is (null (segment-text :no-such-segment nil))))

(test items-text
  "The echo area counts the entries, and agrees with one."
  (with-temp-tree (root '("a" "b"))
    (is (string= "2 items"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a"))
    (is (string= "1 item"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a" "b" "c"))
    (let ((browser (make-directory-buffer :location root)))
      (is (string= "3 items" (items-text browser)))
      (mark-entry browser (first (directory-entries browser)))
      (mark-entry browser (second (directory-entries browser)))
      (is (string= "3 items, 2 marked" (items-text browser))))))
