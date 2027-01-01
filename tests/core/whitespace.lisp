(defpackage :yogi-tests/core/whitespace
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:buffer-insert
                #:buffer-string
                #:buffer-undo
                #:make-marker
                #:make-text-buffer
                #:marker-position)
  (:import-from :yogi/core/mode
                #:buffer-setting)
  (:import-from :yogi/core/whitespace
                #:delete-trailing-whitespace
                #:trailing-whitespace-ranges)
  (:documentation "Tests for YOGI/CORE/WHITESPACE."))

(in-package :yogi-tests/core/whitespace)

;;; Code:

(in-suite core-suite)

(defun lines (&rest lines)
  "Return LINES as the lines of a text, each ended by a line break."
  (format nil "~{~A~%~}" lines))

(defun cleaned (text &key start end)
  "Return TEXT after its trailing whitespace is deleted, as the text of a
buffer, and how many characters went."
  (let ((buffer (make-text-buffer "/tmp/locutus.txt")))
    (buffer-insert buffer 0 text)
    (let ((count (delete-trailing-whitespace buffer :start start
                                                    :end end)))
      (values (buffer-string buffer) count))))

(test spaces-and-tabs-before-a-line-break-go
  "Spaces and tabs at the end of a line are deleted, and none elsewhere."
  (is (string= (lines "a b" "c" "  d")
               (cleaned (format nil "a b  ~%c~C~C~%  d ~%" #\Tab #\Space))))
  (is (equal '((1 . 3)) (trailing-whitespace-ranges
                         (format nil "a  ~%b"))))
  (is (null (trailing-whitespace-ranges (format nil "a b~%c d~%")))))

(test a-line-of-white-goes-empty
  "A line with nothing but white is emptied, and the line stays."
  (is (string= (format nil "a~%~%b~%") (cleaned (format nil "a~%  ~%b~%")))))

(test the-end-of-the-text-is-a-line-end
  "White at the end of a text that has no line break goes too."
  (is (string= "a" (cleaned "a   ")))
  (is (string= "" (cleaned ""))))

(test a-carriage-return-ends-the-line-and-stays
  "White before the carriage return of a line break goes, the return not."
  (is (string= (format nil "a~C~%b~C~%" #\Return #\Return)
               (cleaned (format nil "a  ~C~%b~C~C~%" #\Return #\Tab
                                #\Return)))))

(test blank-lines-at-the-end-go-but-one-line-break
  "A text that ends in blank lines ends in one line break after them."
  (is (string= (lines "a" "b")
               (cleaned (format nil "a~%b~%~%  ~%~%"))))
  (is (string= (lines "a") (cleaned (lines "a"))))
  (is (string= "a" (cleaned "a"))))

(test a-text-of-white-keeps-its-lines
  "When there is nothing but white, the lines stay, as there is no last line
to keep."
  (is (string= (format nil "~%~%") (cleaned (format nil " ~% ~%")))))

(test a-region-is-looked-at-by-its-lines
  "With a start and an end, the lines they touch are cleaned, whole, and
the blank lines at the end of the text stay."
  (multiple-value-bind (text count)
      (cleaned (format nil "a ~%b ~%c ~%~%~%") :start 0 :end 3)
    (is (string= (format nil "a~%b ~%c ~%~%~%") text))
    (is (= 1 count)))
  (is (string= (format nil "a ~%b~%c ~%") (cleaned (format nil "a ~%b ~%c ~%")
                                                :start 3 :end 4)))
  (is (string= (format nil "a ~%b~%c ~%")
               (cleaned (format nil "a ~%b ~%c ~%") :start 3 :end 5))))

(test the-count-is-of-the-characters-taken-out
  "The number that comes back is of the characters deleted."
  (is (= 4 (nth-value 1 (cleaned (format nil "a  ~%b ~%~%")))))
  (is (= 0 (nth-value 1 (cleaned (lines "a" "b"))))))

(test one-undo-brings-the-white-back
  "All the deletions are one change, and the cursor stays by its word."
  (let ((buffer (make-text-buffer "/tmp/locutus.txt"))
        (text (format nil "a  ~%b  ~%c~%")))
    (buffer-insert buffer 0 text)
    (let ((marker (make-marker buffer 8)))
      (is (= 4 (delete-trailing-whitespace buffer)))
      (is (string= (lines "a" "b" "c") (buffer-string buffer)))
      (is (= 4 (marker-position marker)))
      (buffer-undo buffer)
      (is (string= text (buffer-string buffer))))))

(test saving-is-not-cleaned-unless-asked
  "The setting is off unless the user turns it on."
  (is (null (buffer-setting (make-text-buffer "/tmp/locutus.txt")
                            :delete-trailing-whitespace-on-save))))
