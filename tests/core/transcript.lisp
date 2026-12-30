(defpackage :yogi-tests/core/transcript
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/transcript
                #:make-transcript
                #:offset-place
                #:place-offset
                #:transcript-delete
                #:transcript-insert
                #:transcript-length
                #:transcript-row-bounds
                #:transcript-row-cells
                #:transcript-row-count
                #:transcript-substring
                #:transcript-wrap)
  (:documentation "Tests for YOGI/CORE/TRANSCRIPT."))

(in-package :yogi-tests/core/transcript)

;;; Code:

(in-suite core-suite)

(defun filled (cols &rest pieces)
  "Return a transcript of COLS cells with the strings PIECES in it."
  (let ((transcript (make-transcript cols)))
    (dolist (piece pieces transcript)
      (transcript-insert transcript (transcript-length transcript) piece 0))))

(defun rows-of (transcript)
  "Return the text of each row of TRANSCRIPT."
  (loop :for row :below (transcript-row-count transcript)
        :collect (multiple-value-bind (start end)
                     (transcript-row-bounds transcript row)
                   (transcript-substring transcript start end))))

(test text-is-cut-at-newlines-and-at-full-rows
  "A row ends at a newline or when it is full."
  (is (equal '("abc" "de" "") (rows-of (filled 5 (format nil "abc~%de~%")))))
  (is (equal '("abcd" "efgh" "ij") (rows-of (filled 4 "abcdefghij")))))

(test a-full-row-at-the-end-has-an-empty-row-after-it
  "A cursor at the end of text that fills a row has a row to be in."
  (is (equal '("abcd" "") (rows-of (filled 4 "abcd"))))
  (is (equal '("abcd" "") (rows-of (filled 4 (format nil "abcd~%"))))))

(test an-empty-transcript-has-one-row
  "There is a row for the first character to go in."
  (is (equal '("") (rows-of (make-transcript 10)))))

(test a-wide-character-is-not-cut-in-two
  "A wide character that does not fit is the first of the next row."
  (let ((wide (string (code-char #x4e2d))))
    (is (equal (list "abc" (concatenate 'string wide "d"))
               (rows-of (filled 4 (concatenate 'string "abc" wide "d")))))))

(test inserting-in-the-middle-works-the-rows-out-again
  "Text put above the end moves what follows it, and the rows are those of
the new text."
  (let ((transcript (filled 6 (format nil "one~%two~%> input"))))
    (is (equal '("one" "two" "> inpu" "t") (rows-of transcript)))
    (transcript-insert transcript 8 (format nil "note~%") 0)
    (is (equal '("one" "two" "note" "> inpu" "t") (rows-of transcript)))))

(test deleting-works-the-rows-out-again
  "Text taken out closes the gap, and the rows are those of what is left."
  (let ((transcript (filled 4 "abcdefghij")))
    (rows-of transcript)
    (transcript-delete transcript 2 6)
    (is (equal '("abgh" "ij") (rows-of transcript)))))

(test the-rows-are-cut-again-for-another-width
  "Wrapping for another number of cells cuts the same text again."
  (let ((transcript (filled 10 "abcdefghij")))
    (is (equal '("abcdefghij" "") (rows-of transcript)))
    (transcript-wrap transcript 4)
    (is (equal '("abcd" "efgh" "ij") (rows-of transcript)))))

(test a-row-has-as-many-cells-as-there-are-columns
  "The characters and the attributes of a row are padded to the columns, and
the attribute is what the function says for the offset."
  (multiple-value-bind (chars attrs)
      (transcript-row-cells (filled 6 "abc") 0 (lambda (offset) (* 10 offset)))
    (is (string= "abc   " chars))
    (is (equal '(0 10 20 0 0 0) (coerce attrs 'list)))))

(test a-wide-character-takes-two-cells
  "A wide character is followed by a cell of code 0 with its attribute."
  (let ((wide (code-char #x4e2d)))
    (multiple-value-bind (chars attrs)
        (transcript-row-cells (filled 5 (coerce (list #\a wide #\b) 'string))
                              0 (lambda (offset) (1+ offset)))
      (is (equal (list #\a wide (code-char 0) #\b #\Space)
                 (coerce chars 'list)))
      (is (equal '(1 2 2 3 0) (coerce attrs 'list))))))

(test an-offset-has-a-row-and-a-cell-and-the-other-way
  "Offsets become places in the rows and places become offsets, which are
kept to the row."
  (let ((transcript (filled 4 (format nil "abcdef~%gh"))))
    (is (equal '(0 2) (multiple-value-list (offset-place transcript 2))))
    (is (equal '(1 1) (multiple-value-list (offset-place transcript 5))))
    (is (equal '(2 1) (multiple-value-list (offset-place transcript 8))))
    (is (= 2 (place-offset transcript 0 2)))
    (is (= 5 (place-offset transcript 1 1)))
    (is (= 6 (place-offset transcript 1 99)))
    (is (= 8 (place-offset transcript 2 1)))))
