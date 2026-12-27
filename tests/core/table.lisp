(defpackage :yogi-tests/core/table
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/table
                #:table-step)
  (:documentation "Tests for YOGI/CORE/TABLE."))

(in-package :yogi-tests/core/table)

;;; Code:

(in-suite core-suite)

(defun lines (&rest strings)
  "Return STRINGS as the lines of a text."
  (format nil "~{~A~^~%~}" strings))

(defun step-at (text marker step)
  "Step in TEXT from the place of MARKER, a string that is in it once, and
return the new table, as lines, and the text from the new cursor on."
  (let ((point (search marker text)))
    (multiple-value-bind (start end new place)
        (table-step text point step)
      (when start
        (let ((result (concatenate 'string (subseq text 0 start) new
                                   (subseq text end))))
          (list new (subseq result place)))))))

(test a-table-is-laid-out-and-the-cursor-goes-to-the-next-cell
  "The columns are as wide as their widest cell, and the cursor is at the
start of the next cell."
  (let ((text (lines "| name | n |" "|-|-|" "| locutus | 1 |")))
    (is (equal (list (lines "| name    | n   |"
                            "| ------- | --- |"
                            "| locutus | 1   |")
                     "n   |
| ------- | --- |
| locutus | 1   |")
               (step-at text "name" :forward)))))

(test the-cursor-goes-to-the-next-row-over-the-line-of-dashes
  "After the last cell of a row the next row is where the cursor goes, and
the line of dashes is passed."
  (let ((text (lines "| a | b |" "|---|---|" "| c | d |")))
    (is (equal "c   | d   |"
               (second (step-at text "b |" :forward))))))

(test a-row-is-added-after-the-last-cell
  "A step forward from the last cell adds an empty row, and the cursor is
in its first cell."
  (let ((text (lines "| a | b |" "|---|---|" "| c | d |")))
    (destructuring-bind (table rest) (step-at text "d |" :forward)
      (is (equal (lines "| a   | b   |" "| --- | --- |" "| c   | d   |"
                        "|     |     |")
                 table))
      (is (equal "    |     |" rest)))))

(test a-step-back-goes-to-the-cell-before
  "Shift+Tab goes to the cell before, over the line of dashes, and stays
at the first cell of the table."
  (let ((text (lines "| a | b |" "|---|---|" "| c | d |")))
    (is (equal "b   |
| --- | --- |
| c   | d   |"
               (second (step-at text "c |" :backward))))
    (is (equal "a   | b   |
| --- | --- |
| c   | d   |"
               (second (step-at text "| a" :backward))))))

(test the-line-of-dashes-says-how-a-column-is-aligned
  "A colon at the left, the right or both gives the alignment, and the
cells are padded as it says."
  (let ((text (lines "| l | r | c |" "|:--|--:|:-:|" "| x | y | z |")))
    (is (equal (lines "| l   |   r |  c  |"
                      "| :-- | --: | :-: |"
                      "| x   |   y |  z  |")
               (first (step-at text "l |" :forward))))))

(test an-escaped-pipe-does-not-end-a-cell
  "A pipe with a backslash before it is in the cell."
  (let ((text (lines "| a\\|b | c |" "|---|---|")))
    (is (equal (lines "| a\\|b | c   |" "| ---- | --- |")
               (first (step-at text "a\\|b" :forward))))))

(test a-line-that-is-not-in-a-table-has-no-step
  "Text with no pipe at its start is no table."
  (is (null (table-step (lines "words" "| a |") 2 :forward)))
  (is (null (table-step "" 0 :forward))))

(test the-indent-of-a-table-is-kept
  "A table that is indented is laid out at its indent."
  (is (equal (lines "  | a   |" "  | --- |")
             (first (step-at (lines "  | a |" "  |-|") "a |" :backward)))))
