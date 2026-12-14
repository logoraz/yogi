(defpackage :yogi/tests/base/rectangle
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/rectangle
                #:apply-edits
                #:clear-edits
                #:delete-edits
                #:open-edits
                #:rectangle-lines
                #:rectangle-spans
                #:rectangle-width
                #:string-edits
                #:yank-edits)
  (:documentation "Tests for YOGI/BASE/RECTANGLE."))

(in-package :yogi/tests/base/rectangle)

(in-suite base-suite)


;;; Code:

(defparameter *text* (format nil "abcdef~%ghijkl~%mn~%opqrst")
  "Four lines, the third of them short.")

(defun lines (&rest strings)
  "Return STRINGS as the lines of a text."
  (format nil "~{~A~^~%~}" strings))

(test spans-between-corners
  "A rectangle has the columns of its corners on each line between them,
whichever corner is the mark, and is short on a line that is short."
  (let ((spans (rectangle-spans *text* 1 21)))
    (is (equal '("bcd" "hij" "n" "pqr")
               (rectangle-lines *text* spans)))
    (is (= 3 (rectangle-width *text* 1 21)))
    (is (equal spans (rectangle-spans *text* 21 1)))
    (is (equal spans (rectangle-spans *text* 4 18)))))

(test spans-one-line
  "On one line a rectangle is the text between the corners."
  (is (equal '("cde")
             (rectangle-lines *text* (rectangle-spans *text* 2 5))))
  (is (equal '("") (rectangle-lines *text* (rectangle-spans *text* 2 2)))))

(test delete-and-clear
  "Deleting takes the rectangle out; clearing puts blanks in it."
  (let ((spans (rectangle-spans *text* 1 21)))
    (is (string= (lines "aef" "gkl" "m" "ost")
                 (apply-edits *text* (delete-edits spans))))
    (is (string= (lines "a   ef" "g   kl" "m " "o   st")
                 (apply-edits *text* (clear-edits spans))))))

(test open-and-string
  "Opening moves the text right by the width; a string takes its place."
  (let ((spans (rectangle-spans *text* 1 21)))
    (is (string= (lines "a   bcdef" "g   hijkl" "m   n" "o   pqrst")
                 (apply-edits *text* (open-edits spans 3))))
    (is (string= (lines "aXef" "gXkl" "mX" "oXst")
                 (apply-edits *text* (string-edits spans "X"))))))

(test yank-pads-and-adds-lines
  "Yanking puts each line at the column of the first, padding short
lines, and adds the lines that the text lacks at its end."
  (is (string= (lines "abXYcdef" "ghZWijkl")
               (apply-edits (lines "abcdef" "ghijkl")
                            (yank-edits (lines "abcdef" "ghijkl") 2
                                        '("XY" "ZW")))))
  (is (string= (lines "ab" "X" "Y")
               (apply-edits (lines "ab" "")
                            (yank-edits (lines "ab" "") 3
                                        '("X" "Y")))))
  (is (string= (lines "abX" "  Y")
               (apply-edits (lines "ab" "")
                            (yank-edits (lines "ab" "") 2
                                        '("X" "Y")))))
  (is (string= (lines "abAc" "  X")
               (apply-edits (lines "abc" "")
                            (yank-edits (lines "abc" "") 2
                                        '("A" "X"))))))
