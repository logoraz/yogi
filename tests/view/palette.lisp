(defpackage :yogi/tests/view/palette
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/palette
                #:nord-color
                #:nord-names)
  (:documentation "Tests for YOGI/VIEW/PALETTE."))

(in-package :yogi/tests/view/palette)

(in-suite view-suite)


;;; Code:

(test nord-color
  "A color is found by name, and an unknown name is an error."
  (is (string= "#5e81ac" (nord-color :nord10)))
  (is (string= "#2e3440" (nord-color :nord0)))
  (signals error (nord-color :nord16))
  (signals error (nord-color :blue)))

(test nord-names
  "There are sixteen colors, each a six digit hex color."
  (is (= 16 (length (nord-names))))
  (dolist (name (nord-names))
    (let ((color (nord-color name)))
      (is (= 7 (length color)))
      (is (char= #\# (char color 0)))
      (is (every (lambda (c) (digit-char-p c 16)) (subseq color 1))))))
