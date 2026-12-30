(defpackage :yogi-tests/core/cellgrid
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/cellgrid
                #:bottom-top
                #:cell-at
                #:clamp-top
                #:device-cell
                #:grid-fit
                #:make-selection
                #:scrolled-top
                #:selection-bounds
                #:selection-empty-p
                #:selection-head-col
                #:selection-head-line
                #:selection-row-span)
  (:documentation "Tests for YOGI/CORE/CELLGRID."))

(in-package :yogi-tests/core/cellgrid)

;;; Code:

(in-suite core-suite)

(test a-cell-is-whole-pixels-wide-rounded-down-and-high-rounded-up
  "The width of a cell is the width of a character rounded down, and the
height is the height of a line rounded up, and neither is under a pixel."
  (is (equal '(14 30) (multiple-value-list (device-cell 14.7d0 29.2d0))))
  (is (equal '(14 29) (multiple-value-list (device-cell 14d0 29d0))))
  (is (equal '(1 1) (multiple-value-list (device-cell 0.2d0 0d0)))))

(test the-grid-fits-whole-cells
  "As many rows and columns as fit, with the margin taken from both sides,
and never fewer than the least."
  (is (equal '(10 18) (multiple-value-list
                       (grid-fit 260 300 14 30 :margin 4))))
  (is (equal '(2 10) (multiple-value-list (grid-fit 20 20 14 30)))))

(test the-first-line-shown-stays-among-the-lines
  "The first line shown is not under 0 and not past the last full screen;
with fewer lines than rows it is 0."
  (is (= 90 (bottom-top 100 10)))
  (is (= 0 (bottom-top 5 10)))
  (is (= 0 (clamp-top -3 100 10)))
  (is (= 90 (clamp-top 500 100 10)))
  (is (= 42 (clamp-top 42 100 10)))
  (is (= 45 (scrolled-top 42 3 100 10)))
  (is (= 90 (scrolled-top 88 9 100 10)))
  (is (= 0 (scrolled-top 1 -9 100 10))))

(test a-point-is-the-cell-under-it
  "A point in device pixels is the line and the cell under it, kept to the
lines and cells there are, and it says when it is in the right half."
  (is (equal '(10 2 t)
             (multiple-value-list (cell-at 45 20 14 30 10 100 80
                                           :margin 4))))
  (is (equal '(10 0 nil)
             (multiple-value-list (cell-at 2 5 14 30 10 100 80
                                           :margin 4))))
  (is (equal '(99 79 nil)
             (multiple-value-list (cell-at 5000 99999 14 30 10 100 80))))
  (is (equal '(10 1 t)
             (multiple-value-list (cell-at 22 5 14 30 10 100 80)))))

(test a-selection-runs-from-its-first-cell-to-the-one-after-its-last
  "The bounds are in order whichever way the selection was made, and a
selection that ends where it began is empty."
  (let ((selection (make-selection 5 7)))
    (is (selection-empty-p selection))
    (setf (selection-head-line selection) 3
          (selection-head-col selection) 2)
    (is (not (selection-empty-p selection)))
    (is (equal '(3 2 5 7)
               (multiple-value-list (selection-bounds selection))))))

(test a-selection-has-a-span-of-each-line-it-covers
  "The first line of a selection has it from its first cell on, the lines
between them whole, the last up to its last cell, and others none."
  (let ((selection (make-selection 2 5)))
    (setf (selection-head-line selection) 4
          (selection-head-col selection) 3)
    (is (null (selection-row-span selection 1 10)))
    (is (equal '(5 10) (multiple-value-list
                        (selection-row-span selection 2 10))))
    (is (equal '(0 10) (multiple-value-list
                        (selection-row-span selection 3 10))))
    (is (equal '(0 3) (multiple-value-list
                       (selection-row-span selection 4 10))))
    (is (null (selection-row-span selection 5 10)))
    (is (null (selection-row-span (make-selection 2 5) 2 10)))))
