(defpackage :yogi-tests/workbench/rows
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/workbench/rows
                #:change-markup
                #:find-selectable
                #:row-space)
  (:documentation "Tests for YOGI/WORKBENCH/ROWS."))

(in-package :yogi-tests/workbench/rows)


(in-suite workbench-suite)


;;; Code:

(defun state-of (flags)
  "Return the function that FIND-SELECTABLE asks, for the rows FLAGS."
  (lambda (index)
    (if (< -1 index (length flags))
        (nth index flags)
        :none)))

(test the-next-row-that-can-be-chosen-is-found
  "The look passes over rows that cannot be chosen, in either direction,
and ends at the end of the rows."
  (let ((state (state-of '(t nil nil t nil))))
    (is (= 0 (find-selectable state 0 1)))
    (is (= 3 (find-selectable state 1 1)))
    (is (null (find-selectable state 4 1)))
    (is (= 0 (find-selectable state 2 -1)))
    (is (null (find-selectable state 5 1)))
    (is (null (find-selectable (state-of '()) 0 1)))))

(test a-look-upward-may-start-past-the-rows
  "When the rows are fewer than they were, the look from where the chosen
one was passes over the rows that are gone, if it is asked to."
  (let ((state (state-of '(t t nil))))
    (is (null (find-selectable state 5 -1)))
    (is (= 1 (find-selectable state 5 -1 :skip-missing t)))
    (is (null (find-selectable (state-of '(nil nil)) 5 -1
                               :skip-missing t)))))

(test room-under-the-last-row
  "The room is a section high, less a row, for a section that scrolls and
has more rows than it shows, and none otherwise."
  (is (= 160 (row-space 200 1000 0 40 t)))
  (is (= 160 (row-space 200 1160 160 40 t)))
  (is (= 0 (row-space 200 150 0 40 t)))
  (is (= 0 (row-space 200 1000 0 40 nil)))
  (is (= 0 (row-space 200 1000 0 nil t)))
  (is (= 0 (row-space 30 1000 0 40 t))))

(test room-under-the-last-row-follows-the-setting
  "With the setting false there is no room under the last row."
  (let ((old (setting :basket-scroll-beyond-last-row)))
    (unwind-protect
         (progn
           (setf (setting :basket-scroll-beyond-last-row) nil)
           (is (= 0 (row-space 200 1000 0 40 t))))
      (setf (setting :basket-scroll-beyond-last-row) old))))

(test a-deleted-file-is-crossed-out
  "The line of a deleted file is struck through, name and folder, and the
line of any other change is not."
  (is (search "<s>" (change-markup "a.lisp" "code/core" t)))
  (is (search "code/core</span></s>" (change-markup "a.lisp" "code/core" t)))
  (is (string= "<s>a.lisp</s>" (change-markup "a.lisp" "" t)))
  (is (null (search "<s>" (change-markup "a.lisp" "code/core"))))
  (is (string= "a&lt;b.lisp" (change-markup "a<b.lisp" ""))))
