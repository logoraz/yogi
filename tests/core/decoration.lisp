(defpackage :yogi/tests/core/decoration
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/decoration
                #:add-decoration
                #:clear-decorations
                #:decorations-at
                #:decorations-count
                #:decorations-edit
                #:decorations-in
                #:make-decorations
                #:map-offset
                #:map-range
                #:remove-decorations)
  (:documentation "Tests for YOGI/CORE/DECORATION."))

(in-package :yogi/tests/core/decoration)

;;; Code:

(in-suite core-suite)

(defun found (decorations start end &rest keys)
  "Return what DECORATIONS has in the range, as (START END KIND)."
  (mapcar (lambda (each) (subseq each 0 3))
          (apply #'decorations-in decorations start end keys)))

(test a-decoration-is-found-where-it-is
  "A range is found by a window that touches it, and not by one that does
not, and an end is not in the range."
  (let ((decorations (make-decorations)))
    (add-decoration decorations 10 20 :hit :data 7)
    (is (= 1 (decorations-count decorations)))
    (is (equal '((10 20 :hit 7)) (decorations-in decorations 0 100)))
    (is (equal '((10 20 :hit)) (found decorations 19 25)))
    (is (null (found decorations 20 25)))
    (is (null (found decorations 0 10)))
    (is (equal '((10 20 :hit)) (found decorations 15 16)))
    (is (null (found decorations 15 16 :kind :other)))
    (is (equal '((10 20 :hit 7)) (decorations-at decorations 10)))
    (is (null (decorations-at decorations 20)))
    (signals error (add-decoration decorations 5 3 :hit))))

(test text-put-at-an-end-goes-by-the-gravity
  "With the usual gravity text put at either end is outside the range, and
with the other it is in it."
  (let ((decorations (make-decorations)))
    (add-decoration decorations 10 20 :usual)
    (add-decoration decorations 10 20 :wide
                    :start-gravity :left :end-gravity :right)
    (decorations-edit decorations 10 0 3)
    (decorations-edit decorations 23 0 2)
    (is (equal '((10 25 :wide) (13 23 :usual))
               (found decorations 0 100)))))

(test text-put-inside-a-range-makes-it-longer
  "A change inside a range moves only its end, and one before it moves both."
  (let ((decorations (make-decorations)))
    (add-decoration decorations 10 20 :hit)
    (decorations-edit decorations 15 0 4)
    (is (equal '((10 24 :hit)) (found decorations 0 100)))
    (decorations-edit decorations 0 0 5)
    (is (equal '((15 29 :hit)) (found decorations 0 100)))
    (decorations-edit decorations 20 4 0)
    (is (equal '((15 25 :hit)) (found decorations 0 100)))))

(test a-range-with-all-its-text-deleted-is-gone
  "Deleting the text of a range takes it away, and deleting some only
makes it shorter, and an empty range stays where it is."
  (let ((decorations (make-decorations)))
    (add-decoration decorations 10 20 :gone)
    (add-decoration decorations 30 40 :cut)
    (add-decoration decorations 50 50 :point)
    (decorations-edit decorations 8 15 0)
    (decorations-edit decorations 20 3 0)
    (is (equal '((15 22 :cut) (32 32 :point))
               (found decorations 0 100)))
    (is (= 2 (decorations-count decorations)))))

(test removing-takes-away-by-range-and-kind
  "Decorations are removed by what they touch or what they hold, and by
kind."
  (let ((decorations (make-decorations)))
    (dotimes (i 10)
      (add-decoration decorations (* i 10) (+ 5 (* i 10))
                      (if (evenp i) :even :odd)))
    (is (= 3 (remove-decorations decorations :start 12 :end 31)))
    (is (= 7 (decorations-count decorations)))
    (is (= 0 (remove-decorations decorations :start 40 :end 44 :within t)))
    (is (= 1 (remove-decorations decorations :start 40 :end 45 :within t)))
    (is (= 3 (clear-decorations decorations :kind :even)))
    (is (equal '((50 55 :odd) (70 75 :odd) (90 95 :odd))
               (found decorations 0 100)))
    (is (= 3 (clear-decorations decorations)))
    (is (= 0 (decorations-count decorations)))))

(defstruct (model-item (:constructor model-item (start end id sg eg)))
  "A decoration as the model of the tests has it."
  start end id sg eg)

(defun model-edit (items start deleted inserted)
  "Return ITEMS, the model's, moved for a change, one by one."
  (loop :for item :in items
        :for from := (model-item-start item)
        :for to := (model-item-end item)
        :for new-from := (map-offset from (model-item-sg item) start
                                     deleted inserted)
        :for new-to := (if (= from to)
                           new-from
                           (map-offset to (model-item-eg item) start
                                       deleted inserted))
        :unless (and (/= from to) (>= new-from new-to))
          :collect (model-item new-from new-to (model-item-id item)
                               (model-item-sg item) (model-item-eg item))))

(defun model-in (items start end)
  "Return the ids of ITEMS, the model's, that touch the range, in order."
  (sort (loop :for item :in items
              :for from := (model-item-start item)
              :for to := (model-item-end item)
              :when (if (= from to)
                        (and (<= start from) (< from end))
                        (and (> to start) (< from end)))
                :collect (list from to (model-item-id item)))
        (lambda (a b)
          (or (< (first a) (first b))
              (and (= (first a) (first b)) (< (third a) (third b)))))))

(defun tree-in (decorations start end)
  "Return what DECORATIONS has in the range as the model does."
  (sort (loop :for (from to nil id) :in (decorations-in decorations start
                                                        end)
              :collect (list from to id))
        (lambda (a b)
          (or (< (first a) (first b))
              (and (= (first a) (first b)) (< (third a) (third b)))))))

(defun run-random (seed steps length)
  "Do STEPS random things to a set of decorations and to the model, over a
text of LENGTH characters, and return true when they always agree."
  (let ((decorations (make-decorations))
        (items '())
        (state (sb-ext:seed-random-state seed))
        (next 0)
        (ok t))
    (dotimes (step steps)
      (let ((what (random 100 state)))
        (cond
          ((< what 45)
           (let* ((start (random (1+ length) state))
                  (end (min length (+ start (case (random 4 state)
                                              (0 0) (1 3) (2 30)
                                              (t 400)))))
                  (sg (if (zerop (random 3 state)) :left :right))
                  (eg (if (zerop (random 3 state)) :right :left)))
             (add-decoration decorations start end :k :data next
                             :start-gravity sg :end-gravity eg)
             (push (model-item start end next sg eg) items)
             (incf next)))
          ((< what 90)
           (let* ((start (random (1+ length) state))
                  (deleted (min (- length start)
                                (case (random 4 state)
                                  (0 0) (1 2) (2 20) (t 300))))
                  (inserted (case (random 4 state) (0 0) (1 1) (2 15)
                              (t 200))))
             (decorations-edit decorations start deleted inserted)
             (setf items (model-edit items start deleted inserted))
             (setf length (+ (- length deleted) inserted))))
          (t
           (let* ((start (random (1+ length) state))
                  (end (+ start (random 200 state)))
                  (within (zerop (random 2 state))))
             (remove-decorations decorations :start start :end end
                                             :within within)
             (setf items
                   (remove-if
                    (lambda (item)
                      (let ((from (model-item-start item))
                            (to (model-item-end item)))
                        (if within
                            (and (>= from start) (<= to end))
                            (if (= from to)
                                (and (<= start from) (< from end))
                                (and (> to start) (< from end))))))
                    items))))))
      (when (zerop (mod step 25))
        (let* ((a (random (1+ length) state))
               (b (+ a (random 600 state))))
          (unless (and (= (decorations-count decorations) (length items))
                       (equal (tree-in decorations a b)
                              (model-in items a b))
                       (equal (tree-in decorations 0 (+ length 1000))
                              (model-in items 0 (+ length 1000))))
            (setf ok nil)
            (return)))))
    ok))

(test the-tree-agrees-with-a-list-through-many-edits
  "Thousands of additions, changes of the text and removals, on a few
seeds, leave the tree saying what a plain list of ranges does."
  (is (run-random 1 3000 5000))
  (is (run-random 2 3000 400))
  (is (run-random 3 2500 20000)))

(test many-decorations-keep-their-order-and-stay-in-chunks
  "Thousands of ranges put in any order come out in order, and a window
finds only its own."
  (let ((decorations (make-decorations))
        (state (sb-ext:seed-random-state 7))
        (starts '()))
    (dotimes (i 5000)
      (let ((start (random 100000 state)))
        (push start starts)
        (add-decoration decorations start (+ start 3) :hit)))
    (is (= 5000 (decorations-count decorations)))
    (is (equal (sort (copy-list starts) #'<)
               (mapcar #'first (decorations-in decorations 0 100001))))
    (is (equal (sort (remove-if-not (lambda (s) (<= 500 s 599)) starts) #'<)
               (remove-if-not (lambda (s) (<= 500 s 599))
                              (mapcar #'first
                                      (decorations-in decorations 497
                                                      600)))))))

(test typing-in-a-text-with-many-decorations-keeps-them
  "A thousand characters typed in one place and then deleted leave every
decoration where it was, and the count of chunks is not left growing."
  (let ((decorations (make-decorations)))
    (dotimes (i 3000)
      (add-decoration decorations (* i 10) (+ 4 (* i 10)) :hit :data i))
    (dotimes (i 1000)
      (decorations-edit decorations 15000 0 1))
    (is (= 3000 (decorations-count decorations)))
    (dotimes (i 1000)
      (decorations-edit decorations 15000 1 0))
    (is (equal (loop :for i :below 3000
                     :collect (list (* i 10) (+ 4 (* i 10)) :hit i))
               (decorations-in decorations 0 100000)))
    (is (< (length (yogi/core/decoration::decorations-chunks decorations))
           200))))

(test places-and-ranges-are-mapped-through-edits
  "A range is carried through the changes made since, in order, and is
lost when its text is."
  (is (= 14 (map-offset 10 :right 10 0 4)))
  (is (= 10 (map-offset 10 :left 10 0 4)))
  (is (= 10 (map-offset 12 :left 10 5 0)))
  (is (equal '(12 20)
             (multiple-value-list
              (map-range 10 18 '((0 0 2) (30 5 5))))))
  (is (equal '(8 16)
             (multiple-value-list
              (map-range 10 18 '((0 2 0) (9 0 0) (20 5 3))))))
  (is (null (map-range 10 15 '((8 10 0)))))
  (is (equal '(14 14) (multiple-value-list (map-range 10 10 '((0 0 4)))))))
