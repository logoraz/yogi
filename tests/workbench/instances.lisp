(defpackage :yogi/tests/workbench/instances
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/workbench/instances
                #:add-instance
                #:instance-groups
                #:instance-set-current
                #:instance-set-shown
                #:instance-set-instances
                #:instance-title
                #:make-instance-set
                #:remove-instance
                #:select-instance)
  (:documentation "Tests for YOGI/WORKBENCH/INSTANCES."))

(in-package :yogi/tests/workbench/instances)

(in-suite workbench-suite)


;;; Code:

(test an-instance-is-titled-with-the-next-number
  "Titles count up, the new instance is current, and a number that was
used is not used again."
  (let* ((set (make-instance-set))
         (one (add-instance set "yogi" "mREPL" :a))
         (two (add-instance set "yogi" "mREPL" :b)))
    (is (string= "mREPL 1" (instance-title one)))
    (is (string= "mREPL 2" (instance-title two)))
    (is (eq two (instance-set-current set)))
    (remove-instance set two)
    (is (string= "mREPL 3"
                 (instance-title (add-instance set "yogi" "mREPL" :c))))))

(test closing-the-current-instance-chooses-a-neighbor
  "The one after the closed instance becomes current, else the one before,
else none."
  (let* ((set (make-instance-set))
         (a (add-instance set "g" "t" 1))
         (b (add-instance set "g" "t" 2))
         (c (add-instance set "g" "t" 3)))
    (select-instance set b)
    (is (eq c (remove-instance set b)))
    (is (eq a (remove-instance set c)))
    (is (null (remove-instance set a)))
    (is (null (instance-set-instances set)))))

(test closing-another-instance-keeps-the-current-one
  "Closing an instance that is not current changes nothing else."
  (let* ((set (make-instance-set))
         (a (add-instance set "g" "t" 1))
         (b (add-instance set "g" "t" 2)))
    (is (eq b (remove-instance set a)))
    (is (equal (list b) (instance-set-instances set)))
    (is (not (select-instance set a)))
    (is (eq b (instance-set-current set)))))

(test instances-are-listed-by-group
  "Groups come in the order they first had an instance."
  (let* ((set (make-instance-set))
         (a (add-instance set "yogi" "mREPL" 1))
         (b (add-instance set "SBCL 1" "mREPL" 2))
         (c (add-instance set "yogi" "mREPL" 3)))
    (is (equal (list (list "yogi" a c) (list "SBCL 1" b))
               (instance-groups set)))
    (remove-instance set b)
    (is (equal (list (list "yogi" a c)) (instance-groups set)))))

(test a-split-shows-instances-side-by-side
  "A split adds to the ones that are shown; choosing one that is shown
keeps them; choosing another shows it alone."
  (let* ((set (make-instance-set))
         (a (add-instance set "g" "t" 1))
         (b (add-instance set "g" "t" 2 :split t))
         (c (add-instance set "g" "t" 3)))
    (is (equal (list c) (instance-set-shown set)))
    (select-instance set a)
    (add-instance set "g" "t" 4 :split t)
    (is (= 2 (length (instance-set-shown set))))
    (is (eq a (first (instance-set-shown set))))
    (select-instance set a)
    (is (= 2 (length (instance-set-shown set))))
    (select-instance set b)
    (is (equal (list b) (instance-set-shown set)))))

(test closing-a-split-instance-leaves-the-other
  "The instance beside the closed one is current and shown."
  (let* ((set (make-instance-set))
         (a (add-instance set "g" "t" 1))
         (b (add-instance set "g" "t" 2 :split t)))
    (is (eq a (remove-instance set b)))
    (is (equal (list a) (instance-set-shown set)))
    (let ((c (add-instance set "g" "t" 3 :split t)))
      (is (eq a (remove-instance set c)))
      (is (equal (list a) (instance-set-shown set))))))
