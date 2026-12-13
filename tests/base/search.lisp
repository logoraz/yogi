(defpackage :yogi/tests/base/search
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/search
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:hit-score
                #:merge-hits
                #:search-files)
  (:documentation "Tests for YOGI/BASE/SEARCH."))

(in-package :yogi/tests/base/search)

(in-suite base-suite)


;;; Code:

(defparameter *tree*
  '("top.txt"
    (".hidden" . ("secret.txt"))
    ("docs" . ("notes.txt" ("deep" . ("notes-deep.txt"))))
    ("src" . ("main.lisp" "notes.lisp")))
  "The files the tests look through.")

(defun found (root query &rest keys)
  "Return the names of the hits for QUERY under ROOT, in the order they
were handed over, and the number looked at."
  (let ((names '()))
    (let ((looked (apply #'search-files root query
                         :on-batch (lambda (hits)
                                     (dolist (hit hits)
                                       (push (hit-name hit) names)))
                         keys)))
      (values (nreverse names) looked))))

(test search-finds-by-path
  "A query matches the path from the root, in directories too."
  (with-temp-tree (root *tree*)
    (is (equal '("docs/notes.txt" "src/notes.lisp"
                 "docs/deep/notes-deep.txt")
               (sort (found root "notes") #'<
                     :key (lambda (name) (length name)))))
    (is (member "src" (found root "src") :test #'string=))
    (is (member "src/main.lisp" (found root "srcmain")
                :test #'string=))))

(test search-goes-near-first
  "Entries near the root are handed over before the far ones."
  (with-temp-tree (root *tree*)
    (let ((names (found root "notes")))
      (is (< (position "docs/notes.txt" names :test #'string=)
             (position "docs/deep/notes-deep.txt" names
                       :test #'string=))))))

(test search-leaves-out-hidden
  "Hidden entries are looked through only when asked."
  (with-temp-tree (root *tree*)
    (is (null (found root "secret")))
    (is (equal '(".hidden/secret.txt")
               (found root "secret" :show-hidden t)))))

(test empty-query-finds-nothing
  "Nothing is looked at when nothing is asked."
  (with-temp-tree (root *tree*)
    (multiple-value-bind (names looked) (found root "")
      (is (null names))
      (is (zerop looked)))))

(test search-batches
  "Hits come in batches as the search goes, and none are lost."
  (with-temp-tree (root *tree*)
    (let ((batches '()))
      (search-files root "t" :batch-size 2
                             :on-batch (lambda (hits)
                                         (push (length hits) batches)))
      (is (< 1 (length batches)))
      (is (= (length (found root "t")) (reduce #'+ batches))))))

(test search-stops-when-cancelled
  "A search that is told to stop hands over nothing more."
  (with-temp-tree (root *tree*)
    (let ((names '()))
      (search-files root "t" :cancelled-p (constantly t)
                             :on-batch (lambda (hits)
                                         (push hits names)))
      (is (null names)))))

(test search-marks-directories
  "A hit says whether it is a directory, and has its path."
  (with-temp-tree (root *tree*)
    (let ((hits '()))
      (search-files root "docs"
                    :on-batch (lambda (batch)
                                (setf hits (append hits batch))))
      (let ((hit (find "docs" hits :key #'hit-name :test #'string=)))
        (is (hit-directory-p hit))
        (is (string= (tree-path root "docs") (hit-path hit)))))))

(test merge-keeps-the-best
  "Hits are merged best first, and only the best are kept."
  (with-temp-tree (root *tree*)
    (let ((hits '()))
      (search-files root "t"
                    :on-batch (lambda (batch)
                                (setf hits (merge-hits hits batch 3))))
      (is (= 3 (length hits)))
      (is (apply #'>= (mapcar #'hit-score hits))))))
