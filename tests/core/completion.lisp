(defpackage :yogi/tests/core/completion
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/completion
                #:fuzzy-filter
                #:fuzzy-match)
  (:documentation "Tests for YOGI/CORE/COMPLETION."))

(in-package :yogi/tests/core/completion)

;;; Code:

(in-suite core-suite)


;;; Code:

(test match-letters-in-order
  "The letters have to be there in order, and say where they are."
  (is (equal '(5 7 8) (nth-value 1 (fuzzy-match "mny" "/tmp/many"))))
  (is (null (fuzzy-match "ymn" "/tmp/many")))
  (is (null (fuzzy-match "manyy" "/tmp/many")))
  (is (null (fuzzy-match "x" "")))
  (is (null (fuzzy-match "abc" "ab"))))

(test empty-query-matches
  "An empty query matches everything, with nothing in it."
  (is (equal '(0d0 ()) (multiple-value-list (fuzzy-match "" "/tmp")))))

(test case-is-smart
  "A query in small letters ignores the case, one with a capital does
not."
  (is (fuzzy-match "many" "/tmp/MANY"))
  (is (fuzzy-match "Many" "/tmp/Many"))
  (is (null (fuzzy-match "Many" "/tmp/many"))))

(test better-matches-score-higher
  "Letters together, and at the start of a part of a path, score higher
than letters apart, and a shorter candidate scores higher."
  (flet ((score (query candidate)
           (fuzzy-match query candidate)))
    (is (> (score "many" "/tmp/many") (score "many" "/tmp/mxaxnxy")))
    (is (> (score "src" "/a/src") (score "src" "/a/xsrc")))
    (is (> (score "doc" "/home/doc") (score "doc" "/home/doc/old/deep")))))

(test filter-ranks-and-keeps-order
  "The filter drops what does not match, puts the best first, and keeps
the order of those that match as well."
  (let ((found (fuzzy-filter "ab" '("/ab" "/xyz" "/ab" "/a/b/xx")
                             :key #'identity)))
    (is (= 3 (length found)))
    (is (equal "/ab" (first (first found))))
    (is (equal "/a/b/xx" (first (third found))))
    (is (>= (second (first found)) (second (third found))))))
