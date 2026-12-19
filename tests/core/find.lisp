(defpackage :yogi/tests/core/find
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:buffer-reload
                #:buffer-string
                #:buffer-undo
                #:make-scratch-buffer)
  (:import-from :yogi/core/regex
                #:make-matcher
                #:regex-error)
  (:import-from :yogi/core/find
                #:*find-limit*
                #:find-matches
                #:match-index-at
                #:match-index-before
                #:match-index-from
                #:match-replacement
                #:replace-matches)
  (:documentation "Tests for YOGI/CORE/FIND."))

(in-package :yogi/tests/core/find)

;;; Code:

(in-suite core-suite)

(defun scratch (text)
  "Return a scratch buffer that holds TEXT, with nothing to undo."
  (let ((buffer (make-scratch-buffer)))
    (buffer-reload buffer text)
    buffer))

(defun spans (matches)
  "Return MATCHES, a vector, as a list of (START . END)."
  (coerce matches 'list))

(test matches-are-found-line-by-line-from-the-first
  "Each match is where it is in the text, counted over the lines."
  (let ((buffer (scratch (format nil "ab ab~%xab~%ab"))))
    (is (equal '((0 . 2) (3 . 5) (7 . 9) (10 . 12))
               (spans (find-matches buffer (make-matcher "ab")))))))

(test no-query-finds-nothing
  "A matcher of NIL, which an empty query makes, finds no match."
  (is (zerop (length (find-matches (scratch "abc") nil))))
  (is (null (make-matcher ""))))

(test case-and-whole-words-are-asked-for
  "The case matters only when asked for, and a whole word is not part of
another."
  (let ((buffer (scratch "Foo foo food")))
    (is (= 3 (length (find-matches buffer (make-matcher "foo")))))
    (is (= 2 (length (find-matches buffer
                                   (make-matcher "foo"
                                                 :case-sensitive t)))))
    (is (equal '((0 . 3) (4 . 7))
               (spans (find-matches buffer
                                    (make-matcher "foo"
                                                  :whole-word t)))))))

(test a-regular-expression-matches-within-a-line
  "A regular expression finds what it says, and a bad one signals."
  (let ((buffer (scratch (format nil "a1 b22~%c333"))))
    (is (equal '((1 . 2) (4 . 6) (8 . 11))
               (spans (find-matches buffer
                                    (make-matcher "[0-9]+" :regex t)))))
    (signals regex-error (make-matcher "(" :regex t))))

(test an-empty-match-is-left-out
  "A pattern that can match nothing does not make matches of nothing."
  (let ((buffer (scratch "aaa")))
    (is (equal '((0 . 3))
               (spans (find-matches buffer
                                    (make-matcher "a*" :regex t)))))))

(test long-lines-are-looked-through-whole
  "A match past the thousandth character of a line is found."
  (let ((buffer (scratch (concatenate 'string
                                      (make-string 2000
                                                   :initial-element #\a)
                                      "needle"))))
    (is (equal '((2000 . 2006))
               (spans (find-matches buffer (make-matcher "needle")))))))

(test only-so-many-matches-are-kept
  "The matches that are kept are the first *FIND-LIMIT*."
  (let ((buffer (scratch (make-string 50 :initial-element #\a)))
        (*find-limit* 10))
    (is (= 10 (length (find-matches buffer (make-matcher "a")))))))

(test the-next-and-the-previous-match-are-found-by-place
  "The first match at or after a place, and the last before it, are
picked from the vector, or NIL when there is none."
  (let ((matches (vector '(0 . 2) '(5 . 7) '(9 . 11))))
    (is (= 0 (match-index-from matches 0)))
    (is (= 1 (match-index-from matches 1)))
    (is (= 1 (match-index-from matches 5)))
    (is (null (match-index-from matches 10)))
    (is (null (match-index-before matches 0)))
    (is (= 0 (match-index-before matches 5)))
    (is (= 2 (match-index-before matches 100)))
    (is (null (match-index-before (vector) 3)))))

(test the-selected-text-is-a-match-when-it-goes-from-start-to-end
  "A selection that is just a match is the current match."
  (let ((matches (vector '(0 . 2) '(5 . 7))))
    (is (= 1 (match-index-at matches 5 7)))
    (is (null (match-index-at matches 5 6)))
    (is (null (match-index-at matches 3 4)))))

(test a-plain-replacement-is-the-text-as-it-is
  "A text that is not a regular expression is put in as typed, with its
dollars."
  (let* ((buffer (scratch "cost x"))
         (matcher (make-matcher "x"))
         (match (svref (find-matches buffer matcher) 0)))
    (is (string= "$1 and \\n" (match-replacement buffer matcher match
                                                 "$1 and \\n")))))

(test a-regular-replacement-has-its-groups
  "A regular expression has $0, the groups and the escapes in what
replaces a match."
  (let* ((buffer (scratch "key=value"))
         (matcher (make-matcher "(\\w+)=(\\w+)" :regex t))
         (match (svref (find-matches buffer matcher) 0)))
    (is (string= "value:key [key=value]"
                 (match-replacement buffer matcher match
                                    "$2:$1 [$0]")))))

(test replacing-all-is-one-change-that-one-undo-takes-back
  "All the matches are replaced, later ones in a line too, and undo puts
them all back."
  (let* ((buffer (scratch (format nil "one two one~%one")))
         (matcher (make-matcher "one"))
         (matches (find-matches buffer matcher)))
    (is (= 3 (replace-matches buffer matcher matches "1")))
    (is (string= (format nil "1 two 1~%1") (buffer-string buffer)))
    (buffer-undo buffer)
    (is (string= (format nil "one two one~%one")
                 (buffer-string buffer)))))

(test replacing-one-match-leaves-the-rest
  "Replacing one match changes that and nothing else."
  (let* ((buffer (scratch "aXbXc"))
         (matcher (make-matcher "X"))
         (matches (find-matches buffer matcher)))
    (is (= 1 (replace-matches buffer matcher (list (svref matches 1))
                              "--")))
    (is (string= "aXb--c" (buffer-string buffer)))))
