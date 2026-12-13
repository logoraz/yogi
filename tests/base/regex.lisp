(defpackage :yogi/tests/base/regex
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/regex
                #:compile-regex
                #:expand-replacement
                #:glob-regex
                #:regex-error
                #:regex-scan)
  (:documentation "Tests for YOGI/BASE/REGEX."))

(in-package :yogi/tests/base/regex)

(in-suite base-suite)


;;; Code:

(defun found (pattern string &key case-insensitive)
  "Return the text that PATTERN matches first in STRING, or NIL."
  (multiple-value-bind (start end)
      (regex-scan (compile-regex pattern
                                 :case-insensitive case-insensitive)
                  string)
    (and start (subseq string start end))))

(test literals-and-dots
  "Characters match themselves, and a dot is any one."
  (is (equal "bc" (found "bc" "abcd")))
  (is (equal "axc" (found "a.c" "zaxcz")))
  (is (null (found "a.c" "ac"))))

(test sets
  "Sets take ranges, classes and negation."
  (is (equal "c" (found "[a-c]" "xyzc")))
  (is (equal "x" (found "[^0-9]" "12x")))
  (is (equal "12" (found "[\\d]+" "ab12")))
  (is (equal "]" (found "[]]" "a]"))))

(test classes
  "The class escapes match what they should."
  (is (equal "123" (found "\\d+" "ab123")))
  (is (equal "ab_1" (found "\\w+" "  ab_1 ")))
  (is (equal "  " (found "\\s+" "a  b")))
  (is (equal "x" (found "\\D" "12x"))))

(test repeats
  "Repeats are greedy unless a question mark follows."
  (is (equal "aaa" (found "a+" "baaab")))
  (is (equal "a" (found "a+?" "baaab")))
  (is (equal "" (found "x*" "abc")))
  (is (equal "aa" (found "a{2}" "aaaa")))
  (is (equal "aaa" (found "a{2,3}" "aaaa")))
  (is (equal "aaaa" (found "a{2,}" "aaaa")))
  (is (equal "ab" (found "ab?" "abb"))))

(test anchors-and-edges
  "Anchors hold the ends and word edges the edges of words."
  (is (equal "ab" (found "^ab" "abab")))
  (is (null (found "^b" "ab")))
  (is (equal "b" (found "b$" "abab")))
  (is (equal "cat" (found "\\bcat\\b" "a cat sat")))
  (is (null (found "\\bcat\\b" "concatenate")))
  (is (equal "cat" (found "\\Bcat" "concat"))))

(test groups-and-alternatives
  "Groups capture, and bars choose."
  (is (equal "dog" (found "cat|dog" "hot dog")))
  (is (equal "abab" (found "(?:ab)+" "ababc")))
  (multiple-value-bind (start end registers)
      (regex-scan (compile-regex "(a+)(b+)") "xaabbb")
    (is (= 1 start))
    (is (= 6 end))
    (is (equal '(1 3 3 6) (coerce (subseq registers 2) 'list)))))

(test back-references
  "A back reference matches what its group did."
  (is (equal "abab" (found "(ab)\\1" "xababx")))
  (is (null (found "(a)\\1" "ab"))))

(test case-insensitive
  "The case is ignored when asked, in sets as well."
  (is (equal "ABC" (found "abc" "xABCx" :case-insensitive t)))
  (is (null (found "abc" "xABCx")))
  (is (equal "Q" (found "[a-z]" "1Q" :case-insensitive t))))

(test scan-start
  "A scan from a place finds the next match."
  (let ((regex (compile-regex "a")))
    (is (= 3 (regex-scan regex "abca" 1)))))

(test errors
  "A wrong pattern is told."
  (signals regex-error (compile-regex "(a"))
  (signals regex-error (compile-regex "a)"))
  (signals regex-error (compile-regex "[a"))
  (signals regex-error (compile-regex "*a"))
  (signals regex-error (compile-regex "a\\"))
  (signals regex-error (compile-regex "(a)\\2"))
  (signals regex-error (compile-regex "a{3,2}")))

(test braces-as-text
  "A brace that makes no count is an ordinary character."
  (is (equal "a{x" (found "a{x" "a{x")))
  (is (equal "}" (found "}" "a}"))))

(test deep-matches
  "A long line with a greedy repeat is no harm."
  (let ((line (make-string 5000 :initial-element #\a)))
    (is (= 5000 (length (found "a*" line))))))

(test replacements
  "The groups and escapes of a replacement are put in."
  (is (equal "b-a" (expand-replacement "$2-$1" "ab" 0 2 #(0 2 0 1 1 2))))
  (is (equal "[ab]" (expand-replacement "[$&]" "ab" 0 2 nil)))
  (is (equal "$" (expand-replacement "$$" "ab" 0 2 nil)))
  (is (equal (format nil "a~%b") (expand-replacement "a\\nb" "x" 0 1 nil)))
  (is (equal "" (expand-replacement "$3" "ab" 0 2 #(0 2)))))

(test globs
  "A glob says a pattern for a whole string."
  (flet ((hit (glob string)
           (and (regex-scan (compile-regex (glob-regex glob)) string) t)))
    (is (hit "*.lisp" "a.lisp"))
    (is (not (hit "*.lisp" "dir/a.lisp")))
    (is (hit "**/*.lisp" "dir/deep/a.lisp"))
    (is (hit "a?c" "abc"))
    (is (hit "*.{c,h}" "x.h"))
    (is (not (hit "*.{c,h}" "x.o")))
    (is (hit "a.b" "a.b"))
    (is (not (hit "a.b" "axb")))))
