(defpackage :yogi/tests/core/regex
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/regex
                #:compile-regex
                #:expand-replacement
                #:glob-regex
                #:regex-error
                #:regex-scan
                #:file-hit-count
                #:file-hit-lines
                #:file-hit-name
                #:glob-matches-p
                #:line-hit-number
                #:line-hit-ranges
                #:line-hit-text
                #:line-ranges
                #:make-matcher
                #:parse-globs
                #:replace-in-file
                #:replace-in-text
                #:search-content)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:documentation "Tests for the regex engine and text search.

Tests for YOGI/CORE/REGEX.

Tests for YOGI/CORE/REGEX."))

(in-package :yogi/tests/core/regex)

;;; Regex

(in-suite core-suite)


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

;;; Grep

(in-suite core-suite)


;;; Code:

(defparameter *tree*
  `(("a.lisp" . ,(format nil "one needle~%two~%needle needle~%"))
    ("b.txt" . "no match here")
    ("Case.txt" . "Needle and NEEDLE")
    (".git" . (("config" . "needle")))
    (".hidden" . (("h.txt" . "needle")))
    ("docs" . (("n.md" . "a needle in docs")
               ("deep" . (("d.lisp" . "needle deep")))))
    ("bin.dat" . ,(format nil "needle~Cx" (code-char 0))))
  "The files the tests look through.")

(defun searched (root query &rest keys &key include exclude
                                          &allow-other-keys)
  "Return the file hits for QUERY under ROOT, as a list of the name and
the count of matches of each. KEYS go to MAKE-MATCHER; INCLUDE and
EXCLUDE are the text of globs."
  (let ((matcher (apply #'make-matcher query
                        (loop :for (key value) :on keys :by #'cddr
                              :unless (member key '(:include :exclude))
                                :append (list key value))))
        (hits '()))
    (search-content root matcher
                    :include (parse-globs include)
                    :exclude (parse-globs exclude)
                    :on-batch (lambda (batch)
                                (dolist (hit batch)
                                  (push (list (file-hit-name hit)
                                              (file-hit-count hit))
                                        hits))))
    (nreverse hits)))

(test matcher-literal
  "A text is found with the case ignored unless it matters."
  (let ((matcher (make-matcher "Ab")))
    (is (equal '((1 . 3) (4 . 6)) (line-ranges matcher "xab aB")))
    (is (null (line-ranges matcher "none"))))
  (is (equal '((1 . 3))
             (line-ranges (make-matcher "ab" :case-sensitive t)
                          "xab aB")))
  (is (null (make-matcher ""))))

(test matcher-whole-word
  "A whole word has no word character beside it."
  (let ((matcher (make-matcher "cat" :whole-word t)))
    (is (equal '((2 . 5)) (line-ranges matcher "a cat concat")))
    (is (null (line-ranges matcher "concatenate")))))

(test matcher-regex
  "A regular expression is found, and a wrong one is told."
  (let ((matcher (make-matcher "a+b" :regex t)))
    (is (equal '((0 . 3) (4 . 6)) (line-ranges matcher "aab ab")))
    (is (null (line-ranges (make-matcher "^b" :regex t) "ab"))))
  (is (equal '((2 . 5))
             (line-ranges (make-matcher "cat" :regex t :whole-word t)
                          "a cat concat")))
  (signals regex-error (make-matcher "(" :regex t)))

(test matcher-empty-matches
  "A match with nothing in it is left out."
  (is (null (line-ranges (make-matcher "x*" :regex t) "abc"))))

(test globs-match
  "A glob with no slash is about names, and one with a slash about paths."
  (let ((globs (parse-globs "*.lisp, docs")))
    (is (glob-matches-p globs "a.lisp"))
    (is (glob-matches-p globs "x/y/a.lisp"))
    (is (glob-matches-p globs "docs/n.md"))
    (is (not (glob-matches-p globs "b.txt"))))
  (let ((globs (parse-globs "code/base")))
    (is (glob-matches-p globs "code/base"))
    (is (glob-matches-p globs "code/base/a.lisp"))
    (is (not (glob-matches-p globs "code/view/a.lisp"))))
  (is (null (parse-globs "")))
  (is (null (parse-globs " , ")))
  (is (glob-matches-p (parse-globs "./src/") "src/x")))

(test search-finds-in-order
  "The files come in the order of a listing, folders first."
  (with-temp-tree (root *tree*)
    (is (equal '((".hidden/h.txt" 1) ("docs/deep/d.lisp" 1)
                 ("docs/n.md" 1) ("a.lisp" 3) ("Case.txt" 2))
               (searched root "needle")))))

(test search-skips
  "Version control, binary files and nothing else are left out."
  (with-temp-tree (root *tree*)
    (let ((names (mapcar #'first (searched root "needle"))))
      (is (not (member ".git/config" names :test #'string=)))
      (is (not (member "bin.dat" names :test #'string=)))
      (is (member ".hidden/h.txt" names :test #'string=)))))

(test search-case
  "Case matters when asked."
  (with-temp-tree (root *tree*)
    (is (equal '(("Case.txt" 1))
               (searched root "Needle" :case-sensitive t)))))

(test search-include-exclude
  "Globs narrow the files."
  (with-temp-tree (root *tree*)
    (is (equal '(("docs/deep/d.lisp" 1) ("a.lisp" 3))
               (searched root "needle" :include "*.lisp")))
    (is (not (member "docs/n.md"
                     (mapcar #'first
                             (searched root "needle" :exclude "docs"))
                     :test #'string=)))
    (is (equal '(("docs/deep/d.lisp" 1) ("docs/n.md" 1))
               (searched root "needle" :include "docs")))))

(test search-lines
  "A file hit holds the lines and where the matches are in them."
  (with-temp-tree (root *tree*)
    (let ((hit nil))
      (search-content root (make-matcher "needle")
                      :include (parse-globs "a.lisp")
                      :on-batch (lambda (batch) (setf hit (first batch))))
      (is (equal '(1 3) (mapcar #'line-hit-number (file-hit-lines hit))))
      (is (equal "one needle"
                 (line-hit-text (first (file-hit-lines hit)))))
      (is (equal '((0 . 6) (7 . 13))
                 (line-hit-ranges (second (file-hit-lines hit))))))))

(test search-limit
  "The search stops at the most matches, and says so."
  (with-temp-tree (root *tree*)
    (multiple-value-bind (looked truncated)
        (search-content root (make-matcher "needle") :max-matches 1
                                                     :on-batch #'identity)
      (is (plusp looked))
      (is (eq t truncated)))))

(test search-cancel
  "A search that is cancelled hands over nothing more."
  (with-temp-tree (root *tree*)
    (let ((count 0))
      (search-content root (make-matcher "needle")
                      :cancelled-p (constantly t)
                      :on-batch (lambda (batch) (incf count (length batch))))
      (is (zerop count)))))

(test replace-text
  "Matches are put in place, line ends are kept."
  (multiple-value-bind (text count)
      (replace-in-text (format nil "a b~C~%b b~%c" #\Return)
                       (make-matcher "b") "X")
    (is (= 3 count))
    (is (equal (format nil "a X~C~%X X~%c" #\Return) text)))
  (multiple-value-bind (text count)
      (replace-in-text (format nil "b b~%b b") (make-matcher "b") "X"
                       :only '(2 . 2))
    (is (= 1 count))
    (is (equal (format nil "b b~%b X") text))))

(test replace-regex
  "A regular expression can use its groups."
  (multiple-value-bind (text count)
      (replace-in-text "john smith" (make-matcher "(\\w+) (\\w+)" :regex t)
                       "$2, $1")
    (is (= 1 count))
    (is (equal "smith, john" text)))
  (is (equal "$1" (replace-in-text "a" (make-matcher "a") "$1"))))

(test replace-file
  "A file is written when something was put in place."
  (with-temp-tree (root '(("f.txt" . "foo bar foo")))
    (let ((path (tree-path root "f.txt")))
      (is (= 2 (replace-in-file path (make-matcher "foo") "baz")))
      (is (equal "baz bar baz"
                 (with-open-file (in path)
                   (read-line in))))
      (is (= 0 (replace-in-file path (make-matcher "nope") "x"))))))
