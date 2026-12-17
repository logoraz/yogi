(defpackage :yogi/tests/core/fill
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/fill
                #:fill-break
                #:fill-paragraph-region
                #:fill-words)
  (:documentation "Tests for YOGI/CORE/FILL."))

(in-package :yogi/tests/core/fill)

;;; Code:

(in-suite core-suite)

(defun filled (style text point column)
  "Return TEXT as filling the paragraph at POINT does to it, or TEXT."
  (multiple-value-bind (start end new)
      (fill-paragraph-region style text point column)
    (if start
        (concatenate 'string (subseq text 0 start) new (subseq text end))
        text)))

(defun broken (style text column)
  "Return TEXT as typing a space at its end breaks it."
  (multiple-value-bind (start end prefix)
      (fill-break style text (length text) column)
    (if start
        (concatenate 'string (subseq text 0 start) (string #\Newline) prefix
                     (subseq text end) " ")
        (concatenate 'string text " "))))

(defun lines (&rest lines)
  "Return LINES as the lines of a text."
  (format nil "~{~A~^~%~}" lines))

(test words-are-set-to-a-column
  "Words go on lines of at most the column, a long word has its own, and
other lines start with the prefix."
  (is (string= (lines "aaa bbb" "ccc ddd" "eee")
               (fill-words "aaa  bbb ccc
 ddd   eee" 8 0 "")))
  (is (string= (lines "aa bb" "  cc")
               (fill-words "aa bb cc" 8 3 "  ")))
  (is (string= (lines "a" "loooooong" "b")
               (fill-words "a loooooong b" 5 0 "")))
  (is (string= "" (fill-words "  " 10 0 ""))))

(test text-paragraphs-are-filled-whole
  "A paragraph is the lines about the point that are not blank, and its
indent is kept."
  (let ((text (lines "aaa bbb ccc ddd" "eee" "" "zzz")))
    (is (string= (lines "aaa bbb" "ccc ddd" "eee" "" "zzz")
                 (filled :text text 2 8)))
    (is (string= text (filled :text text (length text) 8)))
    (is (string= (lines "aaa bbb ccc ddd eee" "" "zzz")
                 (filled :text text 2 30))))
  (is (string= (lines "  aaa bbb" "  ccc ddd")
               (filled :text (lines "  aaa bbb ccc" "  ddd") 2 10)))
  (is (string= "aaa" (filled :text "aaa" 1 10)))
  (is (string= (lines "" "") (filled :text (lines "" "") 0 10))))

(test markdown-items-quotes-and-code-are-told-apart
  "A list item has its text under its first word, a quote keeps its mark,
and code, headings and tables are left alone."
  (is (string= (lines "- aaa bbb" "  ccc ddd")
               (filled :markdown "- aaa bbb ccc ddd" 4 10)))
  (is (string= (lines "10. aaa bbb" "    ccc ddd")
               (filled :markdown (lines "10. aaa" "    bbb ccc ddd") 6 12)))
  (is (string= (lines "> aaa bbb" "> ccc ddd")
               (filled :markdown "> aaa bbb ccc ddd" 4 10)))
  (is (string= (lines "- one" "- two three four")
               (filled :markdown (lines "- one" "- two three" "  four") 12
                       20)))
  (let ((code (lines "```" "aaa bbb ccc ddd eee" "```")))
    (is (string= code (filled :markdown code 6 8))))
  (dolist (text '("# aaa bbb ccc ddd eee" "| aaa | bbb | ccc | ddd |"
                  "<div class=x>"))
    (is (string= text (filled :markdown text 3 8))))
  (is (string= (lines "aaa bbb" "ccc" "" "- x")
               (filled :markdown (lines "aaa bbb ccc" "" "- x") 2 8))))

(test lisp-comments-are-filled-with-their-semicolons
  "A run of whole line comments is filled with the same semicolons, and
code is left alone."
  (let ((text (lines "(defun f ()" "  ;; aaa bbb ccc ddd eee" "  ;; fff"
                     "  (g))")))
    (is (string= (lines "(defun f ()" "  ;; aaa bbb" "  ;; ccc ddd"
                        "  ;; eee fff" "  (g))")
                 (filled :lisp text 20 14))))
  (is (string= (lines ";; aaa bbb" ";; ccc" ";;" ";; ddd")
               (filled :lisp (lines ";; aaa bbb ccc" ";;" ";; ddd") 3 11)))
  (let ((code "(defun f (aaa bbb ccc) (list aaa bbb ccc))"))
    (is (string= code (filled :lisp code 10 10)))))

(test lisp-docstrings-are-filled-and-other-strings-not
  "The documentation of a definition is filled, and a string in code is
not."
  (let ((text (lines "(defun f (x)" "  \"aaa bbb ccc ddd eee fff.\"" "  x)")))
    (is (string= (lines "(defun f (x)" "  \"aaa bbb" "ccc ddd eee"
                        "fff.\"" "  x)")
                 (filled :lisp text 18 13))))
  (let ((text (lines "(defun f (x) \"aaa bbb ccc ddd eee" "second line" ""
                     "para two\" x)")))
    (is (string= (lines "(defun f (x) \"aaa bbb ccc" "ddd eee second line"
                        "" "para two\" x)")
                 (filled :lisp text 18 26))))
  (let ((code "(defun f (x) (format t \"aaa bbb ccc ddd eee fff\"))"))
    (is (string= code (filled :lisp code 30 10))))
  (let ((code "(defvar *x* \"aaa bbb ccc ddd eee fff\")"))
    (is (string= code (filled :lisp code 20 10))))
  (let ((text "(defvar *x* 1 \"aaa bbb ccc ddd\")"))
    (is (string= (lines "(defvar *x* 1 \"aaa" "bbb ccc ddd\")")
                 (filled :lisp text 20 21))))
  (let ((text "(defclass c () ((a :documentation \"aaa bbb ccc ddd\")))"))
    (is (string= (lines "(defclass c () ((a :documentation \"aaa bbb"
                        "ccc ddd\")))")
                 (filled :lisp text 40 45)))))

(test a-space-past-the-column-breaks-the-line
  "A line that has gone past the column breaks at the last blank that
fits, and starts the next with the indent."
  (is (string= (lines "aaa bbb ccc" "ddd eeee ")
               (broken :text "aaa bbb ccc ddd eeee" 11)))
  (is (string= "aaa bbb " (broken :text "aaa bbb" 11)))
  (is (string= (lines "  aaa bbb" "  ccc ddd ")
               (broken :text "  aaa bbb ccc ddd" 10)))
  (is (string= (lines "loooooong" "b ")
               (broken :text "loooooong b" 5))))

(test breaking-keeps-to-the-rules-of-the-style
  "Markdown breaks under the words of an item and after a quote mark, and
never in code or a heading; Lisp breaks only comments and docstrings."
  (is (string= (lines "- aaa bbb" "  ccc ddd ")
               (broken :markdown "- aaa bbb ccc ddd" 9)))
  (is (string= (lines "> aaa bbb" "> ccc ddd ")
               (broken :markdown "> aaa bbb ccc ddd" 9)))
  (is (string= "# aaa bbb ccc ddd " (broken :markdown "# aaa bbb ccc ddd" 9)))
  (is (string= (lines "```" "aaa bbb ccc ddd ")
               (broken :markdown (lines "```" "aaa bbb ccc ddd") 5)))
  (is (string= (lines "  ;; aaa bbb" "  ;; ccc ddd ")
               (broken :lisp "  ;; aaa bbb ccc ddd" 12)))
  (is (string= "(list aaa bbb ccc ddd " (broken :lisp "(list aaa bbb ccc ddd"
                                                 10)))
  (is (string= (lines "(defun f ()" "  \"aaa bbb" "ccc ddd ")
               (broken :lisp (lines "(defun f ()" "  \"aaa bbb ccc ddd")
                       10)))
  (let ((text (lines "(defun f (x)" "  \"aaa bbb ccc ddd")))
    (is (string= (concatenate 'string text " ")
                 (broken :lisp text 30)))))
