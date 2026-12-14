(defpackage :yogi/tests/base/lisp
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/lisp
                #:*eval-package*
                #:common-prefix
                #:complete-symbol
                #:eval-text
                #:indentation
                #:last-sexp
                #:line-indents
                #:scan
                #:toplevel-form)
  (:documentation "Tests for YOGI/BASE/LISP."))

(in-package :yogi/tests/base/lisp)

(in-suite base-suite)


;;; Code:

(defun kinds (text)
  "Return the kinds and the texts of the tokens of TEXT."
  (loop :for (start end kind) :in (scan text)
        :collect (list kind (subseq text start end))))

(test scan-colors-the-parts-of-a-form
  "Definers, names, keywords, strings and comments each have a kind."
  (is (equal '((:definer "defun") (:defined "locutus")
               (:lambda-keyword "&aux") (:keyword ":key")
               (:string "\"s\"") (:number "42") (:comment "; hi"))
             (kinds "(defun locutus (&aux) :key \"s\" 42) ; hi")))
  (is (equal '((:special "let") (:lambda-keyword "&optional"))
             (kinds "(let (&optional))"))))

(test scan-knows-reader-syntax
  "Quotes, characters, uninterned symbols and block comments."
  (is (equal '((:quote "'") (:uninterned "#:x") (:character "#\\a")
               (:comment "#| a |#") (:namespace "cl:"))
             (kinds (format nil "'#:x #\\a #| a |# cl:car")))))

(test scan-reads-numbers-without-making-symbols
  "Numbers are told by their look, and no symbol is made of a token."
  (is (equal '((:number "42") (:number "-1.5e3") (:number "1/2")
               (:number ".5"))
             (kinds "42 -1.5e3 1/2 .5 + 1e x")))
  (scan "locutus-never-seen-before")
  (is (null (find-symbol "LOCUTUS-NEVER-SEEN-BEFORE" :cl-user))))

(test scan-runs-an-open-string-to-the-end
  "A string that is not closed is a string to the end of the text."
  (is (equal '((:string "\"abc")) (kinds "\"abc"))))

(test last-sexp-finds-the-form-before-point
  "The form before point is a list, a symbol or a string, with its quote."
  (let ((text "(a (b c)) 'd \"e\""))
    (is (equal '(0 9) (multiple-value-list (last-sexp text 9))))
    (is (equal '(10 12) (multiple-value-list (last-sexp text 12))))
    (is (equal '(13 16) (multiple-value-list
                         (last-sexp text (length text)))))
    (is (equal '(3 8) (multiple-value-list (last-sexp text 8))))
    (is (equal '(6 7) (multiple-value-list (last-sexp text 7))))
    (is (null (last-sexp "  " 2)))))

(test toplevel-form-is-the-one-point-is-in
  "A position in a form gives that form, and one after it gives it too."
  (let ((text (format nil "(a (b))~%(c)")))
    (is (equal '(0 7) (multiple-value-list (toplevel-form text 3))))
    (is (equal '(8 11) (multiple-value-list (toplevel-form text 10))))
    (is (equal '(0 7) (multiple-value-list (toplevel-form text 7))))))

(test eval-text-gives-the-value
  "Evaluating gives the printed value, and an error says what it was."
  (multiple-value-bind (text errorp) (eval-text "(+ 1 2)")
    (is (string= "3" text))
    (is (null errorp)))
  (is (string= "1, 2" (eval-text "(values 1 2)")))
  (multiple-value-bind (text errorp) (eval-text "(car 1)")
    (is (not (zerop (length text))))
    (is (eq t errorp)))
  (is (search "hi" (eval-text "(progn (princ \"hi\") 1)"))))

(test eval-text-keeps-its-package
  "An IN-PACKAGE in a text changes the package of the next one."
  (let ((*eval-package* (find-package :cl-user)))
    (eval-text "(in-package :keyword)")
    (is (eq (find-package :keyword) *eval-package*))))

(test complete-symbol-finds-names
  "A prefix gives the names that begin with it, after a colon too."
  (let ((*eval-package* (find-package :cl-user)))
    (is (member "defun" (complete-symbol "defu") :test #'string=))
    (is (member "cl:string-upcase" (complete-symbol "cl:string-u")
                :test #'string=))
    (is (member ":test" (complete-symbol ":te") :test #'string=))
    (is (member "common-lisp-user:" (complete-symbol "common-lisp-u")
                :test #'string=)
        "A package name completes.")))

(test common-prefix-is-shared
  "The common prefix of some names, and of none."
  (is (string= "string-" (common-prefix '("string-up" "string-down"))))
  (is (string= "" (common-prefix '())))
  (is (string= "ab" (common-prefix '("ab")))))

(defun indent-of (text)
  "Return the column the last line of TEXT is indented to."
  (indentation text (1+ (position #\Newline text :from-end t))))

(test indentation-of-calls-and-bodies
  "A call lines up with its first argument, a body is 2 in, an if has 4
and 2, and the clauses of a loop line up."
  (is (= 0 (indentation "" 0)))
  (is (= 0 (indent-of (format nil "(foo)~%"))))
  (is (= 1 (indent-of (format nil "(foo~%"))))
  (is (= 5 (indent-of (format nil "(foo a~%"))))
  (is (= 4 (indent-of (format nil "(if a~%"))))
  (is (= 2 (indent-of (format nil "(if a~%    b~%"))))
  (is (= 2 (indent-of (format nil "(progn~%"))))
  (is (= 4 (indent-of (format nil "(defun f~%"))))
  (is (= 2 (indent-of (format nil "(defun f ()~%"))))
  (is (= 2 (indent-of (format nil "(when x~%"))))
  (is (= 4 (indent-of (format nil "(when~%"))))
  (is (= 2 (indent-of (format nil "(let ((a 1))~%"))))
  (is (= 2 (indent-of (format nil "(with-open-file (s p)~%"))))
  (is (= 6 (indent-of (format nil "(loop for x in y~%"))))
  (is (= 2 (indent-of (format nil "(loop~%"))))
  (is (= 2 (indent-of (format nil "(loop (foo)~%")))
      "A loop of forms has its body 2 in, and the forms are no clauses.")
  (is (= 6 (indent-of (format nil "(let ((a 1)~%")))
      "The bindings line up."))

(test indentation-of-data-and-nesting
  "Data lines up with its first element, as a list with a form as head,
and a nested call lines up with its own first argument."
  (is (= 2 (indent-of (format nil "'(a b~%"))))
  (is (= 2 (indent-of (format nil "'(a~%"))))
  (is (= 7 (indent-of (format nil "(f (if a~%"))) "The inner if is 4.")
  (is (= 1 (indent-of (format nil "((a b)~%"))))
  (is (= 3 (indent-of (format nil "(f (g x)~%")))
      "A call lines up with the first argument.")
  (is (= 0 (indent-of (format nil "(foo)~%(bar)~%")))))

(test indentation-leaves-strings-and-comments
  "No indent is given in a string or a block comment, and parentheses in
a line comment, a string or a character count for nothing."
  (is (null (indent-of (format nil "(foo \"a~%"))))
  (is (null (indent-of (format nil "#| a~%"))))
  (is (= 0 (indent-of (format nil "#| a |#~%"))))
  (is (= 1 (indent-of (format nil "(a ; )~%"))))
  (is (= 3 (indent-of (format nil "(f \"(\"~%"))))
  (is (= 3 (indent-of (format nil "(f #\\(~%")))))

(test indentation-knows-macros-of-the-image
  "A macro of the image that has a body is indented by its parameters."
  (is (= 2 (indent-of (format nil "(with-output-to-string (s)~%"))))
  (is (= 4 (indent-of (format nil "(define-foo x~%"))))
  (is (= 2 (indent-of (format nil "(restart-case x~%")))))

(test line-indents-of-a-region
  "Each line that moves is given, blank lines and lines that are right
are not."
  (let ((text (format nil "(defun f (x)~%x~%~%    (g x))")))
    (is (equal '((13 0 2) (16 4 2))
               (line-indents text 0 (length text))))))

(test line-indents-follow-the-lines-before
  "A region is indented a line after the other, so that a line lines up
with the lines before it as they are by then, not as they were."
  (let* ((text (format nil "(let ((a 1)~%(b 2))~%(foo a~%b))"))
         (indents (line-indents text 0 (length text))))
    (is (equal '((12 0 6) (19 0 2) (26 0 7)) indents))))

(test indentation-of-clauses
  "The functions of flet and the clauses of handler-case have their body
2 in from the parenthesis, and a function quote is no data."
  (is (= 9 (indent-of (format nil "(flet ((f (z)~%"))))
  (is (= 4 (indent-of (format nil "(handler-case (f)~%  (error (e)~%"))))
  (is (= 2 (indent-of (format nil "(handler-case (f)~%"))))
  (is (= 4 (indent-of (format nil "#'(lambda (x)~%"))))
  (is (= 12 (indent-of (format nil "(mapcar #'(lambda (x)~%")))))
