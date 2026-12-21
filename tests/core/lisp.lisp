(defpackage :yogi/tests/core/lisp
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/lisp
                #:*eval-package*
                #:bracket-partner
                #:common-prefix
                #:complete-symbol
                #:eval-text
                #:indentation
                #:last-sexp
                #:line-indents
                #:scan
                #:toplevel-form
                #:backspace
                #:backward-sexp
                #:backward-up-list
                #:barf-backward
                #:barf-forward
                #:block-comment-edits
                #:close-paren
                #:comment-edits
                #:delete-forward
                #:double-quote
                #:down-list
                #:forward-sexp
                #:forward-up-list
                #:join
                #:kill-line-region
                #:kill-sexp-region
                #:open-paren
                #:raise
                #:slurp-backward
                #:slurp-forward
                #:splice
                #:split
                #:wrap-round)
  (:import-from :yogi/core/rect
                #:apply-edits)
  (:documentation "Tests for Lisp scanning, evaluation and editing.

Tests for YOGI/CORE/LISP.

Tests for YOGI/CORE/LISP."))

(in-package :yogi/tests/core/lisp)

;;; Lisp

(in-suite core-suite)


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

(test scan-comments-the-form-a-feature-test-skips
  "#+nil and #-sbcl skip the form after them, and #+sbcl does not."
  (is (equal '((:comment "#+nil (a b (c))") (:keyword ":k"))
             (kinds (format nil "#+nil (a b (c)) :k"))))
  (is (equal '((:comment "#-sbcl \"s\"")) (kinds "#-sbcl \"s\"")))
  (is (equal '((:comment "#+(and sbcl (not sbcl)) x"))
             (kinds "#+(and sbcl (not sbcl)) x")))
  (is (equal '((:feature-test "#+") (:keyword ":sbcl") (:keyword ":k"))
             (kinds "#+sbcl :sbcl :k")))
  (is (equal '((:comment "#+nil #+sbcl x"))
             (kinds "#+nil #+sbcl x")))
  (is (equal '((:comment "#+nil")) (kinds "#+nil"))))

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

;;; Lisp-edit

(in-suite core-suite)


;;; Code:

(defun result (function marked)
  "Call FUNCTION on the text MARKED, whose | is the cursor, and return
the text after what it asks for, with the | where the cursor is then, or
NIL when it asks for nothing."
  (let* ((point (position #\| marked))
         (text (remove #\| marked))
         (answer (funcall function text point)))
    (when answer
      (destructuring-bind (edits cursor) answer
        (let ((new (apply-edits text edits)))
          (format nil "~A|~A" (subseq new 0 cursor)
                  (subseq new cursor)))))))

(defun region (function marked)
  "Return what FUNCTION says to kill in MARKED, as a string."
  (let* ((point (position #\| marked))
         (text (remove #\| marked))
         (answer (funcall function text point)))
    (when answer
      (subseq text (first answer) (second answer)))))

(test pairs
  "A parenthesis, or a quote, comes as a pair, with a space where one is
needed, and not in a string or a comment."
  (is (string= "foo (|)" (result #'open-paren "foo |")))
  (is (string= "foo (|) bar" (result #'open-paren "foo|bar")))
  (is (string= "(a (|) b)" (result #'open-paren "(a |b)")))
  (is (null (result #'open-paren "\"a |b\"")))
  (is (null (result #'open-paren "; a |b")))
  (is (string= "(a \"|\")" (result #'double-quote "(a |)")))
  (is (string= "\"a\"|" (result #'double-quote "\"a|\"")))
  (is (string= "\"a \\\"|b\"" (result #'double-quote "\"a |b\""))))

(test closing
  "A closing parenthesis goes to the end of the list and takes the blanks
before it away."
  (is (string= "(a b)| c" (result #'close-paren "(a b |) c")))
  (is (string= "(a b)|" (result #'close-paren "(a b   |   )")))
  (is (null (result #'close-paren "a |b"))))

(test deleting
  "An empty pair goes together; a delimiter that is not empty is moved
over."
  (is (string= "|" (result #'backspace "(|)")))
  (is (string= "(a|)" (result #'backspace "(a)|")))
  (is (null (result #'backspace "ab|")))
  (is (string= "|" (result #'delete-forward "|()")))
  (is (string= "(|a)" (result #'delete-forward "|(a)"))))

(test killing
  "C-k keeps the parentheses balanced."
  (is (string= "bar baz" (region #'kill-line-region "(foo |bar baz)")))
  (is (string= (format nil "(bar~%baz) quux")
               (region #'kill-line-region
                       (format nil "(foo |(bar~%baz) quux)"))))
  (is (string= (format nil "   ~%")
               (region #'kill-line-region (format nil "foo|   ~%next"))))
  (is (string= "def" (region #'kill-line-region "\"abc |def\" x")))
  (is (string= "(b c)" (region #'kill-sexp-region "(a |(b c) d)"))))

(test slurping-and-barfing
  "The parentheses of a list move past a form, or back from it."
  (is (string= "(a |b c) d" (result #'slurp-forward "(a |b) c d")))
  (is (string= "x (y a |b)" (result #'slurp-backward "x y (a |b)")))
  (is (string= "(a |b) c" (result #'barf-forward "(a |b c)")))
  (is (string= "(|) a" (result #'barf-forward "(|a)")))
  (is (string= "a (|b c)" (result #'barf-backward "(a |b c)")))
  (is (null (result #'slurp-forward "(a |b)"))))

(test restructuring
  "Wrap, splice, raise, split and join."
  (is (string= "(a (|b) c)" (result #'wrap-round "(a |b c)")))
  (is (string= "(a b |c d)" (result #'splice "(a (b |c) d)")))
  (is (string= "(a |c d)" (result #'raise "(a (b |c) d)")))
  (is (string= "(a b)| (c d)" (result #'split "(a b | c d)")))
  (is (string= "(a \"b\"| \"c\")" (result #'split "(a \"b |c\")")))
  (is (string= "(a|  b)" (result #'join "(a) | (b)"))))

(test moving-by-forms
  "The cursor moves over forms, and up and down lists."
  (is (string= "(a (b c)| d)" (result #'forward-sexp "(a |(b c) d)")))
  (is (string= "(a |(b c) d)" (result #'backward-sexp "(a (b c)| d)")))
  (is (string= "(a |(b c) d)" (result #'backward-up-list "(a (b |c) d)")))
  (is (string= "(a (b c)| d)" (result #'forward-up-list "(a (b |c) d)")))
  (is (string= "(a (|b c) d)" (result #'down-list "(a |(b c) d)"))))

(test commenting
  "Lines are commented at the indent of the least indented, and taken out
of comments when they all are in one."
  (let ((text (format nil "(a)~%  (b)~%~%(c)")))
    (is (string= (format nil ";; (a)~%;;   (b)~%~%;; (c)")
                 (apply-edits text (comment-edits text 0 14))))
    (is (string= text
                 (apply-edits
                  (format nil ";; (a)~%;;   (b)~%~%;; (c)")
                  (comment-edits (format nil ";; (a)~%;;   (b)~%~%;; (c)")
                                 0 20))))))


(test block-comment-wraps-lines-and-takes-them-away
  "The lines are put between #| and |# at the indent of the first, and
the two lines go when asked again, from inside, or from around."
  (let* ((text (format nil "(a)~%  (b)~%(c)"))
         (wrapped (apply-edits text (block-comment-edits text 0 8))))
    (is (string= (format nil "#|~%(a)~%  (b)~%|#~%(c)") wrapped))
    (is (string= text
                 (apply-edits wrapped
                              (block-comment-edits wrapped 0 14))))
    (is (string= text
                 (apply-edits wrapped
                              (block-comment-edits wrapped 3 8)))))
  (let* ((text (format nil "  (a)~%  (b)"))
         (wrapped (apply-edits text (block-comment-edits text 0 11))))
    (is (string= (format nil "  #|~%  (a)~%  (b)~%  |#") wrapped))
    (is (string= text
                 (apply-edits wrapped
                              (block-comment-edits wrapped 0 20))))))

(test block-comment-is-taken-away-from-inside
  "With no region, a line inside a block has the block taken away."
  (let ((text (format nil "#|~%(a)~%(b)~%|#~%(c)")))
    (is (string= (format nil "(a)~%(b)~%(c)")
                 (apply-edits text (block-comment-edits text 5 5))))))

(test bracket-partner-of-parentheses
  "A parenthesis next to the point has the one that goes with it, the one
after the point first."
  (is (equal '(0 6) (bracket-partner "(a (b))" 0)))
  (is (equal '(6 0) (bracket-partner "(a (b))" 7)))
  (is (equal '(3 5) (bracket-partner "(a (b))" 3)))
  (is (equal '(1 0) (bracket-partner "()" 2)))
  (is (null (bracket-partner "(a" 0)))
  (is (null (bracket-partner "(a b)" 2)))
  (is (null (bracket-partner "\"(\" x" 1)))
  (is (null (bracket-partner "" 0))))
