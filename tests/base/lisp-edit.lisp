(defpackage :yogi/tests/base/lisp-edit
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/rectangle
                #:apply-edits)
  (:import-from :yogi/base/lisp-edit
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
  (:documentation "Tests for YOGI/BASE/LISP-EDIT."))

(in-package :yogi/tests/base/lisp-edit)

(in-suite base-suite)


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
