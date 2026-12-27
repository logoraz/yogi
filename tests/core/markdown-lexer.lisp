(defpackage :yogi-tests/core/markdown-lexer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/markdown-lexer
                #:fence-dialect
                #:lex-markdown-line
                #:markdown-initial-state)
  (:documentation "Tests for YOGI/CORE/MARKDOWN-LEXER."))

(in-package :yogi-tests/core/markdown-lexer)

;;; Code:

(in-suite core-suite)

(defun lex-line (line &optional (state (markdown-initial-state)))
  "Return the tokens of LINE as (TEXT KIND), and the state after it."
  (multiple-value-bind (tokens next)
      (lex-markdown-line line 0 (length line) 0 state)
    (values (mapcar (lambda (token)
                      (list (subseq line (first token) (second token))
                            (third token)))
                    tokens)
            next)))

(test blocks-are-told-by-the-start-of-a-line
  "A heading, a rule, a list marker and a quote mark are colored."
  (is (equal '(("# Title" :heading)) (lex-line "# Title")))
  (is (equal '(("###### six" :heading)) (lex-line "###### six")))
  (is (null (lex-line "####### seven")))
  (is (equal '(("---" :markup)) (lex-line "---")))
  (is (equal '(("- " :markup)) (lex-line "- item")))
  (is (equal '(("1. " :markup)) (lex-line "  1. item")))
  (is (equal '(("> " :markup)) (lex-line "> said")))
  (is (equal '(("> > " :markup)) (lex-line "> > said")))
  (is (equal '(("- > " :markup)) (lex-line "- > said")))
  (is (equal '(("2020. " :markup)) (lex-line "2020. a list")))
  (is (null (lex-line "2020.x not a list"))))

(test spans-are-colored-on-their-line
  "Code, strong, emphasis, links and addresses are colored, and a word with
underscores in it is not emphasis."
  (is (equal '(("`code`" :code)) (lex-line "`code`")))
  (is (equal '(("``a ` b``" :code)) (lex-line "``a ` b``")))
  (is (equal '(("**bold**" :strong)) (lex-line "**bold**")))
  (is (equal '(("*it*" :emphasis)) (lex-line "*it*")))
  (is (equal '(("_it_" :emphasis)) (lex-line "_it_")))
  (is (null (lex-line "snake_case_name")))
  (is (null (lex-line "2 * 3 * 4")))
  (is (equal '(("[a link]" :link) ("(http://x.y/z)" :url))
             (lex-line "[a link](http://x.y/z)")))
  (is (equal '(("![alt]" :link) ("(i.png)" :url))
             (lex-line "![alt](i.png)")))
  (is (equal '(("<https://x.y>" :url)) (lex-line "<https://x.y>")))
  (is (equal '(("https://x.y/z" :url)) (lex-line "see https://x.y/z")))
  (is (null (lex-line "\\*not emphasis\\*")))
  (is (null (lex-line "an `unclosed span")))
  (is (equal '(("**b**" :strong) ("`c`" :code))
             (lex-line "x **b** y `c`"))))

(test a-fence-opens-a-block-of-code-over-the-lines
  "The lines between fences are code, and the state says so."
  (multiple-value-bind (tokens state) (lex-line "```c")
    (is (equal '(("```c" :fence)) tokens))
    (multiple-value-bind (tokens state) (lex-line "# not a heading" state)
      (is (equal '(("# not a heading" :code)) tokens))
      (multiple-value-bind (tokens state) (lex-line "~~~" state)
        (is (equal '(("~~~" :code)) tokens))
        (multiple-value-bind (tokens state) (lex-line "```" state)
          (is (equal '(("```" :fence)) tokens))
          (is (eq state (markdown-initial-state)))
          (is (equal '(("# heading" :heading))
                     (lex-line "# heading" state))))))))

(test equal-states-are-the-same-object
  "The state after a line that changes nothing is the one before it."
  (let ((state (markdown-initial-state)))
    (is (eq state (nth-value 1 (lex-line "just words" state))))
    (is (eq (nth-value 1 (lex-line "```" state))
            (nth-value 1 (lex-line "```c" state))))))

(test the-fence-says-which-lisp-the-block-is-of
  "The first word after a fence names the Lisp, in the ways it is written."
  (flet ((dialect (line) (fence-dialect line 0 (length line))))
    (is (eq :cl (dialect "```lisp")))
    (is (eq :cl (dialect "```Common-Lisp title=x")))
    (is (eq :elisp (dialect "~~~emacs-lisp")))
    (is (eq :elisp (dialect "``` {.elisp}")))
    (is (eq :scheme (dialect "```scheme")))
    (is (eq :scheme (dialect "```guile")))
    (is (null (dialect "```c")))
    (is (null (dialect "```")))
    (is (null (dialect "no fence")))))

(test a-block-of-lisp-is-colored-as-lisp
  "The lines of a block of Lisp have the tokens of the Lisp lexer, and the
state goes from line to line, so that a string that is open stays open."
  (multiple-value-bind (tokens state) (lex-line "```elisp")
    (declare (ignore tokens))
    (multiple-value-bind (tokens state)
        (lex-line "(defun locutus (&optional a) \"x" state)
      (is (equal '(("defun" :definer) ("locutus" :defined)
                   ("&optional" :lambda-keyword) ("\"x" :string))
                 tokens))
      (multiple-value-bind (tokens state) (lex-line "y\" ?a)" state)
        (is (equal '(("y\"" :string) ("?a" :character)) tokens))
        (multiple-value-bind (tokens state) (lex-line "```" state)
          (is (equal '(("```" :fence)) tokens))
          (is (eq state (markdown-initial-state))))))))

(test a-block-of-scheme-has-its-own-forms
  "A block of Scheme has the definers and the literals of Scheme."
  (let ((state (nth-value 1 (lex-line "```scheme"))))
    (is (equal '(("define" :definer) ("locutus" :defined) ("#t" :number))
               (lex-line "(define locutus #t)" state)))
    (is (equal '(("#;(a b)" :comment) ("#:key" :keyword))
               (lex-line "#;(a b) #:key" state)))))
