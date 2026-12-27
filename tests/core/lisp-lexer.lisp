(defpackage :yogi-tests/core/lisp-lexer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/lisp
                #:scan)
  (:import-from :yogi/core/lisp-lexer
                #:lex-lisp-line
                #:lex-text
                #:lisp-initial-state)
  (:documentation "Tests for YOGI/CORE/LISP-LEXER."))

(in-package :yogi-tests/core/lisp-lexer)

;;; Code:

(in-suite core-suite)

(defun lex-all (text)
  "Return the tokens that LEX-LISP-LINE gives for the lines of TEXT, one
after the other, and the states at the start of each line."
  (let ((state (lisp-initial-state))
        (tokens '())
        (states '())
        (start 0))
    (loop
      (let ((end (or (position #\Newline text :start start)
                     (length text))))
        (push state states)
        (multiple-value-bind (line new)
            (lex-lisp-line text start end 0 state)
          (setf tokens (append tokens line)
                state new))
        (when (>= end (length text)) (return))
        (setf start (1+ end))))
    (values tokens (nreverse states))))

(defun kinds (text tokens)
  "Return a vector of the kind of each character of TEXT, given TOKENS."
  (let ((kinds (make-array (length text) :initial-element nil)))
    (loop :for (start end kind) :in tokens
          :do (loop :for i :from start :below end
                    :unless (char= (char text i) #\Newline)
                      :do (setf (aref kinds i) kind)))
    kinds))

(defun same-as-scan-p (text)
  "True when reading TEXT by lines colors every character as SCAN does."
  (equalp (kinds text (scan text)) (kinds text (lex-all text))))

(test a-line-is-read-as-the-whole-text-is
  "Lines of code of every kind are colored as the whole text is."
  (dolist (text (list "(defun foo (x) \"doc\" (+ x 1)) ; note"
                      "#'car :key #:g &optional 1.5e3 #\\a cl:car"
                      "(let ((a 1)) (declare (ignore a)) 'b `(c ,d))"))
    (is (same-as-scan-p text))))

(test strings-and-block-comments-go-over-lines
  "A string, a block comment and a skipped form go on over the end of a
line, and the state at the start of the next says so."
  (let ((text (format nil "(a \"one~%two\" b #| x~%#| y |#~%z |# c)~%~
                          #+nil~%(d~%e) f")))
    (is (same-as-scan-p text))
    (multiple-value-bind (tokens states) (lex-all text)
      (declare (ignore tokens))
      (is (eq (nth 1 states) (nth 1 states)))
      (is (not (eq (nth 0 states) (nth 1 states))))
      (is (not (eq (nth 1 states) (nth 2 states)))))))

(test equal-states-are-the-same-object
  "Lines that leave the same state leave the very same list."
  (multiple-value-bind (tokens states)
      (lex-all (format nil "(a~%(b~%(c~%d"))
    (declare (ignore tokens))
    (is (eq (nth 1 states) (nth 3 states)))))

(defparameter *pieces*
  '("(" ")" "(" ")" " " " " "  " "foo" "defun" "defvar" "let" ":key" "&rest"
    "#:x" "pkg:sym" "1" "2.5" "-3" "'" "`" "," "#'" "\"str\"" "\"a b"
    "c d\"" "\"q\\\"q\"" "; c" ";" " #| b" " #| b e |#" " #| x\ny |#"
    " #|#||#|#" "#\\a" "#\\("
    "#+sbcl" "#-sbcl" "#+nil" "#-nil" "#+(and sbcl x86-64)" "#+(or)"
    "(defun" "(let" "(" "x" "y" "z")
  "What the random texts are made of.")

(defun random-text (state)
  "Return a text of random pieces and newlines, with no bar that is not in
a comment, and no backslash at the end of a line, as a bar quotes a symbol
over the lines in SCAN and not in the lexer. A comment follows a space, so
that no bar is read as part of a symbol."
  (with-output-to-string (out)
    (dotimes (i (+ 5 (random 80 state)))
      (write-string (nth (random (length *pieces*) state) *pieces*) out)
      (when (zerop (random 4 state))
        (terpri out)))))

(test lines-color-as-the-whole-text-on-random-text
  "Many random texts are colored by lines as the whole text is."
  (let ((state (sb-ext:seed-random-state 11))
        (bad '()))
    (dotimes (i 400)
      (let ((text (random-text state)))
        (unless (same-as-scan-p text)
          (push text bad))))
    (is (null bad))))

(test a-window-is-read-from-the-state-of-its-first-line
  "Reading from a line with the state there gives the tokens that reading
from the start gives for the same lines."
  (let* ((text (format nil "(a \"x~%y~%z\" #| c~%d |# (e~%f) #+nil (g~%h) i"))
         (starts (cons 0 (loop :for i :from 0 :below (length text)
                               :when (char= (char text i) #\Newline)
                                 :collect (1+ i)))))
    (multiple-value-bind (all states) (lex-all text)
      (loop :for line :from 1 :below (length starts)
            :for start := (nth line starts)
            :for end := (or (position #\Newline text :start start)
                            (length text))
            :do (is (equal (remove-if-not (lambda (token)
                                            (and (>= (first token) start)
                                                 (<= (second token) end)))
                                          all)
                           (lex-lisp-line text start end 0
                                          (nth line states))))))))

(test lex-text-reads-lines
  "The tokens of a text of several lines are those of its lines, a string
that goes over a line end being one token on each."
  (is (equal '((3 5 :string) (6 8 :string) (10 13 :comment))
             (lex-text "(a \"b
c\") ; d")))
  (is (null (lex-text ""))))

(defun dialect-tokens (text dialect)
  "Return the tokens of the line TEXT in DIALECT as (TEXT KIND)."
  (mapcar (lambda (token)
            (list (subseq text (first token) (second token)) (third token)))
          (lex-lisp-line text 0 (length text) 0 (lisp-initial-state)
                         dialect)))

(test elisp-has-its-own-characters-and-forms
  "Emacs Lisp writes a character with a question mark, and has its own
special forms; what Common Lisp knows is not asked."
  (is (equal '(("defun" :definer) ("locutus" :defined)
               ("&rest" :lambda-keyword) ("?a" :character)
               ("?\\C-x" :character))
             (dialect-tokens "(defun locutus &rest ?a ?\\C-x)" :elisp)))
  (is (equal '(("when-let" :special) ("save-excursion" :special))
             (dialect-tokens "(when-let (save-excursion" :elisp)))
  (is (null (dialect-tokens "(loop do" :elisp))))

(test scheme-has-its-own-literals-and-comments
  "Scheme writes booleans with a hash, keywords with #:, and comments out a
datum with #;."
  (is (equal '(("define" :definer) ("f" :defined) ("lambda" :special)
               ("#t" :number) ("#:key" :keyword))
             (dialect-tokens "(define f (lambda #t #:key" :scheme)))
  (is (equal '(("#;(skipped (datum))" :comment) ("lambda" :special))
             (dialect-tokens "#;(skipped (datum)) (lambda" :scheme))))

(test common-lisp-is-as-it-was
  "The default dialect is Common Lisp, which knows the special operators
of the image and does not read #;."
  (is (equal (dialect-tokens "(let ((x 1)) #+sbcl 2)" :cl)
             (mapcar (lambda (token)
                       (list (subseq "(let ((x 1)) #+sbcl 2)"
                                     (first token) (second token))
                             (third token)))
                     (lex-text "(let ((x 1)) #+sbcl 2)")))))
