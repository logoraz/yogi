(defpackage :yogi/core/lisp
  (:use :cl)
  (:export #:scan
           #:whitespace-p
           #:terminating-p
           #:line-end
           #:atom-end
           #:number-token-p
           #:symbol-kind
           #:dialect-kind
           #:form-end
           #:skipped-form-end
           #:last-sexp
           #:toplevel-form
           #:eval-text
           #:complete-symbol
           #:input-complete-p
           #:bracket-partner
           #:common-prefix
           #:indentation
           #:line-indents
           #:*eval-package*
           #:open-paren
           #:close-paren
           #:double-quote
           #:backspace
           #:delete-forward
           #:kill-line-region
           #:kill-sexp-region
           #:slurp-forward
           #:slurp-backward
           #:barf-forward
           #:barf-backward
           #:wrap-round
           #:splice
           #:raise
           #:split
           #:join
           #:forward-sexp
           #:backward-sexp
           #:backward-up-list
           #:forward-up-list
           #:down-list
           #:backward-down-list
           #:comment-edits
           #:block-comment-edits)
  (:documentation "Lisp in the image: scanning, evaluating and completing, and
editing Lisp by its structure.

Reading, evaluating and completing Lisp in the running
image, as Emacs does for the scratch buffer. SCAN reads a text into
tokens, which colors them; LAST-SEXP and TOPLEVEL-FORM find the forms
that the eval commands act on; EVAL-TEXT evaluates a text here and says
what came of it; COMPLETE-SYMBOL finds the symbols a prefix may stand
for. INDENTATION finds the column a line of Lisp is indented to, by the
rules of Emacs. Nothing here needs a window.

Editing Lisp by its structure, as paredit does, and
commenting lines, for a text and the offset of the cursor in it. Each
operation gives NIL when it has nothing to do, and the key is then left
to be what it is, or a list of EDITS and the CURSOR the cursor is at once
they are done. The edits are (OFFSET DELETE INSERT), as in
YOGI/CORE/RECT, which has APPLY-EDITS, and the cursor is an offset in
the text as it is after them. The kill operations give the START and the
END of what is to be killed instead. Nothing here needs a window."))

(in-package :yogi/core/lisp)

;;; Lisp

(defvar *eval-package* (find-package :cl-user)
  "The package a text is read and evaluated in, which an IN-PACKAGE form
in an evaluated text changes.")

(defun whitespace-p (char)
  "True when CHAR separates the tokens of a text."
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun terminating-p (char)
  "True when CHAR ends a symbol or a number."
  (or (whitespace-p char)
      (member char '(#\( #\) #\" #\; #\' #\` #\,))))

(defun atom-end (text start)
  "Return the end of the symbol or number in TEXT that starts at START,
where a bar or a backslash quotes what follows."
  (let ((i start) (n (length text)) (barred nil))
    (loop :while (< i n)
          :do (let ((c (char text i)))
                (cond ((char= c #\\) (incf i))
                      ((char= c #\|) (setf barred (not barred)))
                      ((and (not barred) (terminating-p c))
                       (return))))
              (incf i))
    (min i n)))

(defun string-end (text start)
  "Return the end of the string in TEXT whose opening quote is at START,
or the end of TEXT when it is not closed."
  (let ((i (1+ start)) (n (length text)))
    (loop :while (< i n)
          :do (let ((c (char text i)))
                (cond ((char= c #\\) (incf i))
                      ((char= c #\") (return-from string-end (1+ i)))))
              (incf i))
    n))

(defun line-end (text start)
  "Return the end of the line of TEXT that START is in."
  (or (position #\Newline text :start start) (length text)))

(defun block-comment-end (text start)
  "Return the end of the #| comment in TEXT that starts at START,
allowing for comments in it, or the end of TEXT when it is not closed."
  (let ((i (+ start 2)) (n (length text)) (depth 1))
    (loop :while (< i n)
          :do (cond ((and (< (1+ i) n) (char= (char text i) #\|)
                          (char= (char text (1+ i)) #\#))
                     (incf i 2)
                     (when (zerop (decf depth))
                       (return-from block-comment-end i)))
                    ((and (< (1+ i) n) (char= (char text i) #\#)
                          (char= (char text (1+ i)) #\|))
                     (incf i 2)
                     (incf depth))
                    (t (incf i))))
    n))

(defun number-token-p (name)
  "True when the token NAME is written as a number: an integer, a ratio
or a float, with a sign if it likes. It is not read, so that it makes no
symbol."
  (let* ((i (if (find (char name 0) "+-") 1 0))
         (n (length name)))
    (flet ((digits ()
             (let ((start i))
               (loop :while (and (< i n) (digit-char-p (char name i)))
                     :do (incf i))
               (> i start))))
      (let ((whole (digits)))
        (cond
          ((and whole (< i n) (char= (char name i) #\/))
           (incf i)
           (and (digits) (= i n)))
          (t
           (let ((fraction nil))
             (when (and (< i n) (char= (char name i) #\.))
               (incf i)
               (setf fraction (digits)))
             (when (and (< i n) (find (char name i) "eEdDfFsSlL")
                        (or whole fraction))
               (incf i)
               (when (and (< i n) (find (char name i) "+-")) (incf i))
               (unless (digits)
                 (return-from number-token-p nil)))
             (and (or whole fraction) (= i n)))))))))

(defun symbol-kind (name head-p after-definer)
  "Return the kind of the symbol written NAME, for a color: a keyword,
an uninterned symbol, a lambda list keyword, a definer, a special
operator or macro at the head of a form, the name a definer defines, or
a plain symbol, which is NIL. HEAD-P is true at the head of a form, and
AFTER-DEFINER is true for what the definer names."
  (let ((symbol (and (plusp (length name))
                     (find-symbol (string-upcase name) :cl))))
    (cond ((zerop (length name)) nil)
          ((and after-definer (char= (char name 0) #\:))
           :package-keyword)
          ((char= (char name 0) #\:) :keyword)
          ((and (> (length name) 1) (char= (char name 0) #\#)
                (char= (char name 1) #\:))
           (if after-definer :defined :uninterned))
          ((char= (char name 0) #\&) :lambda-keyword)
          (after-definer :defined)
          ((and head-p (> (length name) 3)
                (string-equal "def" name :end2 3))
           :definer)
          ((and head-p symbol (special-operator-p symbol)) :special)
          ((and head-p symbol (macro-function symbol)) :special)
          (t nil))))

(defparameter *elisp-forms*
  '("if" "when" "unless" "cond" "and" "or" "not" "let" "let*" "letrec"
    "progn" "prog1" "prog2" "setq" "setq-local" "setq-default" "lambda"
    "function" "quote" "while" "dolist" "dotimes" "catch" "throw"
    "condition-case" "unwind-protect" "save-excursion" "save-restriction"
    "save-match-data" "with-current-buffer" "with-temp-buffer"
    "with-eval-after-load" "use-package" "require" "provide"
    "declare-function" "eval-when-compile" "eval-and-compile" "pcase"
    "pcase-let" "pcase-let*" "cl-loop" "cl-flet" "cl-labels" "cl-case"
    "cl-letf" "interactive" "add-hook" "remove-hook" "define-key"
    "global-set-key" "ignore-errors" "if-let" "when-let" "and-let*")
  "The names that are colored as special at the head of a form of Emacs
Lisp, besides the definers.")

(defparameter *scheme-forms*
  '("lambda" "let" "let*" "letrec" "letrec*" "let-values" "let*-values"
    "begin" "if" "cond" "case" "when" "unless" "do" "and" "or" "set!"
    "quote" "quasiquote" "unquote" "unquote-splicing" "syntax-rules"
    "syntax-case" "let-syntax" "letrec-syntax" "case-lambda" "delay"
    "force" "guard" "parameterize" "match" "match-lambda" "use-modules"
    "import" "export" "library" "else" "=>" "with-syntax" "receive"
    "lambda*" "begin0" "when-let" "assert")
  "The names that are colored as special at the head of a form of Scheme,
besides the definers.")

(defun dialect-definer-p (dialect name)
  "True when NAME, in lower case, defines something in DIALECT: :ELISP or
:SCHEME."
  (flet ((starts (prefix)
           (and (> (length name) (length prefix))
                (string= prefix name :end2 (length prefix)))))
    (ecase dialect
      (:elisp (or (starts "def") (starts "cl-def")
                  (member name '("define-minor-mode" "define-derived-mode"
                                 "define-globalized-minor-mode"
                                 "define-error")
                          :test #'string=)))
      (:scheme (or (starts "define") (string= name "define"))))))

(defun dialect-kind (dialect name head-p after-definer)
  "Return the kind of the symbol written NAME as SYMBOL-KIND does, when
the Lisp is of DIALECT: :CL, :ELISP or :SCHEME. For the others it is what
the names of that Lisp say, not what this image knows."
  (if (eq dialect :cl)
      (symbol-kind name head-p after-definer)
      (let ((lower (string-downcase name)))
        (cond ((zerop (length name)) nil)
              ((char= (char name 0) #\:) :keyword)
              ((and (eq dialect :scheme) (> (length name) 2)
                    (string= "#:" name :end2 2))
               :keyword)
              ((and (eq dialect :elisp) (char= (char name 0) #\&))
               :lambda-keyword)
              (after-definer :defined)
              ((and head-p (dialect-definer-p dialect lower)) :definer)
              ((and head-p (member lower (if (eq dialect :elisp)
                                             *elisp-forms*
                                             *scheme-forms*)
                                   :test #'string=))
               :special)
              (t nil)))))

(defun form-end (text start)
  "Return the end of the form of TEXT that starts at or after START,
passing whitespace and comments, or the end of TEXT when there is none.
A reader prefix, as a quote or #+ with its test, belongs to the form."
  (let ((i start) (n (length text)))
    (loop
      (loop :while (and (< i n) (whitespace-p (char text i))) :do (incf i))
      (cond
        ((>= i n) (return n))
        ((char= (char text i) #\;) (setf i (line-end text i)))
        ((and (char= (char text i) #\#) (< (1+ i) n)
              (char= (char text (1+ i)) #\|))
         (setf i (block-comment-end text i)))
        (t (return))))
    (if (>= i n)
        n
        (let ((c (char text i)))
          (cond
            ((member c '(#\' #\` #\, #\@)) (form-end text (1+ i)))
            ((char= c #\") (string-end text i))
            ((char= c #\()
             (let ((depth 0))
               (loop :while (< i n)
                     :do (let ((d (char text i)))
                           (cond
                             ((char= d #\() (incf depth) (incf i))
                             ((char= d #\))
                              (incf i)
                              (when (zerop (decf depth)) (return)))
                             ((char= d #\") (setf i (string-end text i)))
                             ((char= d #\;) (setf i (line-end text i)))
                             ((and (char= d #\#) (< (1+ i) n)
                                   (char= (char text (1+ i)) #\|))
                              (setf i (block-comment-end text i)))
                             ((and (char= d #\#) (< (1+ i) n)
                                   (char= (char text (1+ i)) #\\))
                              (setf i (min n (max (+ i 3)
                                                  (atom-end
                                                   text
                                                   (min n (+ i 3)))))))
                             (t (incf i)))))
               (min i n)))
            ((and (char= c #\#) (< (1+ i) n)
                  (member (char text (1+ i)) '(#\+ #\-)))
             (form-end text (form-end text (+ i 2))))
            ((and (char= c #\#) (< (1+ i) n)
                  (member (char text (1+ i)) '(#\' #\( #\.)))
             (form-end text (1+ i)))
            ((and (char= c #\#) (< (1+ i) n)
                  (char= (char text (1+ i)) #\\))
             (min n (max (+ i 3) (atom-end text (min n (+ i 3))))))
            (t (max (1+ i) (atom-end text i))))))))

(defun feature-holds-p (expression)
  "True when the feature EXPRESSION, as read in the keyword package,
holds in this image: a keyword that is in *FEATURES*, or AND, OR and NOT
of such. Return :UNKNOWN for what is not one of these."
  (cond
    ((keywordp expression) (and (member expression *features*) t))
    ((and (consp expression) (keywordp (car expression))
          (member (car expression) '(:and :or :not)))
     (let ((args (mapcar #'feature-holds-p (cdr expression))))
       (if (member :unknown args)
           :unknown
           (ecase (car expression)
             (:and (every #'identity args))
             (:or (and (some #'identity args) t))
             (:not (if (= (length args) 1) (not (first args)) :unknown))))))
    (t :unknown)))

(defun skipped-form-end (text start)
  "TEXT has #+ or #- at START. Return the end of the form that the reader
skips because of the test, or NIL when it reads the form, or when what the
test says cannot be told."
  (let* ((test-start (+ start 2))
         (test-end (form-end text test-start))
         (expression
           (handler-case
               (let ((*package* (find-package :keyword))
                     (*read-eval* nil))
                 (read-from-string text t nil :start test-start
                                              :end test-end))
             (error () :unknown)))
         (holds (feature-holds-p expression)))
    (unless (eq holds :unknown)
      (when (if (char= (char text (1+ start)) #\+) (not holds) holds)
        (form-end text test-end)))))

(defun scan (text)
  "Read TEXT into tokens, a list of (START END KIND) in order, where KIND
is :COMMENT, :STRING, :CHARACTER, :NUMBER, :QUOTE, :READER, :KEYWORD,
:UNINTERNED, :LAMBDA-KEYWORD, :SPECIAL, :DEFINER, :DEFINED,
:PACKAGE-KEYWORD, :FEATURE-TEST or :NAMESPACE. Plain symbols and
parentheses have none. A string or a comment that is not closed runs to
the end of TEXT. The form that #+ or #- makes the reader skip is a
comment, as the reader sees it in this image."
  (let ((i 0) (n (length text)) (tokens '())
        (head-p nil) (after-definer nil))
    (flet ((emit (start end kind) (push (list start end kind) tokens)))
      (loop :while (< i n)
            :do (let ((c (char text i)))
                  (cond
                    ((whitespace-p c) (incf i))
                    ((char= c #\() (setf head-p t) (incf i))
                    ((char= c #\))
                     (setf head-p nil after-definer nil)
                     (incf i))
                    ((char= c #\;)
                     (let ((end (line-end text i)))
                       (emit i end :comment) (setf i end)))
                    ((char= c #\")
                     (let ((end (string-end text i)))
                       (emit i end :string) (setf i end head-p nil)))
                    ((member c '(#\' #\` #\,))
                     (emit i (1+ i) :quote) (incf i))
                    ((and (char= c #\#) (< (1+ i) n)
                          (char= (char text (1+ i)) #\|))
                     (let ((end (block-comment-end text i)))
                       (emit i end :comment) (setf i end)))
                    ((and (char= c #\#) (< (1+ i) n)
                          (char= (char text (1+ i)) #\\))
                     (let ((end (atom-end text (min n (+ i 3)))))
                       (emit i (max end (min n (+ i 3))) :character)
                       (setf i (max end (min n (+ i 3))) head-p nil)))
                    ((and (char= c #\#) (< (1+ i) n)
                          (member (char text (1+ i)) '(#\+ #\-))
                          (let ((end (skipped-form-end text i)))
                            (when end
                              (emit i end :comment)
                              (setf i end head-p nil)
                              t))))
                    ((and (char= c #\#) (< (1+ i) n)
                          (member (char text (1+ i)) '(#\' #\+ #\-)))
                     (emit i (+ i 2)
                           (if (char= (char text (1+ i)) #\')
                               :reader
                               :feature-test))
                     (incf i 2))
                    (t
                     (let* ((end (atom-end text i))
                            (end (if (= end i) (1+ i) end))
                            (name (subseq text i end))
                            (colon (position #\: name :start 1)))
                       (cond
                         ((and colon (char/= (char name 0) #\:)
                               (char/= (char name 0) #\#))
                          (emit i (+ i colon 1) :namespace))
                         ((number-token-p name) (emit i end :number))
                         (t
                          (let ((kind (symbol-kind name head-p
                                                   after-definer)))
                            (when kind (emit i end kind))
                            (setf after-definer (eq kind :definer)))))
                       (setf head-p nil
                             i end))))))
      (nreverse tokens))))

(defun scan-forms (text end)
  "Scan the forms of TEXT up to END. Return the start of the last form
that is complete before END at any depth, and a list of (START . END) of
the forms at the top level, which is the second value, the last of those
open at END showing END as its end."
  (let ((i 0) (stack '()) (last nil) (tops '()))
    (labels ((done (start stop)
               (setf last (cons start stop))
               (unless stack (push (cons start stop) tops)))
             (prefix-start (start)
               (loop :while (and (> start 0)
                                 (member (char text (1- start))
                                         '(#\' #\` #\, #\@)))
                     :do (decf start))
               start))
      (loop :while (< i end)
            :do (let ((c (char text i)))
                  (cond
                    ((whitespace-p c) (incf i))
                    ((char= c #\;) (setf i (line-end text i)))
                    ((and (char= c #\#) (< (1+ i) end)
                          (char= (char text (1+ i)) #\|))
                     (setf i (block-comment-end text i)))
                    ((char= c #\() (push i stack) (incf i))
                    ((char= c #\))
                     (when stack
                       (done (prefix-start (pop stack)) (1+ i)))
                     (incf i))
                    ((char= c #\")
                     (let ((stop (min end (string-end text i))))
                       (done (prefix-start i) stop) (setf i stop)))
                    ((member c '(#\' #\` #\,)) (incf i))
                    ((and (char= c #\#) (< (1+ i) end)
                          (member (char text (1+ i)) '(#\' #\+ #\-)))
                     (incf i 2))
                    (t
                     (let* ((start i)
                            (from (if (and (char= c #\#)
                                           (< (1+ i) end)
                                           (char= (char text (1+ i))
                                                  #\\))
                                      (+ i 3)
                                      i))
                            (stop (min end (max (1+ i)
                                                (atom-end text
                                                          (min from
                                                               end))))))
                       (done (prefix-start start) stop)
                       (setf i stop)))))))
    (values last (nreverse tops) stack)))

(defun last-sexp (text end)
  "Return the start and the end of the form in TEXT that ends last
before END, as Emacs finds it for C-x C-e, or NIL when there is none."
  (let ((last (scan-forms text end)))
    (when last (values (car last) (cdr last)))))

(defun toplevel-form (text position)
  "Return the start and the end of the top level form of TEXT that has
POSITION in it, or ends before it, which is what C-M-x evaluates, or NIL
when there is none."
  (multiple-value-bind (last tops open) (scan-forms text (length text))
    (declare (ignore last))
    (let ((form (or (find-if (lambda (top)
                               (and (<= (car top) position)
                                    (<= position (cdr top))))
                             tops)
                    (and open (<= (car (last open)) position)
                         (cons (car (last open)) (length text)))
                    (find-if (lambda (top) (<= (cdr top) position))
                             tops :from-end t))))
      (when form (values (car form) (cdr form))))))

;;; Indenting

(defparameter *indent-table*
  '(("if" 4 4 2) ("loop" . :loop) ("progn" . 0) ("locally" . 0)
    ("ignore-errors" . 0) ("in-package" . 0) ("prog2" . 2)
    ("multiple-value-bind" . 2) ("destructuring-bind" . 2)
    ("do" . 2) ("do*" . 2) ("check-type" . 2) ("defclass" . 2)
    ("defmethod" . 2) ("defgeneric" . 2) ("defun" . 2) ("defmacro" . 2)
    ("let" . 1) ("let*" . 1) ("flet" . 1) ("labels" . 1)
    ("macrolet" . 1) ("symbol-macrolet" . 1) ("lambda" . 1)
    ("when" . 1) ("unless" . 1) ("dolist" . 1) ("dotimes" . 1)
    ("block" . 1) ("case" . 1) ("ecase" . 1) ("ccase" . 1)
    ("typecase" . 1) ("etypecase" . 1) ("ctypecase" . 1)
    ("handler-case" . 1) ("handler-bind" . 1) ("restart-case" . 1)
    ("unwind-protect" . 1) ("prog1" . 1) ("catch" . 1)
    ("eval-when" . 1) ("the" . 1) ("assert" . 1) ("defvar" . 1)
    ("defparameter" . 1) ("defconstant" . 1) ("defstruct" . 1)
    ("defpackage" . 1))
  "How the forms that have a body are indented, by the name of the
operator, in lower case. A number is how many arguments come before the
body: they are indented 4 when they start a line, and the body 2. A list
is the indents of the arguments one by one, the last for the rest, as for
if, whose then form has 4 and else has 2. :LOOP is for loop.")

(defun body-count (name)
  "Return how many arguments the macro NAME, a string, has before its
&body, in the running image, or NIL when it is no macro or has none."
  (let* ((symbol (find-symbol (string-upcase name) *eval-package*))
         (function (and symbol (macro-function symbol)))
         (list (and function
                    (ignore-errors (sb-kernel:%fun-lambda-list function))))
         (place (position '&body list)))
    (and place
         (count-if-not (lambda (item)
                         (member item '(&whole &environment)))
                       (subseq list 0 place)))))

(defun operator-indent (name)
  "Return how the operator NAME, a string, indents its arguments: a
number of arguments before the body, a list of indents, :LOOP, or NIL
for a call whose arguments line up. The table comes first, then a name
that begins with def, with- or do-, then a macro of the running image
that has an &body."
  (let* ((down (string-downcase name))
         (entry (assoc down *indent-table* :test #'string=)))
    (cond (entry (cdr entry))
          ((and (> (length down) 3) (string= "def" down :end2 3)) 2)
          ((or (eql 0 (search "with-" down)) (eql 0 (search "do-" down)))
           1)
          (t (body-count name)))))

(defun open-forms (text end)
  "Read TEXT up to END, the start of a line, and return the forms that
are open there, the innermost first, each a list of the offset of its
parenthesis, a true value when it is data, quoted, the offsets of the
elements read in it so far, last first, and the offset where the form
itself starts, with its quote. Return :STRING or :COMMENT when END is in
a string or a block comment."
  (let ((i 0) (stack '()) (prefix nil) (kind nil))
    (labels ((data-p ()
               (case kind
                 (:quote t)
                 (:comma nil)
                 (t (and stack (second (first stack))))))
             (element (start)
               (when stack (push start (third (first stack))))
               (setf prefix nil kind nil)))
      (loop :while (< i end)
            :do (let ((c (char text i)) (next (and (< (1+ i) end)
                                                  (char text (1+ i)))))
                  (cond
                    ((whitespace-p c) (incf i))
                    ((char= c #\;) (setf i (line-end text i)))
                    ((and (char= c #\#) (eql next #\|))
                     (let ((stop (block-comment-end text i)))
                       (when (>= stop end)
                         (return-from open-forms :comment))
                       (setf i stop)))
                    ((or (char= c #\() (and (char= c #\#) (eql next #\()))
                     (let ((open (if (char= c #\() i (1+ i))))
                       (push (list open
                                   (or (char= c #\#) (data-p))
                                   '() (or prefix i))
                             stack)
                       (setf prefix nil kind nil i (1+ open))))
                    ((char= c #\))
                     (when stack
                       (let ((form (pop stack)))
                         (element (fourth form))))
                     (incf i))
                    ((char= c #\")
                     (let ((stop (string-end text i)))
                       (when (>= stop end)
                         (return-from open-forms :string))
                       (element (or prefix i))
                       (setf i stop)))
                    ((member c '(#\' #\` #\,))
                     (unless prefix (setf prefix i))
                     (setf kind (if (char= c #\,) :comma :quote))
                     (incf i)
                     (when (eql next #\@) (incf i)))
                    ((and (char= c #\#) (member next '(#\' #\+ #\-)))
                     (unless prefix (setf prefix i))
                     (incf i 2))
                    (t
                     (let ((stop (atom-end
                                  text (if (and (char= c #\#)
                                                (eql next #\\))
                                           (min end (+ i 3))
                                           i))))
                       (element (or prefix i))
                       (setf i (max stop (1+ i))))))))
      (if (> i end) :string stack))))

(defun column-of (text position)
  "Return the column POSITION in TEXT is at."
  (let ((newline (position #\Newline text :end position :from-end t)))
    (- position (if newline (1+ newline) 0))))

(defun plain-symbol-p (text start)
  "True when the element of TEXT at START is a symbol that may name an
operator, not a list, a string, a number or a keyword."
  (let ((c (char text start)))
    (not (or (member c '(#\( #\" #\# #\' #\` #\, #\:))
             (number-token-p (subseq text start
                                     (atom-end text start)))))))

(defun form-operator (text form)
  "Return the name, in lower case, of the operator of FORM, one of the
open forms that OPEN-FORMS gives, or NIL when it is data, has none yet or
starts with something that is no symbol."
  (let ((elements (third form)))
    (when (and elements (not (second form)))
      (let ((start (car (last elements))))
        (when (plain-symbol-p text start)
          (string-downcase (subseq text start
                                   (atom-end text start))))))))

(defun clause-indent (text forms)
  "Return how the first of FORMS, the open forms at a line, is indented
when it is not a call but a clause its parent holds, or NIL. The
functions that flet, labels and macrolet define, and the clauses of
handler-case and restart-case, have a lambda list and then a body, which
is in 2 from the parenthesis, as for a defun with one argument before
the body."
  (let ((parent (second forms))
        (grand (third forms)))
    (cond ((and grand
                (member (form-operator text grand)
                        '("flet" "labels" "macrolet") :test #'equal)
                (= 1 (length (third grand))))
           1)
          ((and parent
                (member (form-operator text parent)
                        '("handler-case" "restart-case") :test #'equal)
                (>= (length (third parent)) 2))
           1))))

(defun indentation (text line-start)
  "Return the column to indent the line of TEXT that starts at
LINE-START to, as Emacs does Lisp, or NIL when the line is in a string
or a block comment and is left as it is. Data, and a call with a form for
its head, line up with the first element; a call lines up with its first
argument; a form with a body has the body 2 in from the parenthesis and
the arguments before it 4; the clauses of a loop line up."
  (let ((forms (open-forms text line-start)))
    (if (member forms '(:string :comment))
        nil
        (if (null forms)
            0
            (destructuring-bind (open data elements &rest more)
                (first forms)
              (declare (ignore more))
              (let* ((paren (column-of text open))
                     (elements (reverse elements))
                     (given (max 0 (1- (length elements)))))
                (cond
                  ((null elements) (1+ paren))
                  ((or data (not (plain-symbol-p text (first elements))))
                   (column-of text (first elements)))
                  (t
                   (let ((how (or (clause-indent text forms)
                                  (operator-indent
                                   (subseq text (first elements)
                                           (atom-end
                                            text (first elements)))))))
                     (cond
                       ((eq how :loop)
                        (cond ((zerop given) (+ paren 2))
                              ((char= #\( (char text (second elements)))
                               (+ paren 2))
                              (t (column-of text (second elements)))))
                       ((consp how)
                        (+ paren (nth (min given (1- (length how)))
                                      how)))
                       ((integerp how)
                        (+ paren (if (< given how) 4 2)))
                       ((zerop given) (1+ paren))
                       (t (column-of text (second elements)))))))))))))

(defun line-indents (text start end)
  "Return what indenting the lines of TEXT from the one START is in to
the one END is in does, as a list of (LINE-START OLD NEW) for each line
that changes, where OLD is the length of its leading blanks and NEW the
column it is to have, and LINE-START is where the line starts in TEXT as
it is. Lines that are blank, or inside a string or a comment, are left.
The lines are indented one after the other, as Emacs does, so that each
is lined up with the lines before it as they are by then."
  (let* ((first (let ((p (position #\Newline text :end start
                                                  :from-end t)))
                  (if p (1+ p) 0)))
         (limit end)
         (work text)
         (shift 0)
         (result '()))
    (loop :with at := first
          :while (and (<= at limit) (<= at (length work)))
          :do (let* ((stop (line-end work at))
                     (blanks (or (position-if-not
                                  (lambda (c) (member c '(#\Space #\Tab)))
                                  work :start at :end stop)
                                 stop))
                     (old (- blanks at))
                     (new (and (< blanks stop) (indentation work at))))
                (when (and new (/= new old))
                  (push (list (- at shift) old new) result)
                  (setf work (concatenate 'string
                                          (subseq work 0 at)
                                          (make-string
                                           new :initial-element #\Space)
                                          (subseq work blanks))
                        stop (+ stop (- new old))
                        limit (+ limit (- new old))
                        shift (+ shift (- new old))))
                (when (>= stop (length work)) (return))
                (setf at (1+ stop))))
    (nreverse result)))


(defun printed (values)
  "Return VALUES, a list, as the text of the REPL shows them, apart by a
comma, or nothing when there are none."
  (format nil "~{~S~^, ~}" values))

(defun eval-text (string)
  "Evaluate the forms in STRING in *EVAL-PACKAGE*, in order, and return
the text that the last gives, with what they printed before it, as the
first value, and true as the second when an error stopped it, the first
then saying what it was."
  (let ((*package* *eval-package*)
        (output (make-string-output-stream))
        (result '()))
    (handler-case
        (let ((*standard-output* output)
              (*error-output* output)
              (*read-eval* t))
          (with-input-from-string (in string)
            (loop :for form := (read in nil in)
                  :until (eq form in)
                  :do (setf result
                            (multiple-value-list
                             (handler-bind
                                 ((warning #'muffle-warning))
                               (eval form))))))
          (setf *eval-package* *package*)
          (values (format nil "~A~A" (get-output-stream-string output)
                          (printed result))
                  nil))
      (error (condition)
        (values (format nil "~A~A" (get-output-stream-string output)
                        (remove #\Newline
                                (princ-to-string condition)))
                t)))))

(defun package-named (name)
  "Return the package that NAME, as written before a colon, names, or
NIL when there is none."
  (find-package (string-upcase name)))

(defun accessible (package)
  "Return the names, as strings, of the symbols of PACKAGE that can be
written without a package prefix."
  (let ((names '()))
    (do-symbols (symbol package)
      (push (symbol-name symbol) names))
    names))

(defun complete-symbol (prefix)
  "Return the names that PREFIX, text a symbol begins with, may be made
into, sorted and in lower case: those of *EVAL-PACKAGE*, those of a
package after a colon, the keywords after one alone, and the packages
themselves."
  (let* ((colon (position #\: prefix))
         (down (string-downcase prefix)))
    (remove-duplicates
     (sort
      (cond
        ((null colon)
         (append
          (loop :for name :in (accessible *eval-package*)
                :for low := (string-downcase name)
                :when (eql 0 (search down low))
                  :collect low)
          (loop :for package :in (list-all-packages)
                :for low := (string-downcase (package-name package))
                :when (eql 0 (search down low))
                  :collect (concatenate 'string low ":"))))
        ((zerop colon)
         (loop :for name :in (accessible :keyword)
               :for low := (concatenate 'string ":"
                                        (string-downcase name))
               :when (eql 0 (search down low))
                 :collect low))
        (t
         (let ((package (package-named (subseq prefix 0 colon)))
               (head (subseq down 0 (1+ colon)))
               (rest (subseq down (1+ colon))))
           (when package
             (let ((names '()))
               (do-external-symbols (symbol package)
                 (let ((low (string-downcase (symbol-name symbol))))
                   (when (eql 0 (search rest low))
                     (push (concatenate 'string head low) names))))
               names)))))
      #'string<)
     :test #'string=)))

(defun common-prefix (names)
  "Return the longest text that every one of NAMES, a list of strings,
begins with."
  (if (null names)
      ""
      (reduce (lambda (a b)
                (subseq a 0 (or (mismatch a b) (length a))))
              names)))

;;; Lisp-edit

;;; Kinds of characters: 0 is code, 1 is in a string, 2 in a comment, 3 is
;;; one that a backslash quotes, 5 and 6 the quotes that open and close a
;;; string.

(defun classify (text)
  "Return a vector with the kind of each character of TEXT: 0 code, 1 in
a string, 2 in a comment, 3 quoted by a backslash, 5 the quote that opens
a string and 6 the one that closes it."
  (let* ((n (length text))
         (kinds (make-array n :initial-element 0))
         (i 0))
    (loop :while (< i n)
          :do (let ((c (char text i)))
                (cond
                  ((char= c #\;)
                   (let ((stop (or (position #\Newline text :start i) n)))
                     (fill kinds 2 :start i :end stop)
                     (setf i stop)))
                  ((and (char= c #\#) (< (1+ i) n)
                        (char= (char text (1+ i)) #\|))
                   (let ((stop (block-comment-end text i)))
                     (fill kinds 2 :start i :end stop)
                     (setf i stop)))
                  ((and (char= c #\#) (< (1+ i) n)
                        (char= (char text (1+ i)) #\\))
                   (let ((stop (min n (+ i 3))))
                     (fill kinds 3 :start i :end stop)
                     (setf i stop)))
                  ((char= c #\\)
                   (setf (aref kinds i) 3)
                   (when (< (1+ i) n) (setf (aref kinds (1+ i)) 3))
                   (incf i 2))
                  ((char= c #\")
                   (setf (aref kinds i) 5)
                   (incf i)
                   (loop :while (< i n)
                         :do (let ((d (char text i)))
                               (cond ((char= d #\\)
                                      (setf (aref kinds i) 1)
                                      (when (< (1+ i) n)
                                        (setf (aref kinds (1+ i)) 1))
                                      (incf i 2))
                                     ((char= d #\")
                                      (setf (aref kinds i) 6)
                                      (incf i)
                                      (return))
                                     (t (setf (aref kinds i) 1)
                                        (incf i))))))
                  (t (incf i)))))
    kinds))

(defun kind-at (kinds i)
  "Return the kind at I in KINDS, or -1 when there is none."
  (if (< -1 i (length kinds)) (aref kinds i) -1))

(defun code-is (text kinds i char)
  "True when the character at I of TEXT is the code CHAR."
  (and (< -1 i (length text))
       (zerop (aref kinds i))
       (char= (char text i) char)))

(defun in-string-p (kinds point)
  "True when POINT is inside a string, between its quotes."
  (and (member (kind-at kinds (1- point)) '(1 5))
       (or (>= point (length kinds))
           (member (kind-at kinds point) '(1 6)))))

(defun input-complete-p (text)
  "True when TEXT has no list and no string left open, so that it can be
read as whole forms."
  (and (null (nth-value 2 (scan-forms text (length text))))
       (not (in-string-p (classify text) (length text)))))

(defun in-comment-p (text kinds point)
  "True when POINT is in a comment."
  (and (= 2 (kind-at kinds (1- point)))
       (or (>= point (length kinds))
           (= 2 (kind-at kinds point))
           (char= #\Newline (char text point)))))

(defun quoted-p (kinds point)
  "True when the character before POINT is one a backslash quotes."
  (= 3 (kind-at kinds (1- point))))

(defun matching-close (text kinds open)
  "Return the offset of the parenthesis that closes the one at OPEN, or
NIL when it is not closed."
  (let ((depth 1))
    (loop :for i :from (1+ open) :below (length text)
          :do (cond ((code-is text kinds i #\() (incf depth))
                    ((code-is text kinds i #\))
                     (when (zerop (decf depth))
                       (return i)))))))

(defun matching-open (text kinds close)
  "Return the offset of the parenthesis that opens the one at CLOSE, or
NIL."
  (let ((depth 1))
    (loop :for i :from (1- close) :downto 0
          :do (cond ((code-is text kinds i #\)) (incf depth))
                    ((code-is text kinds i #\()
                     (when (zerop (decf depth))
                       (return i)))))))

(defun enclosing (text kinds point)
  "Return the offsets of the parentheses of the list that POINT is in,
the one that opens it and the one that closes it, which is NIL when it is
not closed. Return NIL when POINT is in no list."
  (let ((stack '()))
    (dotimes (i point)
      (cond ((code-is text kinds i #\() (push i stack))
            ((code-is text kinds i #\)) (pop stack))))
    (when stack
      (values (first stack) (matching-close text kinds (first stack))))))

(defun bracket-partner (text point)
  "Return the offsets of a parenthesis that POINT is next to and of the
one that goes with it, as a list, or NIL. The one after POINT is looked at
first, then the one before it. A parenthesis in a string, a comment or
after a backslash is none, and one that is not closed has no partner."
  (let ((kinds (classify text)))
    (dolist (i (list point (1- point)))
      (let ((partner (cond ((code-is text kinds i #\()
                            (matching-close text kinds i))
                           ((code-is text kinds i #\))
                            (matching-open text kinds i)))))
        (when partner
          (return (list i partner)))))))

(defun skip-blank (text kinds i)
  "Return the first offset from I on that is not a blank or in a comment."
  (loop :while (and (< i (length text))
                    (or (whitespace-p (char text i))
                        (= 2 (aref kinds i))))
        :do (incf i))
  i)

(defun skip-blank-back (text kinds i)
  "Return the offset, going back from I, after the last character that is
no blank and not in a comment."
  (loop :while (and (> i 0)
                    (or (whitespace-p (char text (1- i)))
                        (= 2 (aref kinds (1- i)))))
        :do (decf i))
  i)

(defun prefix-start (text kinds start)
  "Return where the form that starts at START really starts, which is
before the quote, backquote, comma or #' that is in front of it."
  (loop :while (and (> start 0)
                    (zerop (aref kinds (1- start)))
                    (member (char text (1- start)) '(#\' #\` #\, #\@)))
        :do (decf start))
  (when (and (> start 0) (< start (length text))
             (zerop (aref kinds (1- start)))
             (char= #\# (char text (1- start)))
             (member (char text start) '(#\' #\()))
    (decf start))
  start)

(defun sexp-end (text kinds start)
  "Return the end of the form that starts at START, with its quotes, or
NIL when START is the end of a list or of the text."
  (let ((i start) (n (length text)))
    (loop :while (and (< i n) (zerop (aref kinds i))
                      (member (char text i) '(#\' #\` #\, #\@)))
          :do (incf i))
    (when (and (< (1+ i) n) (zerop (aref kinds i))
               (char= #\# (char text i))
               (member (char text (1+ i)) '(#\' #\()))
      (incf i))
    (when (and (< i n) (zerop (aref kinds i)) (char= #\' (char text i)))
      (incf i))
    (cond ((>= i n) (and (> i start) i))
          ((= 5 (aref kinds i))
           (let ((close (position 6 kinds :start i)))
             (if close (1+ close) n)))
          ((code-is text kinds i #\()
           (let ((close (matching-close text kinds i)))
             (if close (1+ close) n)))
          ((code-is text kinds i #\)) nil)
          (t
           (let ((j i))
             (loop :while (and (< j n)
                               (let ((k (aref kinds j)))
                                 (or (= k 3)
                                     (and (zerop k)
                                          (not (whitespace-p
                                                (char text j)))
                                          (not (member (char text j)
                                                       '(#\( #\))))))))
                   :do (incf j))
             (and (> j i) j))))))

(defun sexp-start (text kinds end)
  "Return the start of the form that ends before END, with its quotes,
skipping blanks, or NIL when a list opens or the text starts there."
  (let ((i (skip-blank-back text kinds end)))
    (when (> i 0)
      (let* ((j (1- i)) (c (char text j)) (k (aref kinds j)))
        (cond ((and (zerop k) (char= c #\)))
               (let ((open (matching-open text kinds j)))
                 (and open (prefix-start text kinds open))))
              ((= k 6)
               (let ((open (position 5 kinds :end j :from-end t)))
                 (and open (prefix-start text kinds open))))
              ((and (zerop k) (char= c #\()) nil)
              (t
               (loop :while (and (>= j 0)
                                 (let ((kind (aref kinds j)))
                                   (or (= kind 3)
                                       (and (zerop kind)
                                            (not (whitespace-p
                                                  (char text j)))
                                            (not (member (char text j)
                                                         '(#\( #\))))))))
                     :do (decf j))
               (prefix-start text kinds (1+ j))))))))

(defun next-sexp (text kinds point)
  "Return the start and the end of the form after POINT, or NIL."
  (let ((start (skip-blank text kinds point)))
    (when (< start (length text))
      (let ((end (sexp-end text kinds start)))
        (when end (values start end))))))

(defun sexps-in (text kinds open close)
  "Return the start and the end of each form in the list that is open at
OPEN and closed at CLOSE, as a list of conses."
  (let ((at (1+ open)) (forms '()))
    (loop
      (multiple-value-bind (start end) (next-sexp text kinds at)
        (if (and start (< start close))
            (progn (push (cons start end) forms) (setf at end))
            (return))))
    (nreverse forms)))

(defun list-around (text kinds point)
  "Return the open and the close of the list around POINT, only when it is
closed."
  (multiple-value-bind (open close) (enclosing text kinds point)
    (and open close (values open close))))

(defun space-before-p (text kinds point)
  "True when a delimiter put at POINT needs a space before it."
  (and (> point 0)
       (let ((c (char text (1- point))) (k (aref kinds (1- point))))
         (not (and (zerop k)
                   (or (whitespace-p c)
                       (member c '(#\( #\' #\` #\, #\@ #\#))))))))

(defun space-after-p (text kinds point)
  "True when a delimiter put at POINT needs a space after it."
  (and (< point (length text))
       (let ((c (char text point)) (k (aref kinds point)))
         (and (zerop k)
              (not (whitespace-p c))
              (not (member c '(#\) #\;)))))))


;;; Delimiters

(defun open-paren (text point)
  "Insert a pair of parentheses at POINT, with the cursor between them,
and a space on the side that needs one, as paredit does. In a string, a
comment or after a backslash NIL is given."
  (let ((kinds (classify text)))
    (unless (or (in-string-p kinds point) (in-comment-p text kinds point)
                (quoted-p kinds point))
      (let ((before (space-before-p text kinds point))
            (after (space-after-p text kinds point)))
        (list (list (list point 0
                          (format nil "~:[~; ~]()~:[~; ~]" before after)))
              (+ point (if before 2 1)))))))

(defun double-quote (text point)
  "Insert a pair of double quotes, or move over the quote that closes the
string POINT is in, or put a quote in a string with a backslash. In a
comment or after a backslash NIL is given."
  (let ((kinds (classify text)))
    (cond ((or (in-comment-p text kinds point) (quoted-p kinds point)) nil)
          ((in-string-p kinds point)
           (if (and (< point (length text)) (= 6 (aref kinds point)))
               (list '() (1+ point))
               (list (list (list point 0 "\\\"")) (+ point 2))))
          (t
           (let ((before (space-before-p text kinds point))
                 (after (space-after-p text kinds point)))
             (list (list (list point 0
                               (format nil "~:[~; ~]\"\"~:[~; ~]"
                                       before after)))
                   (+ point (if before 2 1))))))))

(defun close-paren (text point)
  "Move the cursor after the parenthesis that closes the list POINT is in,
and take away the blanks before it, as paredit does. In a string, a
comment, after a backslash or outside a list NIL is given."
  (let ((kinds (classify text)))
    (unless (or (in-string-p kinds point) (in-comment-p text kinds point)
                (quoted-p kinds point))
      (multiple-value-bind (open close) (list-around text kinds point)
        (when open
          (let ((from close))
            (loop :while (and (> from 0)
                              (whitespace-p (char text (1- from)))
                              (/= 2 (aref kinds (1- from))))
                  :do (decf from))
            (when (= 2 (kind-at kinds (1- from)))
              (setf from close))
            (list (and (> close from) (list (list from (- close from) "")))
                  (1+ from))))))))

(defun backspace (text point)
  "Delete back from POINT as paredit does: a pair that is empty goes
together, a delimiter that is not is moved over, and NIL is given for
the rest, which is an ordinary deletion."
  (let ((kinds (classify text)) (p (1- point)))
    (when (> point 0)
      (cond ((and (code-is text kinds p #\() (code-is text kinds point #\)))
             (list (list (list p 2 "")) p))
            ((and (= 5 (aref kinds p)) (= 6 (kind-at kinds point)))
             (list (list (list p 2 "")) p))
            ((or (code-is text kinds p #\() (code-is text kinds p #\))
                 (member (aref kinds p) '(5 6)))
             (list '() p))))))

(defun delete-forward (text point)
  "Delete forward from POINT as paredit does: a pair that is empty goes
together, a delimiter that is not is moved over, and NIL is given for
the rest."
  (let ((kinds (classify text)))
    (when (< point (length text))
      (cond ((and (code-is text kinds point #\()
                  (code-is text kinds (1+ point) #\)))
             (list (list (list point 2 "")) point))
            ((and (= 5 (aref kinds point)) (= 6 (kind-at kinds (1+ point))))
             (list (list (list point 2 "")) point))
            ((and (code-is text kinds point #\))
                  (code-is text kinds (1- point) #\())
             (list (list (list (1- point) 2 "")) (1- point)))
            ((or (code-is text kinds point #\() (code-is text kinds point #\))
                 (member (aref kinds point) '(5 6)))
             (list '() (1+ point)))))))


;;; Killing

(defun kill-line-region (text point)
  "Return the start and the end of what C-k kills at POINT, so that the
parentheses stay balanced: to the end of the line, to the end of a form
that goes past it, not past the parenthesis that closes the list, and
the line break when nothing is left on the line. NIL when there is
nothing to kill."
  (let* ((kinds (classify text))
         (n (length text))
         (eol (or (position #\Newline text :start point) n)))
    (cond
      ((>= point n) nil)
      ((in-string-p kinds point)
       (let* ((close (position 6 kinds :start point))
              (limit (if (and close (< close eol)) close eol)))
         (cond ((> limit point) (list point limit))
               ((< eol n) (list point (1+ eol))))))
      ((every #'whitespace-p (subseq text point eol))
       (when (< eol n) (list point (1+ eol))))
      (t
       (let ((target eol) (j point))
         (loop
           (setf j (skip-blank text kinds j))
           (when (>= j target) (return))
           (when (code-is text kinds j #\))
             (setf target j)
             (return))
           (let ((end (sexp-end text kinds j)))
             (unless end (return))
             (when (> end target)
               (setf target (or (position #\Newline text :start end) n)))
             (setf j end)))
         (when (> target point) (list point target)))))))

(defun kill-sexp-region (text point)
  "Return the start and the end of what C-M-k kills at POINT: the form
after it, or NIL."
  (let ((kinds (classify text)))
    (multiple-value-bind (start end) (next-sexp text kinds point)
      (when start (list point end)))))


;;; Structure

(defun slurp-forward (text point)
  "Move the parenthesis that closes the list POINT is in past the form
after it."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open
        (multiple-value-bind (start end) (next-sexp text kinds (1+ close))
          (when (and start (not (code-is text kinds start #\))))
            (list (list (list close 1 "") (list end 0 ")")) point)))))))

(defun slurp-backward (text point)
  "Move the parenthesis that opens the list POINT is in before the form
before it."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (declare (ignore close))
      (when open
        (let ((start (sexp-start text kinds open)))
          (when start
            (list (list (list open 1 "") (list start 0 "(")) point)))))))

(defun barf-forward (text point)
  "Move the parenthesis that closes the list POINT is in before the last
form in it."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open
        (let ((forms (sexps-in text kinds open close)))
          (when forms
            (let ((at (if (rest forms)
                          (cdr (car (last forms 2)))
                          (1+ open))))
              (list (list (list close 1 "")
                          (list at 0 (if (rest forms) ")" ") ")))
                    (min point at)))))))))

(defun barf-backward (text point)
  "Move the parenthesis that opens the list POINT is in after the first
form in it."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open
        (let ((forms (sexps-in text kinds open close)))
          (when forms
            (let ((at (if (rest forms) (car (second forms)) close)))
              (list (list (list open 1 "") (list at 0 "("))
                    (max point at)))))))))

(defun wrap-round (text point)
  "Put parentheses around the form after POINT, or a pair at POINT when
there is none, with the cursor after the first."
  (let ((kinds (classify text)))
    (unless (or (in-string-p kinds point) (in-comment-p text kinds point))
      (multiple-value-bind (start end) (next-sexp text kinds point)
        (if start
            (list (list (list start 0 "(") (list end 0 ")")) (1+ start))
            (list (list (list point 0 "()")) (1+ point)))))))

(defun splice (text point)
  "Take away the parentheses of the list POINT is in, and keep what is in
it."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open
        (list (list (list close 1 "") (list open 1 "")) (1- point))))))

(defun raise (text point)
  "Put the form after POINT in place of the list that it is in."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open
        (multiple-value-bind (start end) (next-sexp text kinds point)
          (when (and start (< start close))
            (list (list (list open (- (1+ close) open)
                              (subseq text start end)))
                  open)))))))

(defun split (text point)
  "Split the list, or the string, POINT is in into two, in place of the
blanks around POINT."
  (let* ((kinds (classify text))
         (string (in-string-p kinds point))
         (from point)
         (to point))
    (when (or string (list-around text kinds point))
      (loop :while (and (> from 0) (whitespace-p (char text (1- from))))
            :do (decf from))
      (loop :while (and (< to (length text)) (whitespace-p (char text to)))
            :do (incf to))
      (let ((new (if string "\" \"" ") (")))
        (list (list (list from (- to from) new))
              (1+ from))))))

(defun join (text point)
  "Join the two lists, or strings, either side of POINT into one."
  (let* ((kinds (classify text))
         (end (skip-blank-back text kinds point))
         (start (skip-blank text kinds point)))
    (when (and (> end 0) (< start (length text)))
      (let ((before (1- end)))
        (cond ((and (code-is text kinds before #\))
                    (code-is text kinds start #\())
               (list (if (= end start)
                         (list (list before 2 " "))
                         (list (list before 1 "") (list start 1 "")))
                     before))
              ((and (= 6 (aref kinds before)) (= 5 (aref kinds start)))
               (list (if (= end start)
                         (list (list before 2 " "))
                         (list (list before 1 "") (list start 1 "")))
                     before)))))))


;;; Moving

(defun forward-sexp (text point)
  "Return the cursor after the form after POINT."
  (let ((kinds (classify text)))
    (multiple-value-bind (start end) (next-sexp text kinds point)
      (when start (list '() end)))))

(defun backward-sexp (text point)
  "Return the cursor before the form before POINT."
  (let* ((kinds (classify text))
         (start (sexp-start text kinds point)))
    (when start (list '() start))))

(defun backward-up-list (text point)
  "Return the cursor before the list POINT is in."
  (let ((kinds (classify text)))
    (let ((open (enclosing text kinds point)))
      (when open (list '() open)))))

(defun forward-up-list (text point)
  "Return the cursor after the list POINT is in."
  (let ((kinds (classify text)))
    (multiple-value-bind (open close) (list-around text kinds point)
      (when open (list '() (1+ close))))))

(defun down-list (text point)
  "Return the cursor inside the next list after POINT."
  (let* ((kinds (classify text))
         (open (loop :for i :from point :below (length text)
                     :when (code-is text kinds i #\()
                       :return i)))
    (when open (list '() (1+ open)))))

(defun backward-down-list (text point)
  "Return the cursor inside the end of the last list before POINT."
  (let* ((kinds (classify text))
         (close (loop :for i :from (1- point) :downto 0
                      :when (code-is text kinds i #\))
                        :return i)))
    (when close (list '() close))))


;;; Comments

(defun comment-edits (text start end)
  "Return the edits that comment the lines of TEXT from the one START is
in to the one END is in, or take the comments away when each of them has
one. A comment is ;; and a blank, in at the indent of the least indented
line. Blank lines are left alone. NIL when there is no line."
  (let* ((last (if (and (> end start) (char= #\Newline (char text (1- end))))
                   (1- end)
                   end))
         (first (let ((p (position #\Newline text :end start :from-end t)))
                  (if p (1+ p) 0)))
         (lines '()))
    (loop :with at := first
          :while (and (<= at last) (<= at (length text)))
          :do (let* ((stop (or (position #\Newline text :start at)
                               (length text)))
                     (code (position-if-not #'whitespace-p text
                                            :start at :end stop)))
                (when code (push (list at code) lines))
                (setf at (1+ stop))))
    (setf lines (nreverse lines))
    (when lines
      (if (every (lambda (line) (char= #\; (char text (second line))))
                 lines)
          (loop :for (nil code) :in lines
                :collect (let* ((semis (or (position #\; text :start code
                                                           :test #'char/=)
                                           (length text)))
                                (blank (and (< semis (length text))
                                            (char= #\Space
                                                   (char text semis)))))
                           (list code (- (+ semis (if blank 1 0)) code)
                                 "")))
          (let ((column (reduce #'min lines
                                :key (lambda (line)
                                       (- (second line) (first line))))))
            (loop :for (at nil) :in lines
                  :collect (list (+ at column) 0 ";; ")))))))


(defun line-start (text at)
  "Return where the line of TEXT that AT is in starts."
  (let ((p (position #\Newline text :end at :from-end t)))
    (if p (1+ p) 0)))

(defun line-is (text start end marker)
  "True when the line of TEXT from START to END holds MARKER and nothing
else but blanks."
  (string= marker (string-trim '(#\Space #\Tab) (subseq text start end))))

(defun enclosing-block (text first stop)
  "Return the bounds, the start and the end of the line #| and then the
start and the end of the line |#, of the block of lines that the line of
TEXT from FIRST to STOP is in, or NIL when it is in none."
  (let ((open nil)
        (close nil))
    (loop :with end := (and (> first 0) (1- first))
          :while end
          :do (let ((start (line-start text end)))
                (cond ((line-is text start end "|#") (return))
                      ((line-is text start end "#|")
                       (setf open (list start end))
                       (return)))
                (setf end (and (> start 0) (1- start)))))
    (when open
      (loop :with start := (and (< stop (length text)) (1+ stop))
            :while start
            :do (let ((end (line-end text start)))
                  (cond ((line-is text start end "#|") (return))
                        ((line-is text start end "|#")
                         (setf close (list start end))
                         (return)))
                  (setf start (and (< end (length text)) (1+ end)))))
      (when close (append open close)))))

(defun block-comment-edits (text start end)
  "Return the edits that put the lines of TEXT from the one START is in to
the one END is in between a line #| and a line |#, at the indent of the
first, or take the two lines away when the lines are between them, or are
them. NIL when that cannot be done."
  (let* ((last (if (and (> end start)
                        (char= #\Newline (char text (1- end))))
                   (1- end)
                   end))
         (first (line-start text start))
         (stop (line-end text last))
         (code (or (position-if-not #'whitespace-p text :start first
                                                        :end stop)
                   first))
         (indent (subseq text first code))
         (before-end (and (> first 0) (1- first)))
         (before-start (and before-end (line-start text before-end)))
         (after-start (and (< stop (length text)) (1+ stop)))
         (after-end (and after-start (line-end text after-start))))
    (flet ((delete-line (from to)
             "The edit that takes the line from FROM to TO, and a newline."
             (if (< to (length text))
                 (list from (- (1+ to) from) "")
                 (list (max 0 (1- from)) (- to (max 0 (1- from))) ""))))
      (cond
        ;; The lines to take away are inside the region.
        ((and (< first stop)
              (line-is text first (line-end text first) "#|")
              (line-is text (line-start text stop) stop "|#")
              (/= first (line-start text stop)))
         (list (delete-line first (line-end text first))
               (delete-line (line-start text stop) stop)))
        ;; Or just around it.
        ((and before-start after-start
              (line-is text before-start before-end "#|")
              (line-is text after-start after-end "|#"))
         (list (delete-line before-start before-end)
               (delete-line after-start after-end)))
        ;; Or the cursor is in a block that is made of lines.
        ((and (= start end) (enclosing-block text first stop))
         (destructuring-bind (open-start open-end close-start close-end)
             (enclosing-block text first stop)
           (list (delete-line open-start open-end)
                 (delete-line close-start close-end))))
        (t
         (list (list first 0 (format nil "~A#|~%" indent))
               (if (< stop (length text))
                   (list (1+ stop) 0 (format nil "~A|#~%" indent))
                   (list stop 0 (format nil "~%~A|#" indent)))))))))
