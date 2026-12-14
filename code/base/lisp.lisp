(defpackage :yogi/base/lisp
  (:use :cl)
  (:export #:scan
           #:last-sexp
           #:toplevel-form
           #:eval-text
           #:complete-symbol
           #:common-prefix
           #:indentation
           #:line-indents
           #:*eval-package*)
  (:documentation "Reading, evaluating and completing Lisp in the running
image, as Emacs does for the scratch buffer. SCAN reads a text into
tokens, which colors them; LAST-SEXP and TOPLEVEL-FORM find the forms
that the eval commands act on; EVAL-TEXT evaluates a text here and says
what came of it; COMPLETE-SYMBOL finds the symbols a prefix may stand
for. INDENTATION finds the column a line of Lisp is indented to, by the
rules of Emacs. Nothing here needs a window."))

(in-package :yogi/base/lisp)


;;; Code:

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

(defun scan (text)
  "Read TEXT into tokens, a list of (START END KIND) in order, where KIND
is :COMMENT, :STRING, :CHARACTER, :NUMBER, :QUOTE, :READER, :KEYWORD,
:UNINTERNED, :LAMBDA-KEYWORD, :SPECIAL, :DEFINER, :DEFINED,
:PACKAGE-KEYWORD, :FEATURE-TEST or :NAMESPACE. Plain symbols and
parentheses have none. A string or a comment that is not closed runs to
the end of TEXT."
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
