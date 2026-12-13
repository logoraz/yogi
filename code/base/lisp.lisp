(defpackage :yogi/base/lisp
  (:use :cl)
  (:export #:scan
           #:last-sexp
           #:toplevel-form
           #:eval-text
           #:complete-symbol
           #:common-prefix
           #:*eval-package*)
  (:documentation "Reading, evaluating and completing Lisp in the running
image, as Emacs does for the scratch buffer. SCAN reads a text into
tokens, which colors them; LAST-SEXP and TOPLEVEL-FORM find the forms
that the eval commands act on; EVAL-TEXT evaluates a text here and says
what came of it; COMPLETE-SYMBOL finds the symbols a prefix may stand
for. Nothing here needs a window."))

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
