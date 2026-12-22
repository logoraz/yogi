(defpackage :yogi/core/lisp-lexer
  (:use :cl)
  (:import-from :yogi/core/lisp
                #:line-end
                #:number-token-p
                #:dialect-kind
                #:form-end
                #:skipped-form-end
                #:terminating-p
                #:whitespace-p)
  (:export #:lisp-initial-state
           #:lex-lisp-line
           #:lex-text
           #:*skip-lookahead*)
  (:documentation "Lisp read one line at a time, from the state the line
before left, so that a window of a large text can be colored without
reading what comes before it, once the state at its first line is known.

LEX-LISP-LINE takes a line, the state it starts in, and returns its tokens,
as SCAN of YOGI/CORE/LISP does, and the state of the next line. It reads
the Lisp of the dialect it is given, :CL, :ELISP or :SCHEME. A state is a
list of what is open at the end of a line: a string, a block comment of
some depth, the end of a form that #+ or #- makes the reader skip, and
whether a form has just been opened and whether a definer has just been
read. States are interned, so that equal ones are the same object and a
million lines share a few of them, and can be compared with EQ.

A symbol does not go over the end of a line, so that a bar that is not
closed on its line does not quote the next. Of a form that is skipped only
*SKIP-LOOKAHEAD* characters from the #+ are looked at."))

(in-package :yogi/core/lisp-lexer)

;;; Code:

(defvar *skip-lookahead* 4096
  "How far from a #+ or #- the form it skips is looked for.")

(defvar *states* (make-hash-table :test 'equal)
  "The states there are, by what they are made of.")

(defun intern-state (mode depth head-p after-definer skip-end)
  "Return the state that the arguments make, the same one each time. MODE
is NIL, :STRING or :BLOCK, with DEPTH the depth of the block comment;
SKIP-END is where a skipped form ends, as a place, or NIL."
  (let ((key (list mode depth head-p after-definer skip-end)))
    (or (gethash key *states*)
        (setf (gethash key *states*) key))))

(defun lisp-initial-state ()
  "Return the state of the first line of a text."
  (intern-state nil 0 nil nil nil))

(defun atom-stop (text start end)
  "Return the end of the symbol or number of TEXT that starts at START, as
ATOM-END does, but not after END."
  (let ((i start) (barred nil))
    (loop :while (< i end)
          :do (let ((c (char text i)))
                (cond ((char= c #\\) (incf i))
                      ((char= c #\|) (setf barred (not barred)))
                      ((and (not barred) (terminating-p c))
                       (return))))
              (incf i))
    (min i end)))

(defun string-close (line from end)
  "Return the place in LINE after the quote that closes the string that is
open at FROM, or NIL when it does not close before END."
  (let ((i from) (n end))
    (loop :while (< i n)
          :do (let ((c (char line i)))
                (cond ((char= c #\\) (incf i))
                      ((char= c #\") (return-from string-close (1+ i)))))
              (incf i))
    nil))

(defun block-close (line from end depth)
  "Read the block comment of DEPTH that is open at FROM in LINE up to END.
Return the place after it when it closes, or NIL, and the depth at the end."
  (let ((i from) (n end))
    (loop :while (< i n)
          :do (cond ((and (< (1+ i) n) (char= (char line i) #\|)
                          (char= (char line (1+ i)) #\#))
                     (incf i 2)
                     (when (zerop (decf depth))
                       (return-from block-close (values i 0))))
                    ((and (< (1+ i) n) (char= (char line i) #\#)
                          (char= (char line (1+ i)) #\|))
                     (incf i 2)
                     (incf depth))
                    (t (incf i))))
    (values nil depth)))

(defun lex-text (text)
  "Return the tokens of TEXT, all of it Lisp, as a list of (START END KIND)
in order, line by line from the state a text begins in."
  (let ((state (lisp-initial-state))
        (tokens '())
        (start 0)
        (size (length text)))
    (loop
      (let ((end (or (position #\Newline text :start start) size)))
        (multiple-value-bind (line next)
            (lex-lisp-line text start end 0 state)
          (setf tokens (nconc tokens line)
                state next))
        (when (>= end size)
          (return tokens))
        (setf start (1+ end))))))

(defun lex-lisp-line (text start end base state &optional (dialect :cl))
  "Read the line of TEXT from START up to END, which is not at a newline.
The place I of TEXT is the place BASE+I of the whole text, and TEXT goes on
after END, as far as it is to be looked at for a skipped form. STATE is the
state the line starts in, and DIALECT the Lisp it is of: :CL, :ELISP or
:SCHEME. Return a list of the tokens of the line, (START END KIND) as
places of the whole text, and the state of the next line."
  (destructuring-bind (mode depth head-p after-definer skip-end) state
    (let ((i start) (tokens '()))
      (labels ((emit (from to kind)
                 (push (list (+ base from) (+ base to) kind) tokens))
               (limited-text (text from)
                 (subseq text 0 (min (length text)
                                     (+ from *skip-lookahead*))))
               (skip-form (to)
                 (when to
                   (let ((line-to (min to end)))
                     (emit i line-to :comment)
                     (setf head-p nil)
                     (cond ((> to end)
                            (setf skip-end (+ base to)
                                  i end))
                           (t (setf i to))))
                   t))
               (finish ()
                 (return-from lex-lisp-line
                   (values (nreverse tokens)
                           (intern-state mode depth head-p after-definer
                                         skip-end)))))
        ;; What goes on from the line before.
        (when skip-end
          (let ((to (min end (- skip-end base))))
            (when (> to i) (emit i to :comment) (setf i to))
            (if (>= (+ base i) skip-end)
                (setf skip-end nil head-p nil)
                (finish))))
        (case mode
          (:string
           (let ((close (string-close text i end)))
             (when (and close (> close end)) (setf close nil))
             (let ((to (or close end)))
               (when (> to i) (emit i to :string))
               (setf i to)
               (if close
                   (setf mode nil head-p nil)
                   (finish)))))
          (:block
           (multiple-value-bind (close new-depth)
               (block-close text i end depth)
             (let ((to (or close end)))
               (when (> to i) (emit i to :comment))
               (setf i to)
               (if close
                   (setf mode nil depth 0)
                   (setf depth new-depth)))
             (unless close (finish)))))
        (loop :while (< i end)
              :do (let ((c (char text i))
                        (next (and (< (1+ i) end) (char text (1+ i)))))
                    (cond
                      ((whitespace-p c) (incf i))
                      ((char= c #\() (setf head-p t) (incf i))
                      ((char= c #\))
                       (setf head-p nil after-definer nil)
                       (incf i))
                      ((char= c #\;)
                       (emit i end :comment) (setf i end))
                      ((char= c #\")
                       (let ((close (string-close text (1+ i) end)))
                         (when (and close (> close end)) (setf close nil))
                         (emit i (or close end) :string)
                         (setf head-p nil)
                         (cond (close (setf i close))
                               (t (setf mode :string i end)))))
                      ((member c '(#\' #\` #\,))
                       (emit i (1+ i) :quote) (incf i))
                      ((and (char= c #\#) (eql next #\|))
                       (multiple-value-bind (close new-depth)
                           (block-close text (+ i 2) end 1)
                         (emit i (or close end) :comment)
                         (cond (close (setf i close))
                               (t (setf mode :block depth new-depth
                                        i end)))))
                      ((and (char= c #\#) (eql next #\\))
                       (let* ((to (min end (+ i 3)))
                              (to (max to (atom-stop text to end))))
                         (emit i to :character)
                         (setf i to head-p nil)))
                      ((and (char= c #\#) (member next '(#\+ #\-))
                            (eq dialect :cl)
                            (skip-form (skipped-form-end
                                        (limited-text text i) i))))
                      ((and (char= c #\#) (eql next #\;)
                            (eq dialect :scheme)
                            (skip-form (form-end (limited-text text i)
                                                 (+ i 2)))))
                      ((and (eq dialect :elisp) (char= c #\?) next)
                       (let ((to (if (char= next #\\)
                                     (let ((from (min end (+ i 3))))
                                       (atom-stop text from end))
                                     (+ i 2))))
                         (emit i to :character)
                         (setf i to head-p nil)))
                      ((and (char= c #\#) (member next '(#\' #\+ #\-)))
                       (emit i (+ i 2) (if (eql next #\') :reader
                                           :feature-test))
                       (incf i 2))
                      (t
                       (let* ((to (atom-stop text i end))
                              (to (if (= to i) (1+ i) to))
                              (name (subseq text i to))
                              (colon (position #\: name :start 1)))
                         (cond
                           ((and colon (char/= (char name 0) #\:)
                                 (char/= (char name 0) #\#))
                            (emit i (+ i colon 1) :namespace))
                           ((number-token-p name) (emit i to :number))
                           ((and (eq dialect :scheme)
                                 (member name '("#t" "#f" "#true" "#false")
                                         :test #'string=))
                            (emit i to :number))
                           (t
                            (let ((kind (dialect-kind dialect name head-p
                                                      after-definer)))
                              (when kind (emit i to kind))
                              (setf after-definer (eq kind :definer)))))
                         (setf head-p nil
                               i to))))))
        (finish)))))
