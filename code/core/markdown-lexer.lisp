(defpackage :yogi/core/markdown-lexer
  (:use :cl)
  (:import-from :yogi/core/lisp-lexer
                #:lex-lisp-line
                #:lisp-initial-state)
  (:export #:markdown-initial-state
           #:lex-markdown-line
           #:fence-dialect)
  (:documentation "Markdown read one line at a time, as LEX-LISP-LINE of
YOGI/CORE/LISP-LEXER reads Lisp, so that a window of a large text can be
colored from the state at its first line. The state is whether a fenced
block of code is open, by which fence, and, for a block of Lisp, the
dialect it is in and the state of the Lisp lexer at the line.

The tokens are (START END KIND) as places of the text, of the kinds
:HEADING, :FENCE, :CODE, :MARKUP, :STRONG, :EMPHASIS, :LINK and :URL, and
for the lines of a block of Common Lisp, Emacs Lisp or Scheme those of
YOGI/CORE/LISP-LEXER, which the fence names: lisp, elisp or scheme and
their usual other names. Spans of emphasis, code and links stay on their
line, and do not nest."))

(in-package :yogi/core/markdown-lexer)

;;; Code:

(defvar *states* (make-hash-table :test 'equal)
  "The states there are, by what they are made of.")

(defun intern-state (fence char count &optional dialect inner)
  "Return the state that the arguments make, the same one each time. FENCE
is true in a fenced block that CHAR, repeated COUNT times or more, closes.
DIALECT is the Lisp the block is of, or NIL, and INNER the state of the
Lisp lexer at the line."
  (let ((key (list fence char count dialect inner)))
    (or (gethash key *states*)
        (setf (gethash key *states*) key))))

(defun markdown-initial-state ()
  "Return the state of the first line of a text."
  (intern-state nil nil 0))

(defparameter *dialect-names*
  '((:cl "lisp" "common-lisp" "commonlisp" "cl" "lsp" "asd")
    (:elisp "elisp" "emacs-lisp" "emacs" "el")
    (:scheme "scheme" "scm" "guile" "guile-scheme" "ss" "sld"))
  "The Lisp each name of a language on a fence stands for.")

(defun blank-char-p (char)
  "True when CHAR is a space or a tab."
  (or (char= char #\Space) (char= char #\Tab)))

(defun skip-blanks (text start end)
  "Return the first place from START up to END that is not a blank, or END."
  (or (position-if-not #'blank-char-p text :start start :end end) end))

(defun fence-of (text start end)
  "Return the character and the length of the fence that the line of TEXT
from START up to END begins with, or NIL."
  (let ((at (skip-blanks text start end)))
    (when (and (<= (+ at 3) end) (member (char text at) '(#\` #\~)))
      (let* ((char (char text at))
             (stop (or (position char text :start at :end end :test #'char/=)
                       end)))
        (when (>= (- stop at) 3)
          (values char (- stop at) stop))))))

(defun fence-dialect (text start end)
  "Return the Lisp, :CL, :ELISP or :SCHEME, that the fence on the line of
TEXT from START up to END says the block is of, or NIL. The language is
the first word after the fence, with a brace or a dot before it allowed, as
{.lisp} has it."
  (multiple-value-bind (char count stop) (fence-of text start end)
    (declare (ignore char count))
    (when stop
      (let* ((from (or (position-if-not
                        (lambda (c) (or (blank-char-p c) (find c "{.")))
                        text :start stop :end end)
                       end))
             (to (or (position-if
                      (lambda (c) (or (blank-char-p c) (find c "},")))
                      text :start from :end end)
                     end))
             (word (string-downcase (subseq text from to))))
        (car (find-if (lambda (entry)
                        (member word (cdr entry) :test #'string=))
                      *dialect-names*))))))

(defun heading-p (text start end)
  "True when the line of TEXT from START up to END is a heading."
  (let ((at (skip-blanks text start end)))
    (and (< at end) (<= (- at start) 3) (char= (char text at) #\#)
         (let ((stop (or (position #\# text :start at :end end
                                            :test #'char/=)
                         end)))
           (and (<= (- stop at) 6)
                (or (= stop end) (blank-char-p (char text stop))))))))

(defun rule-p (text start end)
  "True when the line of TEXT from START up to END is a thematic break."
  (let ((chars (remove-if #'blank-char-p (subseq text start end))))
    (and (>= (length chars) 3)
         (member (char chars 0) '(#\- #\* #\_))
         (every (lambda (c) (char= c (char chars 0))) chars))))

(defun marker-end (text start end)
  "Return the end of the marks that begin the line of TEXT from START up
to END: the quote marks and the list marker, with the blank after each, or
START when there are none."
  (let ((i start) (listed nil))
    (loop
      (let ((at (skip-blanks text i end)))
        (cond
          ((and (< at end) (char= (char text at) #\>))
           (setf i (1+ at)))
          (listed (return))
          ((and (< at end) (member (char text at) '(#\- #\* #\+))
                (< (1+ at) end) (blank-char-p (char text (1+ at))))
           (setf i (1+ at) listed t))
          ((and (< at end) (digit-char-p (char text at)))
           (let ((stop (or (position-if-not #'digit-char-p text :start at
                                                                :end end)
                           end)))
             (if (and (< (1+ stop) end) (<= (- stop at) 9)
                      (member (char text stop) '(#\. #\)))
                      (blank-char-p (char text (1+ stop))))
                 (setf i (1+ stop) listed t)
                 (return))))
          (t (return)))))
    (if (> i start) (min end (skip-blanks text i end)) start)))

(defun word-char-p (char)
  "True when CHAR is a letter or a digit."
  (alphanumericp char))

(defun closing-run (text char count from end)
  "Return where the first run of exactly COUNT of CHAR begins in TEXT from
FROM up to END, or NIL."
  (let ((i from))
    (loop :while (< i end)
          :do (cond ((char= (char text i) #\\) (incf i 2))
                    ((char= (char text i) char)
                     (let ((stop (or (position char text :start i :end end
                                                         :test #'char/=)
                                     end)))
                       (when (= (- stop i) count)
                         (return-from closing-run i))
                       (setf i stop)))
                    (t (incf i))))
    nil))

(defun inline-tokens (text start end emit)
  "Call EMIT with the start, the end and the kind of each span of code,
emphasis, link and address on the line of TEXT from START up to END."
  (let ((i start))
    (loop :while (< i end)
          :do (let ((char (char text i)))
                (cond
                  ((char= char #\\) (incf i 2))
                  ((char= char #\`)
                   (let* ((stop (or (position #\` text :start i :end end
                                                       :test #'char/=)
                                    end))
                          (close (closing-run text #\` (- stop i) stop end)))
                     (cond (close
                            (funcall emit i (+ close (- stop i)) :code)
                            (setf i (+ close (- stop i))))
                           (t (setf i stop)))))
                  ((member char '(#\* #\_))
                   (setf i (emphasis text i end emit)))
                  ((or (char= char #\[)
                       (and (char= char #\!) (< (1+ i) end)
                            (char= (char text (1+ i)) #\[)))
                   (setf i (link text i end emit)))
                  ((and (char= char #\<) (< (1+ i) end)
                        (alpha-char-p (char text (1+ i))))
                   (let ((close (position #\> text :start i :end end)))
                     (cond ((and close (search "://" text :start2 i
                                                          :end2 close))
                            (funcall emit i (1+ close) :url)
                            (setf i (1+ close)))
                           (t (incf i)))))
                  ((and (char= char #\h) (url-at-p text i end))
                   (let ((stop (or (position-if
                                    (lambda (c)
                                      (or (blank-char-p c) (find c "<>)\"")))
                                    text :start i :end end)
                                   end)))
                     (funcall emit i stop :url)
                     (setf i stop)))
                  (t (incf i)))))))

(defun url-at-p (text i end)
  "True when an address that begins with http:// or https:// begins at I
in TEXT, and does not follow a letter."
  (and (or (= i 0) (not (word-char-p (char text (1- i)))))
       (or (and (<= (+ i 7) end) (string= "http://" text :start2 i
                                                         :end2 (+ i 7)))
           (and (<= (+ i 8) end) (string= "https://" text :start2 i
                                                          :end2 (+ i 8))))))

(defun emphasis (text i end emit)
  "Emit the span of emphasis that begins at I in TEXT, if it has one, and
return where to go on."
  (let* ((char (char text i))
         (stop (or (position char text :start i :end end :test #'char/=)
                   end))
         (count (- stop i)))
    (if (or (> count 3)
            (>= stop end)
            (blank-char-p (char text stop))
            (and (char= char #\_) (> i 0) (word-char-p (char text (1- i)))))
        stop
        (let ((close (closing-run text char count stop end)))
          (if (and close (> close stop)
                   (not (blank-char-p (char text (1- close))))
                   (or (char/= char #\_)
                       (>= (+ close count) end)
                       (not (word-char-p (char text (+ close count))))))
              (progn
                (funcall emit i (+ close count)
                         (if (>= count 2) :strong :emphasis))
                (+ close count))
              stop)))))

(defun link (text i end emit)
  "Emit the text and the address of the link that begins at I in TEXT, if
it has them, and return where to go on."
  (let* ((open (if (char= (char text i) #\!) (1+ i) i))
         (close (position #\] text :start (1+ open) :end end)))
    (cond
      ((and close (< (1+ close) end) (char= (char text (1+ close)) #\())
       (let ((stop (position #\) text :start (+ close 2) :end end)))
         (cond (stop
                (funcall emit i (1+ close) :link)
                (funcall emit (1+ close) (1+ stop) :url)
                (1+ stop))
               (t (1+ open)))))
      ((and close (< (1+ close) end) (char= (char text (1+ close)) #\[))
       (let ((stop (position #\] text :start (+ close 2) :end end)))
         (cond (stop (funcall emit i (1+ stop) :link) (1+ stop))
               (t (1+ open)))))
      (t (1+ open)))))

(defun lex-markdown-line (text start end base state)
  "Read the line of TEXT from START up to END, which is not at a line
break. The place I of TEXT is the place BASE+I of the whole text. STATE is
the state the line starts in. Return the list of its tokens, (START END
KIND) as places of the whole text, and the state of the next line."
  (destructuring-bind (fence char count dialect inner) state
    (let ((tokens '()))
      (flet ((emit (from to kind)
               (when (> to from)
                 (push (list (+ base from) (+ base to) kind) tokens))))
        (cond
          (fence
           (multiple-value-bind (found found-count stop)
               (fence-of text start end)
             (cond ((and found (char= found char) (>= found-count count)
                         (= stop (skip-blanks text stop end)))
                    (emit start end :fence)
                    (values (nreverse tokens) (markdown-initial-state)))
                   (dialect
                    (multiple-value-bind (lisp next)
                        (lex-lisp-line text start end base inner dialect)
                      (values lisp (intern-state t char count dialect
                                                 next))))
                   (t (emit start end :code)
                      (values (nreverse tokens) state)))))
          (t
           (multiple-value-bind (found found-count) (fence-of text start end)
             (cond
               (found
                (emit start end :fence)
                (let ((dialect (fence-dialect text start end)))
                  (values (nreverse tokens)
                          (intern-state t found found-count dialect
                                        (and dialect
                                             (lisp-initial-state))))))
               ((heading-p text start end)
                (emit start end :heading)
                (values (nreverse tokens) state))
               ((rule-p text start end)
                (emit start end :markup)
                (values (nreverse tokens) state))
               (t
                (let ((content (marker-end text start end)))
                  (emit (skip-blanks text start end) content :markup)
                  (inline-tokens text content end #'emit)
                  (values (nreverse tokens) state)))))))))))
