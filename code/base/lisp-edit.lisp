(defpackage :yogi/base/lisp-edit
  (:use :cl)
  (:export #:open-paren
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
  (:documentation "Editing Lisp by its structure, as paredit does, and
commenting lines, for a text and the offset of the cursor in it. Each
operation gives NIL when it has nothing to do, and the key is then left
to be what it is, or a list of EDITS and the CURSOR the cursor is at once
they are done. The edits are (OFFSET DELETE INSERT), as in
YOGI/BASE/RECTANGLE, which has APPLY-EDITS, and the cursor is an offset in
the text as it is after them. The kill operations give the START and the
END of what is to be killed instead. Nothing here needs a window."))

(in-package :yogi/base/lisp-edit)


;;; Code:

;;; Kinds of characters: 0 is code, 1 is in a string, 2 in a comment, 3 is
;;; one that a backslash quotes, 5 and 6 the quotes that open and close a
;;; string.

(defun whitespace-p (char)
  "True when CHAR is a blank or a line break."
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun block-comment-end (text start)
  "Return the end of the #| comment in TEXT that starts at START, with
comments in it allowed, or the end of TEXT if it is not closed."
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


(defun line-end (text at)
  "Return where the line of TEXT that AT is in ends: the newline, or the
end of TEXT."
  (or (position #\Newline text :start at) (length text)))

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
