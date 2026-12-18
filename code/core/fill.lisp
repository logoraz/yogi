(defpackage :yogi/core/fill
  (:use :cl)
  (:import-from :yogi/core/lisp
                #:scan
                #:toplevel-form
                #:whitespace-p)
  (:export #:fill-words
           #:paragraph-at
           #:fill-paragraph-region
           #:fill-break
           #:*fill-styles*)
  (:documentation "Hard wrapping: setting the lines of a paragraph to a
column, as M-q does in Emacs, and breaking a line as it is typed past the
column, as Auto Fill mode does.

What is a paragraph, what each of its lines starts with, and where text
may be broken depends on the style of the text:

| Style     | A paragraph is                                          |
| --------- | ------------------------------------------------------- |
| :text     | lines that are not blank, indented as the line is       |
| :markdown | a paragraph, a list item or a quote; not code, headings |
| :lisp     | whole line comments, and docstrings; never code         |

Everything here works on a string and returns what to put in its place, so
that the buffer is changed once, as one change. A region is given by its
START, END, the width LEAD of what is before it on its first line and kept
as it is, and the PREFIX that each of the other lines starts with."))

(in-package :yogi/core/fill)

;;; Code:

(defparameter *fill-styles* '(:text :markdown :lisp)
  "The styles of text that can be filled.")


;;; Lines

(defun line-start (text position)
  "Return the start of the line of TEXT that POSITION is in."
  (let ((newline (position #\Newline text :end position :from-end t)))
    (if newline (1+ newline) 0)))

(defun line-end (text position)
  "Return the end of the line of TEXT that POSITION is in, before its line
break."
  (or (position #\Newline text :start position) (length text)))

(defun next-start (text start)
  "Return the start of the line after the one that starts at START, or NIL
when it is the last."
  (let ((end (line-end text start)))
    (and (< end (length text)) (1+ end))))

(defun previous-start (text start)
  "Return the start of the line before the one that starts at START, or NIL
when it is the first."
  (and (plusp start) (line-start text (1- start))))

(defun blank-char-p (char)
  "True when CHAR is a space or a tab."
  (or (char= char #\Space) (char= char #\Tab)))

(defun skip-blanks (text start end)
  "Return the first place from START up to END that is not a space or a
tab, or END."
  (or (position-if-not #'blank-char-p text :start start :end end) end))

(defun trim-end (text start end)
  "Return the end of the text from START up to END without the blanks at
its end."
  (let ((last (position-if-not #'blank-char-p text :start start :end end
                                                   :from-end t)))
    (if last (1+ last) start)))

(defun blank-line-p (text start)
  "True when the line of TEXT that starts at START has only blanks."
  (let ((end (line-end text start)))
    (= end (skip-blanks text start end))))

;;; Filling words

(defun words-of (text)
  "Return the words of TEXT, which blanks and line breaks part."
  (let ((words '()) (start nil))
    (dotimes (i (length text))
      (if (member (char text i) '(#\Space #\Tab #\Newline #\Return))
          (when start
            (push (subseq text start i) words)
            (setf start nil))
          (unless start (setf start i))))
    (when start (push (subseq text start) words))
    (nreverse words)))

(defun fill-words (text column lead prefix)
  "Return TEXT with its lines set to COLUMN: its words one space apart,
as many on a line as fit. The first line has LEAD characters before it,
and each of the others starts with PREFIX. A word longer than a line is
on a line of its own."
  (with-output-to-string (out)
    (let ((width lead) (first t))
      (dolist (word (words-of text))
        (cond (first (setf first nil))
              ((<= (+ width 1 (length word)) column)
               (write-char #\Space out)
               (incf width))
              (t (write-char #\Newline out)
                 (write-string prefix out)
                 (setf width (length prefix))))
        (write-string word out)
        (incf width (length word))))))


;;; Text

(defun text-paragraph (text point)
  "Return the start and end of the paragraph of plain text that has POINT
in it, the width of what is before the start on its line, and the prefix
of its other lines, or NIL when POINT is on a blank line."
  (let ((first (line-start text point)))
    (unless (blank-line-p text first)
      (loop :for previous := (previous-start text first)
            :while (and previous (not (blank-line-p text previous)))
            :do (setf first previous))
      (let ((last first))
        (loop :for next := (next-start text last)
              :while (and next (not (blank-line-p text next)))
              :do (setf last next))
        (let* ((end (line-end text first))
               (start (skip-blanks text first end))
               (second (and (/= first last) (next-start text first)))
               (prefix (subseq text (or second first)
                               (skip-blanks text (or second first)
                                            (line-end text
                                                      (or second first))))))
          (values start (trim-end text start (line-end text last))
                  (- start first) prefix))))))


;;; Markdown

(defun fence-line-p (text start)
  "True when the line of TEXT at START opens or closes a fenced block."
  (let* ((end (line-end text start))
         (at (skip-blanks text start end)))
    (and (<= (+ at 3) end)
         (member (char text at) '(#\` #\~))
         (char= (char text at) (char text (+ at 1)) (char text (+ at 2))))))

(defun in-fence-p (text start)
  "True when the line of TEXT at START is in a fenced block, as its
opening line is, but not the line that closes it."
  (let ((inside nil) (line 0))
    (loop :while (and line (< line start))
          :do (when (fence-line-p text line)
                (setf inside (not inside)))
              (setf line (next-start text line)))
    inside))

(defun marker-end (text start end)
  "Return where the text of a list item begins in the line of TEXT from
START up to END, when it begins with a list marker, else NIL."
  (let* ((at (skip-blanks text start end))
         (i at))
    (cond ((>= at end) nil)
          ((member (char text at) '(#\- #\* #\+)) (setf i (1+ at)))
          ((digit-char-p (char text at))
           (loop :while (and (< i end) (digit-char-p (char text i)))
                 :do (incf i))
           (if (and (< i end) (member (char text i) '(#\. #\)))
                    (<= (- i at) 9))
               (incf i)
               (return-from marker-end nil)))
          (t (return-from marker-end nil)))
    (and (< i end) (blank-char-p (char text i))
         (skip-blanks text i end))))

(defun rule-line-p (text start end)
  "True when the line of TEXT from START up to END is a thematic break."
  (let ((chars (remove-if #'blank-char-p (subseq text start end))))
    (and (>= (length chars) 3)
         (member (char chars 0) '(#\- #\* #\_))
         (every (lambda (c) (char= c (char chars 0))) chars))))

(defun quote-prefix-end (text start end)
  "Return the end of the quote marks at the start of the line of TEXT from
START up to END, with the blank after each, or NIL when it has none."
  (let ((i (skip-blanks text start end)) (marks 0))
    (loop :while (and (< i end) (char= (char text i) #\>))
          :do (incf i) (incf marks)
              (when (and (< i end) (blank-char-p (char text i)))
                (incf i)))
    (and (plusp marks) i)))

(defun markdown-kind (text start)
  "Return what the line of TEXT at START is in Markdown: :BLANK, :FENCE,
:HEADING, :RULE, :TABLE, :HTML, :ITEM, :QUOTE or :PLAIN. A line in a
fenced block is told by IN-FENCE-P."
  (let* ((end (line-end text start))
         (at (skip-blanks text start end)))
    (cond ((= at end) :blank)
          ((fence-line-p text start) :fence)
          ((and (char= (char text at) #\#)
                (let ((i (or (position #\# text :start at :end end
                                                 :test #'char/=)
                             end)))
                  (and (<= (- i at) 6)
                       (or (= i end) (blank-char-p (char text i))))))
           :heading)
          ((every (lambda (c) (char= c #\=)) (subseq text at end)) :heading)
          ((rule-line-p text start end) :rule)
          ((char= (char text at) #\|) :table)
          ((and (char= (char text at) #\<) (< (1+ at) end)
                (or (alpha-char-p (char text (1+ at)))
                    (find (char text (1+ at)) "/!")))
           :html)
          ((marker-end text start end) :item)
          ((quote-prefix-end text start end) :quote)
          (t :plain))))

(defun markdown-paragraph (text point)
  "Return the start and end of the paragraph, list item or quote of
Markdown TEXT that has POINT in it, the width of what is before the start
on its line, and the prefix of its other lines. NIL when POINT is in code,
a heading, a table or a blank line."
  (let* ((line (line-start text point))
         (kind (markdown-kind text line)))
    (when (and (member kind '(:plain :item :quote))
               (not (in-fence-p text line)))
      (if (eq kind :quote)
          (quote-paragraph text line)
          (flow-paragraph text line)))))

(defun quote-paragraph (text line)
  "Return what MARKDOWN-PARAGRAPH does for the quote that has the line of
TEXT at LINE in it."
  (flet ((prefix-of (start)
           (subseq text start (quote-prefix-end text start
                                                (line-end text start))))
         (same-p (start prefix)
           (and (eq :quote (markdown-kind text start))
                (let ((end (line-end text start)))
                  (and (string= prefix
                                (subseq text start
                                        (min end (+ start (length prefix)))))
                       (< (quote-prefix-end text start end) end)
                       (/= (quote-prefix-end text start end)
                           (skip-blanks text start end)))))))
    (let ((prefix (prefix-of line)) (first line) (last line))
      (when (same-p line prefix)
        (loop :for previous := (previous-start text first)
              :while (and previous (same-p previous prefix))
              :do (setf first previous))
        (loop :for next := (next-start text last)
              :while (and next (same-p next prefix))
              :do (setf last next))
        (let ((start (+ first (length prefix))))
          (values start (trim-end text start (line-end text last))
                  (length prefix) prefix))))))

(defun flow-paragraph (text line)
  "Return what MARKDOWN-PARAGRAPH does for the item or the paragraph that
has the line of TEXT at LINE in it."
  (let ((first line) (last line))
    (loop :until (eq :item (markdown-kind text first))
          :do (let ((previous (previous-start text first)))
                (if (and previous
                         (member (markdown-kind text previous)
                                 '(:plain :item)))
                    (setf first previous)
                    (return))))
    (loop :for next := (next-start text last)
          :while (and next (eq :plain (markdown-kind text next)))
          :do (setf last next))
    (let* ((end (line-end text first))
           (marker (marker-end text first end))
           (start (or marker (skip-blanks text first end))))
      (values start (trim-end text start (line-end text last))
              (- start first)
              (if marker
                  (make-string (- marker first) :initial-element #\Space)
                  (subseq text first start))))))


;;; Lisp

(defun comment-start (text start end)
  "Return where the semicolons of the whole line comment that is the line
of TEXT from START up to END begin, the end of the semicolons, and where
the words of the comment begin, or NIL when the line is not a comment."
  (let ((at (skip-blanks text start end)))
    (when (and (< at end) (char= (char text at) #\;))
      (let* ((semis (or (position #\; text :start at :end end :test #'char/=)
                        end)))
        (values at semis (skip-blanks text semis end))))))

(defun comment-paragraph (text line)
  "Return what the paragraph of the whole line comment at LINE is, as
PARAGRAPH-AT gives it, or NIL when its line has no words."
  (flet ((key (start)
           (let ((end (line-end text start)))
             (multiple-value-bind (at semis words)
                 (comment-start text start end)
               (and at (< words end)
                    (list (subseq text start at) (- semis at)))))))
    (let ((own (key line)))
      (when own
        (let ((first line) (last line))
          (loop :for previous := (previous-start text first)
                :while (and previous (equal own (key previous)))
                :do (setf first previous))
          (loop :for next := (next-start text last)
                :while (and next (equal own (key next)))
                :do (setf last next))
          (let* ((end (line-end text first)))
            (multiple-value-bind (at semis words)
                (comment-start text first end)
              (declare (ignore at semis))
              (values words (trim-end text words (line-end text last))
                      (- words first)
                      (subseq text first words)))))))))

(defun scan-skips (text)
  "Return a vector that has for each character of TEXT the kind of the
string, comment or character that it is in, or NIL, and the list of where
those begin."
  (let ((skips (make-array (length text) :initial-element nil))
        (starts '()))
    (loop :for (start end kind) :in (scan text)
          :when (member kind '(:string :comment :character))
            :do (push (cons start kind) starts)
                (fill skips kind :start start :end end))
    (values skips starts)))

(defun enclosing-open (text skips position)
  "Return where the list that POSITION is in begins in TEXT, or NIL."
  (let ((stack '()))
    (dotimes (i position)
      (unless (aref skips i)
        (case (char text i)
          (#\( (push i stack))
          (#\) (pop stack)))))
    (car stack)))

(defun elements-before (text skips starts open position)
  "Return how many elements the list that begins at OPEN in TEXT has
before POSITION."
  (let ((count 0) (depth 0) (in-atom nil))
    (loop :for i :from (1+ open) :below position
          :do (let ((char (char text i)))
                (cond
                  ((aref skips i)
                   (when (and (zerop depth) (assoc i starts)
                              (not (eq :comment (aref skips i))))
                     (incf count)))
                  ((char= char #\()
                   (when (and (zerop depth) (not in-atom)) (incf count))
                   (incf depth))
                  ((char= char #\))
                   (decf depth) (setf in-atom nil))
                  ((whitespace-p char) (setf in-atom nil))
                  ((zerop depth)
                   (unless in-atom (incf count) (setf in-atom t))))))
    count))

(defun documentation-keyword-p (text position)
  "True when the word before POSITION in TEXT is :documentation."
  (let ((end (or (position-if-not #'whitespace-p text :end position
                                                      :from-end t)
                 -1)))
    (and (>= end 0)
         (let ((start (let ((p (position-if (lambda (c)
                                              (or (whitespace-p c)
                                                  (find c "()")))
                                            text :end (1+ end)
                                                 :from-end t)))
                        (if p (1+ p) 0))))
           (string-equal ":documentation" (subseq text start (1+ end)))))))

(defun docstring-range (text point)
  "Return where the text of the docstring that has POINT in it begins and
ends in TEXT, as the places after the opening quote and before the closing
one, or NIL when POINT is in no docstring. A docstring is a string that a
definition has where its documentation goes, or that follows
:DOCUMENTATION."
  (multiple-value-bind (form-start form-end) (toplevel-form text point)
    (when (and form-start (<= form-start point form-end))
      (let* ((form (subseq text form-start form-end))
             (at (- point form-start)))
        (multiple-value-bind (skips starts) (scan-skips form)
          (let ((token (find-if (lambda (token)
                                  (and (eq :string (cdr token))
                                       (< (car token) at)
                                       (inside-string-p form (car token)
                                                        at)))
                                starts)))
            (when token
              (let* ((start (car token))
                     (end (string-end form start))
                     (open (enclosing-open form skips start)))
                (when (or (documentation-keyword-p form start)
                          (and open
                               (definition-docstring-p form skips starts
                                 open start)))
                  (values (+ form-start start 1)
                          (+ form-start
                             (if (closed-string-p form start end)
                                 (1- end)
                                 end))))))))))))

(defun string-end (form start)
  "Return the end of the string of FORM that begins at START: the place
after the closing quote, or the end of FORM."
  (let ((i (1+ start)))
    (loop :while (< i (length form))
          :do (case (char form i)
                (#\\ (incf i))
                (#\" (return-from string-end (1+ i))))
              (incf i))
    (length form)))

(defun inside-string-p (form start at)
  "True when AT is in the string of FORM that begins at START, after its
opening quote and before its closing one."
  (let ((end (string-end form start)))
    (if (closed-string-p form start end)
        (<= at (1- end))
        (<= at end))))

(defun closed-string-p (form start end)
  "True when the string of FORM from START up to END has its closing
quote."
  (and (> end (1+ start)) (char= (char form (1- end)) #\")
       (let ((slashes 0) (i (- end 2)))
         (loop :while (and (> i start) (char= (char form i) #\\))
               :do (incf slashes) (decf i))
         (evenp slashes))))

(defun definition-docstring-p (form skips starts open start)
  "True when the string that begins at START in FORM is where the
definition that begins at OPEN has its docstring."
  (let* ((head-start (skip-blanks form (1+ open) (length form)))
         (head-end (or (position-if (lambda (c)
                                      (or (whitespace-p c) (find c "()")))
                                    form :start head-start)
                       (length form)))
         (head (subseq form head-start head-end)))
    (and (> (length head) 3)
         (string-equal "def" head :end2 3)
         (>= (elements-before form skips starts open start)
             (if (string-equal head "defstruct") 2 3)))))

(defun lisp-paragraph (text point)
  "Return what PARAGRAPH-AT gives for Lisp: the paragraph of a whole line
comment, or of a docstring, that has POINT in it."
  (let ((line (line-start text point)))
    (if (comment-start text line (line-end text line))
        (comment-paragraph text line)
        (multiple-value-bind (from to) (docstring-range text point)
          (when from (docstring-paragraph text point from to))))))

(defun docstring-paragraph (text point from to)
  "Return what PARAGRAPH-AT gives for the paragraph that has POINT in it
of the docstring whose text is TEXT from FROM up to TO."
  (let ((string-line (line-start text from)))
    (flet ((blank-p (start)
             (let ((a (max start from))
                   (b (min (line-end text start) to)))
               (>= (skip-blanks text a (max a b)) (max a b))))
           (inside-p (start) (and start (<= start to))))
      (let ((first (line-start text point)) (last (line-start text point)))
        (unless (blank-p first)
          (loop :for previous := (previous-start text first)
                :while (and previous (>= previous string-line)
                            (not (blank-p previous)))
                :do (setf first previous))
          (loop :for next := (next-start text last)
                :while (and (inside-p next) (not (blank-p next)))
                :do (setf last next))
          (let* ((head (= first string-line))
                 (start (if head
                            from
                            (skip-blanks text first (line-end text first))))
                 (second (and (/= first last) (next-start text first)))
                 (prefix (cond (second
                                (subseq text second
                                        (skip-blanks text second
                                                     (line-end text second))))
                               (head "")
                               (t (subseq text first start)))))
            (values start
                    (trim-end text start (min to (line-end text last)))
                    (- start first) prefix)))))))


;;; Asking

(defun paragraph-at (style text point)
  "Return where the paragraph of TEXT that has POINT in it is, in the
STYLE: its start and end, the width of what is before the start on its
line, and the prefix of its other lines. NIL when there is none."
  (ecase style
    (:text (text-paragraph text point))
    (:markdown (markdown-paragraph text point))
    (:lisp (lisp-paragraph text point))))

(defun region-words (style text start end)
  "Return the text of TEXT from START up to END, a paragraph of the STYLE,
without what each line after the first starts with, the blanks, the quote
marks of Markdown or the semicolons of a comment."
  (with-output-to-string (out)
    (write-string text out :start start
                          :end (min end (line-end text start)))
    (let ((line (next-start text start)))
      (loop :while (and line (< line end))
            :do (let* ((stop (line-end text line))
                       (words (or (and (eq style :lisp)
                                       (nth-value 2 (comment-start text line
                                                                   stop)))
                                  (and (eq style :markdown)
                                       (quote-prefix-end text line stop))
                                  (skip-blanks text line stop))))
                  (write-char #\Newline out)
                  (write-string text out :start (min words (min stop end))
                                         :end (min stop end)))
                (setf line (next-start text line))))))

(defun fill-paragraph-region (style text point column)
  "Return what filling the paragraph that has POINT in it does to TEXT in
the STYLE, to COLUMN: the start and end of the text to replace, and what to
put there. NIL when there is no paragraph, or it is filled already."
  (multiple-value-bind (start end lead prefix) (paragraph-at style text point)
    (when start
      (let ((new (fill-words (region-words style text start end)
                             column lead prefix)))
        (unless (string= new (subseq text start end))
          (values start end new))))))

(defun break-context (style text point)
  "Return where the words of the line that POINT is on begin, which is
where it may not be broken before, and the prefix a new line gets, when
that line may be broken, else NIL."
  (let* ((line (line-start text point))
         (end (line-end text line)))
    (ecase style
      (:text
       (let ((words (skip-blanks text line end)))
         (values words (subseq text line words))))
      (:markdown
       (let ((kind (markdown-kind text line)))
         (when (and (member kind '(:plain :item :quote))
                    (not (in-fence-p text line)))
           (multiple-value-bind (start paragraph-end lead prefix)
               (markdown-paragraph text point)
             (declare (ignore paragraph-end lead))
             (when start
               (values (cond ((= (line-start text start) line) start)
                             ((eq kind :quote)
                              (quote-prefix-end text line end))
                             (t (skip-blanks text line end)))
                       prefix))))))
      (:lisp
       (multiple-value-bind (at semis words) (comment-start text line end)
         (declare (ignore semis))
         (cond ((and at (> point at))
                (values words (subseq text line words)))
               (at nil)
               (t
                (multiple-value-bind (from to) (docstring-range text point)
                  (when (and from (<= from point to))
                    (values (max from line) ""))))))))))

(defun fill-break (style text point column)
  "Return how to break the line of TEXT that POINT is on, when a space is
typed at POINT, if it has gone past COLUMN: the start and end of the blanks
to replace, and the prefix that follows the new line break. NIL when the
line is not past COLUMN or may not be broken."
  (let ((line (line-start text point)))
    (when (> (- point line) column)
      (multiple-value-bind (words prefix) (break-context style text point)
        (when words
          (let ((best nil) (after nil))
            (loop :for i :from words :below point
                  :do (when (and (blank-char-p (char text i))
                                 (> i words)
                                 (not (blank-char-p (char text (1- i)))))
                        (cond ((<= (- i line) column) (setf best i))
                              ((null after) (setf after i)))))
            (let ((at (or best after)))
              (when at
                (let ((end (skip-blanks text at point)))
                  (values at end prefix))))))))))
