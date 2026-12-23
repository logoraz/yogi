(defpackage :yogi/core/markdown-html
  (:use :cl)
  (:export #:markdown-html
           #:markdown-document
           #:html-document
           #:escape-html)
  (:documentation "Markdown turned into HTML, for the preview of a text.

It reads the Markdown that people write for notes and documents: headings
of both kinds, paragraphs, lists of bullets, numbers and tasks that nest,
quotes, fenced and indented code, tables with their alignment, rules,
emphasis, strong text, struck text, code, links, images and autolinks,
and the backslash. Of the HTML that is typed in a text, only a few tags
are passed on, those that README files use to show pictures: <img>, and
<p>, <div> and <center> around it, with the attributes that place it.
The rest is shown as text, and a link to a script is dropped, since the
preview is of a file that nobody has checked.

Nothing of the toolkit is here, so what it does is checked by tests."))

(in-package :yogi/core/markdown-html)

;;; Code:

(defun escape-html (text)
  "Return TEXT with the characters that HTML reads as markup, & < > and
the quote, written as entities."
  (with-output-to-string (out)
    (loop :for char :across text
          :do (case char
                (#\& (write-string "&amp;" out))
                (#\< (write-string "&lt;" out))
                (#\> (write-string "&gt;" out))
                (#\" (write-string "&quot;" out))
                (t (write-char char out))))))

(defun blank-p (line)
  "True when LINE has nothing in it but spaces and tabs."
  (every (lambda (char) (member char '(#\Space #\Tab))) line))

(defun indent-of (line)
  "Return the number of columns of white space that LINE starts with, a
tab counting as four."
  (let ((columns 0))
    (loop :for char :across line
          :do (case char
                (#\Space (incf columns))
                (#\Tab (incf columns 4))
                (t (return))))
    columns))

(defun drop-indent (line columns)
  "Return LINE without the first COLUMNS columns of its white space, or
without all of it when it has less."
  (let ((position 0)
        (taken 0))
    (loop :while (and (< position (length line)) (< taken columns))
          :do (case (char line position)
                (#\Space (incf taken))
                (#\Tab (incf taken 4))
                (t (return)))
              (incf position))
    (subseq line position)))

(defun split-lines (text)
  "Return the lines of TEXT as a list, without the line ends, whether
they are written as a newline or as a return and a newline."
  (let ((lines '())
        (start 0))
    (loop :for end := (position #\Newline text :start start)
          :do (push (string-right-trim '(#\Return)
                                       (subseq text start end))
                    lines)
              (if end
                  (setf start (1+ end))
                  (return)))
    (nreverse lines)))

(defun trim (text)
  "Return TEXT without the spaces and tabs at its ends."
  (string-trim '(#\Space #\Tab) text))


;;; Raw HTML

(defun parse-tag (text start)
  "Read the HTML tag that begins at START in TEXT, where the < is. Return
its name in lower case, true when it is a closing tag, the list of its
attributes as (name . value) with the names in lower case, and the place
after the >, or NIL when what is there is no tag."
  (let ((index (1+ start))
        (size (length text))
        (closing nil)
        (attributes '()))
    (flet ((here () (and (< index size) (char text index)))
           (name-char-p (char)
             (or (alphanumericp char) (find char "-_:"))))
      (when (eql (here) #\/)
        (setf closing t)
        (incf index))
      (let ((begin index))
        (loop :while (and (here) (alphanumericp (here))) :do (incf index))
        (when (= begin index)
          (return-from parse-tag nil))
        (let ((name (string-downcase (subseq text begin index))))
          (loop
            (loop :while (and (here) (member (here) '(#\Space #\Tab
                                                      #\Newline #\Return)))
                  :do (incf index))
            (let ((char (here)))
              (cond
                ((null char) (return-from parse-tag nil))
                ((char= char #\>)
                 (return (values name closing (nreverse attributes)
                                 (1+ index))))
                ((char= char #\/) (incf index))
                ((name-char-p char)
                 (let ((from index))
                   (loop :while (and (here) (name-char-p (here)))
                         :do (incf index))
                   (let ((attribute (string-downcase
                                     (subseq text from index)))
                         (value ""))
                     (when (eql (here) #\=)
                       (incf index)
                       (let ((quote (here)))
                         (if (member quote '(#\" #\'))
                             (let ((close (position quote text
                                                    :start (1+ index))))
                               (unless close
                                 (return-from parse-tag nil))
                               (setf value (subseq text (1+ index) close)
                                     index (1+ close)))
                             (let ((from index))
                               (loop :while (and (here)
                                                 (not (member (here)
                                                              '(#\Space #\Tab
                                                                #\Newline
                                                                #\>))))
                                     :do (incf index))
                               (setf value (subseq text from index))))))
                     (push (cons attribute value) attributes))))
                (t (return-from parse-tag nil))))))))))

(defun dimension-p (text)
  "True when TEXT is a size for a picture: digits, and % or px after."
  (let* ((end (or (position-if-not #'digit-char-p text) (length text)))
         (unit (subseq text end)))
    (and (< 0 end 6)
         (member unit '("" "%" "px") :test #'string=))))

(defun image-tag (attributes)
  "Return the <img> that the ATTRIBUTES of an img tag make, with the ones
that place the picture, src, alt, width, height and align, or the alt text
alone when it has no source that is safe."
  (flet ((attribute (name) (cdr (assoc name attributes :test #'string=))))
    (let ((src (attribute "src"))
          (alt (or (attribute "alt") ""))
          (width (attribute "width"))
          (height (attribute "height"))
          (align (and (attribute "align")
                      (string-downcase (attribute "align")))))
      (if (and src (plusp (length (trim src))) (safe-url-p (trim src)))
          (format nil "<img src=\"~A\" alt=\"~A\"~@[ width=\"~A\"~]~
                       ~@[ height=\"~A\"~]~@[ style=\"~A\"~]>"
                  (escape-html (trim src))
                  (escape-html alt)
                  (and width (dimension-p width) width)
                  (and height (dimension-p height) height)
                  (cond ((member align '("left" "right") :test #'equal)
                         (format nil "float: ~A" align))
                        ((member align '("middle" "absmiddle")
                                 :test #'equal)
                         "vertical-align: middle")))
          (escape-html alt)))))

(defun html-block-start-p (line)
  "True when LINE starts a block of the HTML that is passed on: it begins
with the tag img, p, div or center."
  (let ((text (trim line)))
    (and (> (length text) 1)
         (char= (char text 0) #\<)
         (let* ((end (or (position-if-not #'alpha-char-p text :start 1)
                         (length text)))
                (name (string-downcase (subseq text 1 end))))
           (and (member name '("img" "p" "div" "center") :test #'string=)
                (or (= end (length text))
                    (member (char text end) '(#\Space #\Tab #\/ #\>))))))))

(defun render-html-block (text)
  "Return the HTML for the lines of TEXT, a block that starts with a tag
that is passed on. The tags img, p, div and center are kept, with the
attributes that place them, and the rest, tags and text, is shown as
text."
  (with-output-to-string (out)
    (let ((open '())
          (index 0)
          (size (length text)))
      (flet ((words (from to)
               (let ((words (string-trim '(#\Space #\Tab #\Newline #\Return)
                                         (subseq text from to))))
                 (when (plusp (length words))
                   (write-string (escape-html words) out)
                   (write-char #\Space out)))))
        (loop
          :while (< index size)
          :do
             (let ((tag (position #\< text :start index)))
               (words index (or tag size))
               (unless tag
                 (return))
               (multiple-value-bind (name closing attributes after)
                   (parse-tag text tag)
                 (let ((kind (cond ((null name) nil)
                                   ((string= name "center") "div")
                                   ((member name '("p" "div")
                                            :test #'string=)
                                    name)
                                   (t nil))))
                   (cond
                     ((and name (string= name "img") (not closing))
                      (write-string (image-tag attributes) out)
                      (setf index after))
                     ((and kind closing)
                      (when (member kind open :test #'string=)
                        (loop :for top := (pop open)
                              :do (format out "</~A>" top)
                              :until (string= top kind)))
                      (setf index after))
                     ((and kind (not closing))
                      (let ((align (string-downcase
                                    (or (cdr (assoc "align" attributes
                                                    :test #'string=))
                                        (and (string= name "center")
                                             "center")
                                        ""))))
                        (format out "<~A~@[ style=\"text-align: ~A\"~]>"
                                kind
                                (and (member align '("left" "center" "right"
                                                     "justify")
                                             :test #'string=)
                                     align)))
                      (push kind open)
                      (setf index after))
                     (t (write-string "&lt;" out)
                        (setf index (1+ tag))))))))
        (dolist (kind open)
          (format out "</~A>" kind))))))


;;; Inline

(defun safe-url-p (url)
  "True when URL is one that a link may go to: a relative one, an anchor,
or one whose scheme is http, https, mailto or file."
  (let ((colon (position #\: url))
        (slash (position-if (lambda (char) (find char "/?#")) url)))
    (or (null colon)
        (and slash (< slash colon))
        (member (string-downcase (subseq url 0 colon))
                '("http" "https" "mailto" "file") :test #'string=))))

(defun punctuation-p (char)
  "True when CHAR is ASCII punctuation, which a backslash may escape."
  (and (graphic-char-p char) (< (char-code char) 128)
       (not (alphanumericp char)) (char/= char #\Space)))

(defun matching-bracket (text start)
  "Return the place of the ] that closes the [ at START in TEXT, counting
the brackets in between, or NIL when there is none."
  (let ((depth 0))
    (loop :for index :from start :below (length text)
          :for char := (char text index)
          :do (cond ((and (char= char #\\) (< (1+ index) (length text)))
                     (incf index))
                    ((char= char #\[) (incf depth))
                    ((char= char #\])
                     (decf depth)
                     (when (zerop depth)
                       (return index)))))))

(defun link-target (text start)
  "Read (url \"title\") at START in TEXT, where the ( is. Return the url,
the title or NIL, and the place after the ), or NIL when it is no target."
  (when (and (< start (length text)) (char= (char text start) #\())
    (let* ((close (position #\) text :start start))
           (inside (and close (subseq text (1+ start) close)))
           (inside (and inside (trim inside))))
      (when close
        (let* ((space (position-if (lambda (char)
                                     (member char '(#\Space #\Tab)))
                                   inside))
               (url (if space (subseq inside 0 space) inside))
               (rest (and space (trim (subseq inside space))))
               (title (and rest
                           (> (length rest) 1)
                           (find (char rest 0) "\"'")
                           (subseq rest 1 (1- (length rest))))))
          (when (and (> (length url) 1)
                     (char= (char url 0) #\<)
                     (char= (char url (1- (length url))) #\>))
            (setf url (subseq url 1 (1- (length url)))))
          (values url title (1+ close)))))))

(defun closing-delimiter (text delimiter start)
  "Return the place of the first DELIMITER after START in TEXT that is
not preceded by white space, or NIL."
  (loop :for found := (search delimiter text :start2 start)
          :then (search delimiter text :start2 (1+ found))
        :while found
        :when (and (> found start)
                   (not (member (char text (1- found))
                                '(#\Space #\Tab #\Newline))))
          :return found))

(defun word-char-p (text index)
  "True when the character at INDEX in TEXT is a letter or a digit."
  (and (<= 0 index) (< index (length text))
       (alphanumericp (char text index))))

(defun render-inline (text)
  "Return the HTML of TEXT, the content of a paragraph or of a cell."
  (with-output-to-string (out)
    (let ((index 0)
          (size (length text)))
      (flet ((emit (string) (write-string string out))
             (peek (offset)
               (let ((place (+ index offset)))
                 (and (< place size) (char text place)))))
        (loop
          :while (< index size)
          :do
             (let ((char (char text index)))
               (cond
                 ;; A backslash before punctuation, or at the end of a line.
                 ((and (char= char #\\) (peek 1) (punctuation-p (peek 1)))
                  (emit (escape-html (string (peek 1))))
                  (incf index 2))
                 ((and (char= char #\\) (eql (peek 1) #\Newline))
                  (emit "<br>")
                  (incf index 2))
                 ;; A hard break: two spaces before the line end.
                 ((and (char= char #\Space) (eql (peek 1) #\Space)
                       (let ((end (position-if-not
                                   (lambda (c) (char= c #\Space))
                                   text :start index)))
                         (and end (char= (char text end) #\Newline)
                              (setf index end))))
                  (emit "<br>"))
                 ;; Code.
                 ((char= char #\`)
                  (let* ((run (or (position #\` text :start index
                                                     :test-not #'char=)
                                  size))
                         (ticks (make-string (- run index)
                                             :initial-element #\`))
                         (close (search ticks text :start2 run)))
                    (if close
                        (let ((code (substitute #\Space #\Newline
                                                (subseq text run close))))
                          (when (and (> (length code) 2)
                                     (char= (char code 0) #\Space)
                                     (char= (char code (1- (length code)))
                                            #\Space))
                            (setf code (subseq code 1
                                               (1- (length code)))))
                          (emit "<code>")
                          (emit (escape-html code))
                          (emit "</code>")
                          (setf index (+ close (length ticks))))
                        (progn (emit ticks)
                               (setf index run)))))
                 ;; An image or a link.
                 ((or (char= char #\[)
                      (and (char= char #\!) (eql (peek 1) #\[)))
                  (let* ((image (char= char #\!))
                         (open (if image (1+ index) index))
                         (close (matching-bracket text open)))
                    (multiple-value-bind (url title after)
                        (and close (link-target text (1+ close)))
                      (cond
                        ((null url)
                         (emit (escape-html (string char)))
                         (incf index))
                        (image
                         (emit (format nil "<img src=\"~A\" alt=\"~A\"~@[ ~
                                            title=\"~A\"~]>"
                                       (if (safe-url-p url)
                                           (escape-html url)
                                           "")
                                       (escape-html
                                        (subseq text (1+ open) close))
                                       (and title (escape-html title))))
                         (setf index after))
                        (t
                         (emit (format nil "<a href=\"~A\"~@[ title=\"~A\"~]>"
                                       (if (safe-url-p url)
                                           (escape-html url)
                                           "#")
                                       (and title (escape-html title))))
                         (emit (render-inline
                                (subseq text (1+ open) close)))
                         (emit "</a>")
                         (setf index after))))))
                 ;; An autolink.
                 ((and (char= char #\<)
                       (let ((close (position #\> text :start index)))
                         (and close
                              (let ((inside (subseq text (1+ index) close)))
                                (and (find #\: inside)
                                     (not (find #\Space inside))
                                     (safe-url-p inside)
                                     (progn
                                       (emit
                                        (format nil "<a href=\"~A\">~A</a>"
                                                (escape-html inside)
                                                (escape-html inside)))
                                       (setf index (1+ close))
                                       t)))))))
                 ;; Strong, emphasis and strike.
                 ((and (member char '(#\* #\_ #\~))
                       (eql (peek 1) char)
                       (peek 2) (not (member (peek 2) '(#\Space #\Tab
                                                        #\Newline)))
                       (let* ((delimiter (make-string 2 :initial-element
                                                      char))
                              (close (closing-delimiter
                                      text delimiter (+ index 2))))
                         (and close
                              (not (and (char= char #\_)
                                        (word-char-p text (1- index))))
                              (progn
                                (let ((tag (if (char= char #\~)
                                               "del"
                                               "strong")))
                                  (emit (format nil "<~A>" tag))
                                  (emit (render-inline
                                         (subseq text (+ index 2) close)))
                                  (emit (format nil "</~A>" tag)))
                                (setf index (+ close 2))
                                t)))))
                 ((and (member char '(#\* #\_))
                       (peek 1) (not (member (peek 1) '(#\Space #\Tab
                                                        #\Newline)))
                       (let ((close (closing-delimiter
                                     text (string char) (1+ index))))
                         (and close
                              (not (and (char= char #\_)
                                        (or (word-char-p text (1- index))
                                            (word-char-p text
                                                         (1+ close)))))
                              (progn
                                (emit "<em>")
                                (emit (render-inline
                                       (subseq text (1+ index) close)))
                                (emit "</em>")
                                (setf index (1+ close))
                                t)))))
                 (t
                  (emit (escape-html (string char)))
                  (incf index)))))))))


;;; Blocks

(defun fence-start (line)
  "If LINE opens a fenced block of code, return the fence character, the
number of them and the text after them, the info string. Otherwise NIL."
  (let* ((text (drop-indent line (min 3 (indent-of line))))
         (char (and (plusp (length text)) (char text 0))))
    (when (and char (member char '(#\` #\~)))
      (let ((count (or (position char text :test-not #'char=)
                       (length text))))
        (when (and (>= count 3)
                   (not (and (char= char #\`)
                             (find #\` text :start count))))
          (values char count (trim (subseq text count))))))))

(defun fence-end-p (line char count)
  "True when LINE closes a fence of COUNT times CHAR."
  (let* ((text (trim line))
         (run (or (position char text :test-not #'char=) (length text))))
    (and (>= run count) (= run (length text)))))

(defun heading-level (line)
  "If LINE is a heading with # marks, return its level and its text."
  (let* ((text (drop-indent line (min 3 (indent-of line))))
         (level (or (position #\# text :test-not #'char=) (length text))))
    (when (and (<= 1 level 6)
               (or (= level (length text))
                   (member (char text level) '(#\Space #\Tab))))
      (let* ((content (trim (subseq text level)))
             (end (length content)))
        ;; A closing run of # is not part of the heading.
        (let ((marks (position #\# content :from-end t
                                           :test-not #'char=)))
          (cond ((null marks)
                 (when (and (plusp end) (every (lambda (c) (char= c #\#))
                                               content))
                   (setf content "")))
                ((and (< marks (1- end))
                      (char= (char content marks) #\Space))
                 (setf content (trim (subseq content 0 marks))))))
        (values level content)))))

(defun rule-p (line)
  "True when LINE is a horizontal rule: three or more of -, * or _, and
nothing else but spaces."
  (let ((text (remove #\Space (trim line))))
    (and (>= (length text) 3)
         (member (char text 0) '(#\- #\* #\_))
         (every (lambda (char) (char= char (char text 0))) text))))

(defun setext-level (line)
  "If LINE underlines a heading, return 1 for === and 2 for ---."
  (let ((text (trim line)))
    (and (plusp (length text))
         (cond ((every (lambda (char) (char= char #\=)) text) 1)
               ((every (lambda (char) (char= char #\-)) text) 2)))))

(defun quote-line-p (line)
  "True when LINE starts a quote, with a > after up to three spaces."
  (and (< (indent-of line) 4)
       (plusp (length (trim line)))
       (char= (char (trim line) 0) #\>)))

(defun unquote (line)
  "Return LINE without its > and the space after it."
  (let* ((text (trim line))
         (rest (subseq text 1)))
    (if (and (plusp (length rest)) (char= (char rest 0) #\Space))
        (subseq rest 1)
        rest)))

(defun list-marker (line)
  "If LINE starts a list item, return the kind, :BULLET or :ORDERED, the
number for an ordered one, the column where the text of the item starts
and the text on that line. Otherwise NIL."
  (let* ((indent (indent-of line))
         (text (subseq line (or (position-if-not
                                 (lambda (c) (member c '(#\Space #\Tab)))
                                 line)
                                (length line)))))
    (when (and (< indent 4) (plusp (length text)))
      (let* ((digits (or (position-if-not #'digit-char-p text)
                         (length text)))
             (bullet (find (char text 0) "-*+"))
             (ordered (and (<= 1 digits 9)
                           (< digits (length text))
                           (find (char text digits) ".)")))
             (width (cond (bullet 1) (ordered (1+ digits)))))
        (when (and width
                   (or (= (length text) width)
                       (member (char text width) '(#\Space #\Tab))))
          (let* ((after (subseq text width))
                 (spaces (or (position-if-not
                              (lambda (c) (char= c #\Space)) after)
                             (length after)))
                 (spaces (if (or (> spaces 4) (= spaces (length after)))
                             1
                             spaces)))
            (values (if bullet :bullet :ordered)
                    (and ordered (parse-integer text :end digits))
                    (+ indent width spaces)
                    (subseq after (min spaces (length after))))))))))

(defun table-cells (line)
  "Return the cells of LINE, a row of a table, as a list of text, split at
the | that a backslash does not guard."
  (let* ((text (trim line))
         (text (if (and (plusp (length text)) (char= (char text 0) #\|))
                   (subseq text 1)
                   text))
         (text (if (and (plusp (length text))
                        (char= (char text (1- (length text))) #\|)
                        (not (and (> (length text) 1)
                                  (char= (char text (- (length text) 2))
                                         #\\))))
                   (subseq text 0 (1- (length text)))
                   text))
         (cells '())
         (start 0))
    (loop :for index :from 0 :below (length text)
          :do (cond ((and (char= (char text index) #\\)
                          (< (1+ index) (length text)))
                     (incf index))
                    ((char= (char text index) #\|)
                     (push (trim (subseq text start index)) cells)
                     (setf start (1+ index)))))
    (push (trim (subseq text start)) cells)
    (mapcar (lambda (cell)
              (let ((at (search "\\|" cell)))
                (if at
                    (concatenate 'string (subseq cell 0 at) "|"
                                 (subseq cell (+ at 2)))
                    cell)))
            (nreverse cells))))

(defun table-alignments (line)
  "If LINE is the row under the head of a table, as |---|:-:|, return the
alignment of each column, :LEFT, :CENTER, :RIGHT or NIL. Otherwise :NONE."
  (let ((cells (table-cells line)))
    (if (and (plusp (length line))
             (find #\| line)
             (every (lambda (cell)
                      (and (plusp (length cell))
                           (every (lambda (c) (find c ":-")) cell)
                           (find #\- cell)))
                    cells))
        (mapcar (lambda (cell)
                  (let ((left (char= (char cell 0) #\:))
                        (right (char= (char cell (1- (length cell)))
                                      #\:)))
                    (cond ((and left right) :center)
                          (right :right)
                          (left :left))))
                cells)
        :none)))

(defun render-table (head alignments rows out)
  "Write the table with the cells HEAD, the ALIGNMENTS and the ROWS."
  (flet ((cell (tag text alignment)
           (format out "<~A~@[ style=\"text-align: ~(~A~)\"~]>~A</~A>"
                   tag alignment (render-inline text) tag)))
    (format out "<table>~%<thead><tr>")
    (loop :for text :in head
          :for column :from 0
          :do (cell "th" text (nth column alignments)))
    (format out "</tr></thead>~%<tbody>~%")
    (dolist (row rows)
      (format out "<tr>")
      (loop :for column :from 0 :below (length head)
            :do (cell "td" (or (nth column row) "")
                      (nth column alignments)))
      (format out "</tr>~%"))
    (format out "</tbody>~%</table>~%")))

(defun starts-block-p (line)
  "True when LINE starts something that is not a paragraph, so that it
ends one."
  (or (fence-start line)
      (heading-level line)
      (rule-p line)
      (quote-line-p line)
      (multiple-value-bind (kind number) (list-marker line)
        (and kind (or (eq kind :bullet) (eql number 1))
             (plusp (length (trim line)))))))

(defun collect-item (lines marker-column)
  "Take the lines of the list item whose text starts at MARKER-COLUMN from
the front of LINES. Return the lines of the item, without the indent of
the item, whether a blank line is in it, and the lines that are left."
  (let ((item '())
        (loose nil)
        (previous-blank nil))
    (loop
      (when (null lines)
        (return))
      (let ((line (first lines)))
        (cond ((blank-p line)
               (let ((next (find-if-not #'blank-p (rest lines))))
                 (if (and next (>= (indent-of next) marker-column))
                     (progn (push "" item)
                            (setf previous-blank t)
                            (pop lines))
                     (return))))
              ((>= (indent-of line) marker-column)
               (when previous-blank
                 (setf loose t))
               (push (drop-indent line marker-column) item)
               (setf previous-blank nil)
               (pop lines))
              ;; A line that goes on with the paragraph, without indent.
              ((and (not previous-blank)
                    item
                    (not (starts-block-p line))
                    (not (list-marker line)))
               (push (trim line) item)
               (pop lines))
              (t (return)))))
    (values (nreverse item) loose lines)))

(defun render-list (lines out)
  "Write the list that starts at the front of LINES, and return the lines
that are left."
  (multiple-value-bind (kind number column text) (list-marker (first lines))
    (declare (ignore column text))
    (let ((items '())
          (loose nil)
          (start number))
      (loop
        (multiple-value-bind (this-kind this-number column text)
            (and lines (list-marker (first lines)))
          (declare (ignore this-number))
          (unless (and this-kind (eq this-kind kind))
            (return))
          (multiple-value-bind (item item-loose rest)
              (collect-item (rest lines) column)
            (push (cons text item) items)
            (when item-loose
              (setf loose t))
            (setf lines rest)
            ;; A blank line between two items makes the list loose.
            (when (and lines (blank-p (first lines)))
              (let ((next (find-if-not #'blank-p lines)))
                (if (and next
                         (eq kind (list-marker next))
                         (< (indent-of next) 4))
                    (progn (setf loose t)
                           (loop :while (and lines (blank-p (first lines)))
                                 :do (pop lines)))
                    (return)))))))
      (setf items (nreverse items))
      (format out "<~A~@[ start=\"~D\"~]>~%"
              (if (eq kind :bullet) "ul" "ol")
              (and (eq kind :ordered) start (/= start 1) start))
      (dolist (item items)
        (render-item (car item) (cdr item) loose out))
      (format out "</~A>~%" (if (eq kind :bullet) "ul" "ol"))
      lines)))

(defun render-item (first-line more-lines loose out)
  "Write the list item that FIRST-LINE and MORE-LINES make. A task, [ ] or
[x] at its start, gets a check box. A tight item shows its text without a
paragraph around it."
  (let* ((task (and (>= (length first-line) 3)
                    (char= (char first-line 0) #\[)
                    (find (char first-line 1) " xX")
                    (char= (char first-line 2) #\])
                    (or (= (length first-line) 3)
                        (char= (char first-line 3) #\Space))
                    (if (char= (char first-line 1) #\Space)
                        :open
                        :done)))
         (first-line (if task
                         (trim (subseq first-line 3))
                         first-line))
         (body (render-blocks (cons first-line more-lines) (not loose))))
    (format out "<li~A>~A~A</li>~%"
            (if task " class=\"task\"" "")
            (case task
              (:open "<input type=\"checkbox\" disabled> ")
              (:done "<input type=\"checkbox\" disabled checked> ")
              (t ""))
            (string-right-trim '(#\Newline) body))))

(defun paragraph-text (lines)
  "Return the text of a paragraph from LINES, which are in reverse order:
each without the white space at its start, and the last without the one
at its end, so that two spaces before a line end still make a break."
  (let ((lines (mapcar (lambda (line)
                         (string-left-trim '(#\Space #\Tab) line))
                       (reverse lines))))
    (setf (car (last lines)) (trim (car (last lines))))
    (format nil "~{~A~^~%~}" lines)))

(defun render-blocks (lines &optional tight)
  "Return the HTML of the blocks that LINES make. When TIGHT, a paragraph
is written without the <p> around it, as in a tight list."
  (with-output-to-string (out)
    (let ((paragraph '()))
      (flet ((flush ()
               (when paragraph
                 (let ((text (render-inline (paragraph-text paragraph))))
                   (if tight
                       (format out "~A~%" text)
                       (format out "<p>~A</p>~%" text)))
                 (setf paragraph '()))))
        (loop
          :while lines
          :do
             (let ((line (pop lines)))
               (cond
                 ((blank-p line) (flush))
                 ;; Raw HTML for a picture, to the next blank line.
                 ((and (null paragraph) (html-block-start-p line))
                  (let ((body (list line)))
                    (loop :while (and lines (not (blank-p (first lines))))
                          :do (push (pop lines) body))
                    (format out "~A~%"
                            (render-html-block
                             (format nil "~{~A~^~%~}" (nreverse body))))))
                 ;; Fenced code.
                 ((fence-start line)
                  (flush)
                  (multiple-value-bind (char count info) (fence-start line)
                    (let ((body '())
                          (language (let ((word (subseq info 0
                                                        (position #\Space
                                                                  info))))
                                      (and (plusp (length word)) word))))
                      (loop :while (and lines
                                        (not (fence-end-p (first lines)
                                                          char count)))
                            :do (push (pop lines) body))
                      (when lines
                        (pop lines))
                      (format out "<pre><code~@[ class=\"language-~A\"~]>~
                                   ~{~A~%~}</code></pre>~%"
                              (and language (escape-html language))
                              (mapcar #'escape-html (nreverse body))))))
                 ;; Indented code, when no paragraph is open.
                 ((and (null paragraph) (>= (indent-of line) 4))
                  (let ((body (list (drop-indent line 4))))
                    (loop :while (and lines
                                      (or (blank-p (first lines))
                                          (>= (indent-of (first lines)) 4)))
                          :do (push (drop-indent (pop lines) 4) body))
                    (loop :while (and body (blank-p (first body)))
                          :do (pop body))
                    (format out "<pre><code>~{~A~%~}</code></pre>~%"
                            (mapcar #'escape-html (reverse body)))))
                 ((heading-level line)
                  (flush)
                  (multiple-value-bind (level text) (heading-level line)
                    (format out "<h~D>~A</h~D>~%" level
                            (render-inline text) level)))
                 ;; A line of = or - under a paragraph makes a heading.
                 ((and paragraph (setext-level line))
                  (let ((level (setext-level line))
                        (text (paragraph-text paragraph)))
                    (setf paragraph '())
                    (format out "<h~D>~A</h~D>~%" level
                            (render-inline text) level)))
                 ((rule-p line)
                  (flush)
                  (format out "<hr>~%"))
                 ((quote-line-p line)
                  (flush)
                  (let ((body (list (unquote line))))
                    (loop :while (and lines
                                      (not (blank-p (first lines)))
                                      (or (quote-line-p (first lines))
                                          (not (starts-block-p
                                                (first lines)))))
                          :do (let ((next (pop lines)))
                                (push (if (quote-line-p next)
                                          (unquote next)
                                          next)
                                      body)))
                    (format out "<blockquote>~%~A</blockquote>~%"
                            (render-blocks (nreverse body)))))
                 ((and (list-marker line)
                       (or (null paragraph)
                           (not (eq (list-marker line) :ordered))
                           (eql (nth-value 1 (list-marker line)) 1)))
                  (flush)
                  (push line lines)
                  (setf lines (render-list lines out)))
                 ;; A table: a row, and under it the row of dashes.
                 ((and (find #\| line)
                       lines
                       (listp (table-alignments (first lines)))
                       (= (length (table-cells line))
                          (length (table-alignments (first lines)))))
                  (flush)
                  (let ((alignments (table-alignments (pop lines)))
                        (rows '()))
                    (loop :while (and lines
                                      (not (blank-p (first lines)))
                                      (find #\| (first lines)))
                          :do (push (table-cells (pop lines)) rows))
                    (render-table (table-cells line) alignments
                                  (nreverse rows) out)))
                 (t (push line paragraph)))))
        (flush)))))

(defun markdown-html (text)
  "Return the HTML of the body for the Markdown TEXT."
  (render-blocks (split-lines text)))

(defparameter *style*
  "body { margin: 0; padding: 16px 32px 48px 32px; background: ~A;
  color: ~A; font-family: sans-serif; font-size: 15px;
  line-height: 1.6; max-width: 52em; }
h1, h2, h3, h4, h5, h6 { line-height: 1.25; margin: 1.4em 0 0.5em 0; }
h1 { font-size: 1.9em; border-bottom: 1px solid ~A; padding-bottom: .2em; }
h2 { font-size: 1.5em; border-bottom: 1px solid ~A; padding-bottom: .2em; }
h3 { font-size: 1.25em; }
a { color: ~A; }
code { font-family: monospace; background: ~A; padding: .1em .35em;
  border-radius: 4px; font-size: 0.92em; }
pre { background: ~A; padding: 12px 16px; border-radius: 6px;
  overflow-x: auto; }
pre code { background: none; padding: 0; }
blockquote { margin: 1em 0; padding: 0 1em; color: ~A;
  border-left: 4px solid ~A; }
table { border-collapse: collapse; margin: 1em 0; }
th, td { border: 1px solid ~A; padding: 6px 12px; }
th { background: ~A; }
hr { border: none; border-top: 1px solid ~A; margin: 1.5em 0; }
img { max-width: 100%; }
li.task { list-style: none; margin-left: -1.4em; }
li > p { margin: 0.3em 0; }
@media print {
  body { background: #fff; color: #000; margin: 0; max-width: none; }
  a { color: #0645ad; }
  code, pre, th { background: #f2f2f2; }
  h1, h2, th, td, hr { border-color: #cccccc; }
  blockquote { color: #555555; border-color: #cccccc; }
  pre, blockquote, table, img { break-inside: avoid; }
}
"
  "The style of a page, as a format control for the colors: the
background, the text, the lines under headings twice, the links, the code
twice, the quotes twice, the lines of a table, the head of a table and
the rules.")

(defun html-document (body &key (background "#1f1f1f")
                             (foreground "#d8dee9")
                             (line "#3b4252") (link "#88c0d0")
                             (code "#262626") (quote "#9aa5b8"))
  "Return a whole page of HTML for BODY, which is HTML that is already
made, in the colors given: the BACKGROUND and FOREGROUND of the page, the
LINE of the rules and borders, the LINK, the background of CODE and the
color of a QUOTE."
  (format nil "<!DOCTYPE html>
<html><head><meta charset=\"utf-8\">
<meta http-equiv=\"Content-Security-Policy\" ~
content=\"default-src 'none'; img-src file: http: https: data:; ~
style-src 'unsafe-inline'\">
<style>~A</style></head>
<body>~%~A</body></html>~%"
          (format nil *style* background foreground line line link code
                  code quote line line code line)
          body))

(defun markdown-document (text &rest colors)
  "Return a whole page of HTML for the Markdown TEXT, in the colors that
HTML-DOCUMENT takes as keywords."
  (apply #'html-document (markdown-html text) colors))
