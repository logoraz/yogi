(defpackage :yogi/core/regex
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:not-text-file
                #:read-text-file
                #:write-text-file)
  (:import-from :yogi/core/files
                #:entry-kind
                #:entry-link-p
                #:entry-name
                #:entry-path
                #:entry-size
                #:list-directory
                #:unreadable-directory)
  (:export #:regex-error
           #:compile-regex
           #:regex-scan
           #:regex-groups
           #:expand-replacement
           #:glob-regex
           #:make-matcher
           #:matcher-regex-p
           #:line-ranges
           #:line-hit
           #:line-hit-number
           #:line-hit-text
           #:line-hit-ranges
           #:file-hit
           #:file-hit-path
           #:file-hit-name
           #:file-hit-lines
           #:file-hit-count
           #:parse-globs
           #:glob-matches-p
           #:search-content
           #:replace-in-text
           #:replace-in-file)
  (:documentation "Matching text: a small regex engine, and search and replace
in files.

A small regular expression matcher, with no libraries.

It reads the usual syntax: characters, a dot, sets like [a-z] and [^0-9],
the classes \\d \\w \\s and their capitals, the anchors ^ and $, the word
edges \\b and \\B, groups (...) and (?:...), alternatives with |, the
repeats * + ? {n} {n,} {n,m} with a ? after for the lazy kind, and
back references like \\1. It matches within one line, so ^ and $ are the
ends of the string. COMPILE-REGEX reads a pattern, and REGEX-SCAN finds
it in a string. GLOB-REGEX says a file glob as a pattern.

Search for text in files, with no GTK in sight, as
the Search view of VS Code does.

MAKE-MATCHER says what to look for: a text, or a regular expression, with
the case mattering or not, and as a whole word or not. SEARCH-CONTENT
looks through the text files under a directory, in the order a file
manager lists them, and hands over for each file the lines with a match,
as it goes. The files that match the globs to exclude, and those that
the globs to include do not, are left out, and so are files that are not
UTF-8 text, too large files, and the directories of version control.
REPLACE-IN-TEXT and REPLACE-IN-FILE put something else where the matches
are. A match is within a line."))

(in-package :yogi/core/regex)

;;; Regex

(define-condition regex-error (error)
  ((message :initarg :message :reader regex-error-message))
  (:report (lambda (condition stream)
             (write-string (regex-error-message condition) stream)))
  (:documentation "A pattern could not be read."))

(defstruct (regex (:copier nil))
  "A pattern that was read. NODE is its tree, GROUPS the number of
groups in it, and CASE-INSENSITIVE-P whether the case of letters is
ignored."
  (node nil :read-only t)
  (groups 0 :type fixnum :read-only t)
  (case-insensitive-p nil :read-only t))

;;; Reading a pattern

(defvar *pattern* "" "The pattern that is being read.")
(defvar *position* 0 "Where in *PATTERN* the reading is.")
(defvar *group-count* 0 "How many groups were opened so far.")

(defun fail (control &rest arguments)
  "Signal a REGEX-ERROR with the message that CONTROL says."
  (error 'regex-error :message (apply #'format nil control arguments)))

(defun peek-char* ()
  "Return the character the reading is at, or NIL at the end."
  (and (< *position* (length *pattern*))
       (char *pattern* *position*)))

(defun next-char ()
  "Return the character the reading is at, and move past it."
  (prog1 (peek-char*)
    (incf *position*)))

(defun class-node (char)
  "Return the set that the escape of CHAR stands for, as \\d does, or
NIL when CHAR is no class."
  (case char
    (#\d '(:set nil (:digit)))
    (#\D '(:set t (:digit)))
    (#\w '(:set nil (:word)))
    (#\W '(:set t (:word)))
    (#\s '(:set nil (:space)))
    (#\S '(:set t (:space)))))

(defun escape-char (char)
  "Return the character that the escape of CHAR means, as \\t is a
tab."
  (case char
    (#\n #\Newline)
    (#\t #\Tab)
    (#\r #\Return)
    (#\f #\Page)
    (t char)))

(defun parse-set ()
  "Read a set, after its opening bracket, up to its closing one."
  (let ((negated nil)
        (items '()))
    (when (eql (peek-char*) #\^)
      (next-char)
      (setf negated t))
    (loop :for first := t :then nil
          :for char := (next-char)
          :do (cond
                ((null char) (fail "Missing ] in the pattern"))
                ((and (char= char #\]) (not first)) (return))
                (t
                 (let ((low (if (char= char #\\)
                                (let ((escaped (next-char)))
                                  (unless escaped
                                    (fail "Trailing backslash"))
                                  (or (let ((class (class-node escaped)))
                                        (and class
                                             (not (second class))
                                             (first (third class))))
                                      (escape-char escaped)))
                                char)))
                   (if (and (characterp low)
                            (eql (peek-char*) #\-)
                            (< (1+ *position*) (length *pattern*))
                            (char/= (char *pattern* (1+ *position*))
                                    #\]))
                       (progn
                         (next-char)
                         (let ((high (next-char)))
                           (unless high (fail "Missing ] in the pattern"))
                           (when (char= high #\\)
                             (setf high (escape-char (next-char))))
                           (when (char< high low)
                             (fail "Range out of order in the pattern"))
                           (push (cons low high) items)))
                       (push low items))))))
    (list :set negated items)))

(defun parse-number ()
  "Read a number of digits, and return it, or NIL when there is none."
  (let ((start *position*))
    (loop :while (and (peek-char*) (digit-char-p (peek-char*)))
          :do (next-char))
    (and (> *position* start)
         (parse-integer *pattern* :start start :end *position*))))

(defun parse-braces ()
  "Read the counts of a repeat in braces, after the opening one, and
return them as (MIN . MAX), MAX being NIL for no end, or NIL, with the
position put back, when what is there is no count."
  (let ((start *position*)
        (low (parse-number)))
    (cond
      ((null low) (setf *position* start) nil)
      ((eql (peek-char*) #\})
       (next-char)
       (cons low low))
      ((eql (peek-char*) #\,)
       (next-char)
       (let ((high (parse-number)))
         (cond ((eql (peek-char*) #\})
                (next-char)
                (cons low high))
               (t (setf *position* start) nil))))
      (t (setf *position* start) nil))))

(defun parse-atom ()
  "Read one thing that a repeat can follow, and return its node."
  (let ((char (next-char)))
    (case char
      (#\. '(:any))
      (#\^ '(:bol))
      (#\$ '(:eol))
      (#\[ (parse-set))
      (#\( (parse-group))
      (#\\
       (let ((escaped (next-char)))
         (cond ((null escaped) (fail "Trailing backslash"))
               ((class-node escaped))
               ((char= escaped #\b) '(:word-edge t))
               ((char= escaped #\B) '(:word-edge nil))
               ((digit-char-p escaped)
                (if (char= escaped #\0)
                    (list :char (code-char 0))
                    (list :backref (digit-char-p escaped))))
               (t (list :char (escape-char escaped))))))
      ((#\* #\+ #\?)
       (fail "Nothing to repeat before ~A" char))
      (t (list :char char)))))

(defun parse-group ()
  "Read a group, after its opening parenthesis."
  (let ((capture t)
        (number nil))
    (when (and (eql (peek-char*) #\?)
               (< (1+ *position*) (length *pattern*))
               (char= (char *pattern* (1+ *position*)) #\:))
      (next-char)
      (next-char)
      (setf capture nil))
    (when capture
      (setf number (incf *group-count*)))
    (let ((node (parse-alternatives)))
      (unless (eql (next-char) #\))
        (fail "Missing ) in the pattern"))
      (if capture
          (list :group number node)
          node))))

(defun parse-repeat (atom)
  "Read the repeat that follows ATOM, if there is one, and return the
node of both."
  (let ((char (peek-char*))
        (low nil)
        (high nil))
    (case char
      (#\* (next-char) (setf low 0))
      (#\+ (next-char) (setf low 1))
      (#\? (next-char) (setf low 0 high 1))
      (#\{ (next-char)
       (let ((counts (parse-braces)))
         (if counts
             (setf low (car counts)
                   high (cdr counts))
             (decf *position*)))))
    (cond
      ((null low) atom)
      (t
       (when (and high (< high low))
         (fail "Repeat out of order in the pattern"))
       (let ((greedy t))
         (when (eql (peek-char*) #\?)
           (next-char)
           (setf greedy nil))
         (list :repeat low high greedy atom))))))

(defun parse-sequence ()
  "Read things one after the other, up to a bar, a closing parenthesis
or the end, and return their node."
  (let ((items '()))
    (loop :for char := (peek-char*)
          :while (and char (char/= char #\|) (char/= char #\)))
          :do (push (parse-repeat (parse-atom)) items))
    (cons :seq (nreverse items))))

(defun parse-alternatives ()
  "Read alternatives, and return their node."
  (let ((branches (list (parse-sequence))))
    (loop :while (eql (peek-char*) #\|)
          :do (next-char)
              (push (parse-sequence) branches))
    (if (rest branches)
        (cons :alt (nreverse branches))
        (first branches))))

(defun compile-regex (pattern &key case-insensitive)
  "Read PATTERN, a string, and return the regex it makes, which
REGEX-SCAN looks for in strings. The case of letters is ignored when
CASE-INSENSITIVE is true. Signal REGEX-ERROR when PATTERN is wrong."
  (let ((*pattern* pattern)
        (*position* 0)
        (*group-count* 0))
    (let ((node (parse-alternatives)))
      (when (< *position* (length *pattern*))
        (fail "Unmatched ) in the pattern"))
      (let ((regex (make-regex :node node
                               :groups *group-count*
                               :case-insensitive-p case-insensitive)))
        (check-references node *group-count*)
        regex))))

(defun check-references (node count)
  "Signal REGEX-ERROR when the tree NODE holds a back reference to a
group past the COUNT of them."
  (when (consp node)
    (when (and (eq (first node) :backref) (> (second node) count))
      (fail "There is no group ~D in the pattern" (second node)))
    (when (listp (cdr node))
      (dolist (child (rest node))
        (check-references child count)))))


;;; Matching

(defvar *string* "" "The string that is being matched.")
(defvar *end* 0 "The length of *STRING*.")
(defvar *registers* #() "Where each group starts and ends.")
(defvar *ignore-case* nil "True when the case of letters is ignored.")

(declaim (type simple-string *string*)
         (type fixnum *end*)
         (type simple-vector *registers*))

(defun word-char-p (char)
  "True when CHAR is a letter, a digit or an underscore."
  (or (alphanumericp char) (char= char #\_)))

(defun space-char-p (char)
  "True when CHAR is a space, a tab or a line break."
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun item-match-p (item char)
  "True when the set item ITEM, a character, a range or a class, takes
CHAR."
  (cond ((characterp item) (char= item char))
        ((consp item) (char<= (car item) char (cdr item)))
        (t (ecase item
             (:digit (and (digit-char-p char) t))
             (:word (word-char-p char))
             (:space (and (space-char-p char) t))))))

(defun set-match-p (node char)
  "True when the set NODE takes CHAR."
  (destructuring-bind (negated items) (rest node)
    (let ((in (flet ((hit (c)
                       (some (lambda (item) (item-match-p item c))
                             items)))
                (or (hit char)
                    (and *ignore-case*
                         (or (hit (char-upcase char))
                             (hit (char-downcase char))))))))
      (if negated (not in) (and in t)))))

(defun same-char-p (a b)
  "True when the characters A and B are alike, ignoring case if the
match does."
  (if *ignore-case* (char-equal a b) (char= a b)))

(defun edge-p (index)
  "True when INDEX is between a character of a word and one that is not."
  (let ((before (and (> index 0) (word-char-p (char *string* (1- index)))))
        (after (and (< index *end*) (word-char-p (char *string* index)))))
    (not (eq (and before t) (and after t)))))

(defun match-node (node index next)
  "Match NODE at INDEX of the string, and call NEXT with the index after
it. Return what NEXT returns, or NIL when it does not match, in which
case every group is as it was."
  (ecase (first node)
    (:char (and (< index *end*)
                (same-char-p (char *string* index) (second node))
                (funcall next (1+ index))))
    (:any (and (< index *end*)
               (char/= (char *string* index) #\Newline)
               (funcall next (1+ index))))
    (:set (and (< index *end*)
               (set-match-p node (char *string* index))
               (funcall next (1+ index))))
    (:bol (and (zerop index) (funcall next index)))
    (:eol (and (= index *end*) (funcall next index)))
    (:word-edge (and (eq (and (edge-p index) t) (second node))
                     (funcall next index)))
    (:seq (match-sequence (rest node) index next))
    (:alt (dolist (branch (rest node) nil)
            (let ((result (match-node branch index next)))
              (when result (return result)))))
    (:group (match-group node index next))
    (:backref (match-backref (second node) index next))
    (:repeat (destructuring-bind (low high greedy body) (rest node)
               (match-repeat body low high greedy index 0 next)))))

(defun match-sequence (nodes index next)
  "Match the list of NODES one after the other from INDEX."
  (if (null nodes)
      (funcall next index)
      (match-node (first nodes) index
                  (lambda (after)
                    (match-sequence (rest nodes) after next)))))

(defun match-group (node index next)
  "Match the group NODE at INDEX, and note where it matched."
  (destructuring-bind (number body) (rest node)
    (let ((slot (* 2 number)))
      (match-node body index
                  (lambda (after)
                    (let ((old-start (svref *registers* slot))
                          (old-end (svref *registers* (1+ slot))))
                      (setf (svref *registers* slot) index
                            (svref *registers* (1+ slot)) after)
                      (or (funcall next after)
                          (progn
                            (setf (svref *registers* slot) old-start
                                  (svref *registers* (1+ slot)) old-end)
                            nil))))))))

(defun match-backref (number index next)
  "Match what group NUMBER matched, again, at INDEX."
  (let ((start (svref *registers* (* 2 number)))
        (end (svref *registers* (1+ (* 2 number)))))
    (and start
         (let ((length (- end start)))
           (and (<= (+ index length) *end*)
                (loop :for offset :below length
                      :always (same-char-p
                               (char *string* (+ start offset))
                               (char *string* (+ index offset))))
                (funcall next (+ index length)))))))

(defun match-repeat (body low high greedy index count next)
  "Match BODY from INDEX as many times as it can, between LOW and HIGH
times, HIGH being NIL for no end, the most first when GREEDY and the
fewest first when not. COUNT is how many times it matched so far."
  (flet ((more ()
           (and (or (null high) (< count high))
                (match-node body index
                            (lambda (after)
                              (and (or (> after index) (< count low))
                                   (match-repeat body low high greedy
                                                 after (1+ count)
                                                 next)))))))
    (flet ((stop ()
             (and (>= count low) (funcall next index))))
      (if greedy
          (or (more) (stop))
          (or (stop) (more))))))

(defun regex-scan (regex string &optional (start 0))
  "Look for REGEX in STRING from START on, and return where the first
match starts and ends, and a vector with the start and end of each
group, numbered from one, the spans of a group that took no part being
NIL. Return NIL when there is no match. A string so long that the match
runs out of stack counts as no match."
  (let* ((*string* (coerce string 'simple-string))
         (*end* (length *string*))
         (*ignore-case* (regex-case-insensitive-p regex))
         (groups (regex-groups regex))
         (*registers* (make-array (* 2 (1+ groups)) :initial-element nil))
         (node (regex-node regex)))
    (handler-case
        (loop :for index :from start :to *end*
              :do (fill *registers* nil)
                  (let ((end (match-node node index #'identity)))
                    (when end
                      (return (values index end
                                      (copy-seq *registers*))))))
      (storage-condition () nil))))


;;; Replacing

(defun expand-replacement (template string start end registers)
  "Return TEMPLATE with what it stands for put in: $0 or $& is what
matched, from START to END of STRING, $1 to $9 are the groups, as the
vector REGISTERS has their spans, $$ is a dollar, and \\n, \\t and \\\\
are a newline, a tab and a backslash."
  (with-output-to-string (out)
    (let ((index 0)
          (length (length template)))
      (loop :while (< index length)
            :do (let ((char (char template index)))
                  (cond
                    ((and (char= char #\$) (< (1+ index) length))
                     (let ((next (char template (1+ index))))
                       (cond
                         ((char= next #\$)
                          (write-char #\$ out)
                          (incf index 2))
                         ((char= next #\&)
                          (write-string string out :start start :end end)
                          (incf index 2))
                         ((digit-char-p next)
                          (let ((number (digit-char-p next)))
                            (if (zerop number)
                                (write-string string out
                                              :start start :end end)
                                (let ((from (and registers
                                                 (< (* 2 number)
                                                    (length registers))
                                                 (svref registers
                                                        (* 2 number))))
                                      (to (and registers
                                               (< (* 2 number)
                                                  (length registers))
                                               (svref registers
                                                      (1+ (* 2 number))))))
                                  (when from
                                    (write-string string out
                                                  :start from :end to)))))
                          (incf index 2))
                         (t (write-char char out)
                            (incf index)))))
                    ((and (char= char #\\) (< (1+ index) length))
                     (let ((next (char template (1+ index))))
                       (case next
                         (#\n (write-char #\Newline out))
                         (#\t (write-char #\Tab out))
                         (#\\ (write-char #\\ out))
                         (t (write-char char out)
                            (write-char next out))))
                     (incf index 2))
                    (t (write-char char out)
                       (incf index))))))))


;;; Globs

(defun glob-regex (glob)
  "Return the pattern, as a string, that the file glob GLOB says: * is
any run of characters but a slash, ** is any run, ? is one character
but a slash, and {a,b} is a choice. The pattern matches the whole
string."
  (with-output-to-string (out)
    (write-char #\^ out)
    (let ((index 0)
          (length (length glob))
          (depth 0))
      (loop :while (< index length)
            :do (let ((char (char glob index)))
                  (case char
                    (#\*
                     (if (and (< (1+ index) length)
                              (char= (char glob (1+ index)) #\*))
                         (progn (write-string ".*" out)
                                (incf index)
                                (when (and (< (1+ index) length)
                                           (char= (char glob (1+ index))
                                                  #\/))
                                  (incf index)))
                         (write-string "[^/]*" out)))
                    (#\? (write-string "[^/]" out))
                    (#\{ (incf depth) (write-string "(?:" out))
                    (#\} (if (plusp depth)
                             (progn (decf depth) (write-char #\) out))
                             (write-string "\\}" out)))
                    (#\, (if (plusp depth)
                             (write-char #\| out)
                             (write-string "," out)))
                    (t (when (find char "\\.^$+()[]|")
                         (write-char #\\ out))
                       (write-char char out)))
                  (incf index)))
      (loop :repeat depth :do (write-char #\) out)))
    (write-char #\$ out)))

;;; Grep

(defparameter *skipped-directories* '(".git" ".hg" ".svn" "node_modules")
  "The names of directories that a search does not go into.")

(defparameter *longest-line* 1000
  "The most characters of a line that are kept in a hit, and looked
through for a match.")

(defstruct (matcher (:copier nil) (:constructor %make-matcher))
  "What to look for. SCAN is a function of a string and where to start,
that returns where the first match from there starts and ends, and the
spans of its groups, or NIL. NEEDLE is a text that every line with a
match holds, or NIL when there is none to tell. REGEX-P is true when the
query was a regular expression."
  (scan nil :read-only t)
  (needle nil :read-only t)
  (ignore-case nil :read-only t)
  (regex-p nil :read-only t))

(defun whole-word-p (string start end)
  "True when the text of STRING from START to END has no word character
next to it on either side."
  (and (or (zerop start)
           (not (word-char-p (char string (1- start)))))
       (or (= end (length string))
           (not (word-char-p (char string end))))))

(defun make-matcher (query &key case-sensitive whole-word regex)
  "Return the matcher for QUERY, a string, or NIL when it is empty. A
REGEX query is a regular expression (see YOGI/CORE/REGEX, whose
REGEX-ERROR is signaled when it is wrong). The case of letters matters
only when CASE-SENSITIVE is true, and a match must be a whole word when
WHOLE-WORD is."
  (when (plusp (length query))
    (if regex
        (let ((regex-object
                (compile-regex (if whole-word
                                   (format nil "\\b(?:~A)\\b" query)
                                   query)
                               :case-insensitive (not case-sensitive))))
          (%make-matcher
           :scan (lambda (string start)
                   (regex-scan regex-object string start))
           :regex-p t))
        (let ((test (if case-sensitive #'char= #'char-equal)))
          (%make-matcher
           :needle query
           :ignore-case (not case-sensitive)
           :scan (lambda (string start)
                   (loop
                     (let ((found (search query string :start2 start
                                                       :test test)))
                       (unless found (return nil))
                       (let ((end (+ found (length query))))
                         (when (or (not whole-word)
                                   (whole-word-p string found end))
                           (return (values found end nil)))
                         (setf start (1+ found)))))))))))

(defun may-match-p (matcher text)
  "True unless it is certain that MATCHER finds nothing in TEXT, which a
text that lacks the needle makes sure of, without a look at each line."
  (let ((needle (matcher-needle matcher)))
    (or (null needle)
        (and (search needle text
                     :test (if (matcher-ignore-case matcher)
                               #'char-equal
                               #'char=))
             t))))

(defun line-ranges (matcher line)
  "Return the places MATCHER finds in LINE, as a list of (START . END),
from the first. A match with nothing in it is left out, and so is one
past the longest line that is looked through."
  (let ((ranges '())
        (start 0)
        (limit (min (length line) *longest-line*)))
    (loop
      (when (> start limit) (return))
      (multiple-value-bind (from to) (funcall (matcher-scan matcher)
                                              line start)
        (unless (and from (< from limit)) (return))
        (cond ((> to from)
               (push (cons from (min to limit)) ranges)
               (setf start to))
              (t (setf start (1+ from))))))
    (nreverse ranges)))


;;; Globs

(defstruct (glob (:copier nil))
  "A file glob that was read. COMPILED is the pattern it makes, and
SLASH-P tells whether it names a path, with a slash in it, or just a
name."
  (compiled nil :read-only t)
  (slash-p nil :read-only t))

(defun split-string (string separator)
  "Return the parts of STRING between the characters SEPARATOR."
  (loop :for start := 0 :then (1+ end)
        :for end := (position separator string :start start)
        :collect (subseq string start end)
        :while end))

(defun parse-globs (text)
  "Return the globs that TEXT, a list separated by commas as in the
fields of the Search view of VS Code, says. A glob with no slash is
about names, anywhere, and one with a slash is about the path from where
the search began. A beginning of ./ or a slash is left off, and an end
of a slash too."
  (loop :for part :in (split-string (or text "") #\,)
        :for glob := (string-right-trim
                      "/" (string-left-trim
                           "/" (let ((trimmed (string-trim " " part)))
                                 (if (and (> (length trimmed) 1)
                                          (string= trimmed "./" :end1 2))
                                     (subseq trimmed 2)
                                     trimmed))))
        :when (plusp (length glob))
          :collect (make-glob
                    :compiled (compile-regex (glob-regex glob))
                    :slash-p (and (find #\/ glob) t))))

(defun glob-matches-p (globs relative)
  "True when one of GLOBS matches RELATIVE, a path from where the search
began: a glob with a slash matches the path or a directory on the way
to it, and one without matches the name, or the name of a directory on
the way."
  (let ((parts (split-string relative #\/)))
    (some (lambda (glob)
            (if (glob-slash-p glob)
                (loop :for length :from 1 :to (length parts)
                      :thereis (regex-scan
                                (glob-compiled glob)
                                (format nil "~{~A~^/~}"
                                        (subseq parts 0 length))))
                (some (lambda (part) (regex-scan (glob-compiled glob) part))
                      parts)))
          globs)))


;;; Looking through files

(defstruct (line-hit (:copier nil))
  "A line with a match. NUMBER counts from one, TEXT is the line, as
far as it is kept, and RANGES are where in it the matches are, as a list
of (START . END)."
  (number 1 :type fixnum :read-only t)
  (text "" :type string :read-only t)
  (ranges '() :type list :read-only t))

(defstruct (file-hit (:copier nil))
  "A file with matches. PATH is its absolute name, NAME its path from
where the search began, LINES the lines with a match, and COUNT how many
matches there are in all."
  (path "" :type string :read-only t)
  (name "" :type string :read-only t)
  (lines '() :type list :read-only t)
  (count 0 :type fixnum :read-only t))

(defun text-lines (text)
  "Return a list of the lines of TEXT, with no line break at their
ends."
  (loop :for start := 0 :then (1+ end)
        :for end := (position #\Newline text :start start)
        :collect (let ((stop (or end (length text))))
                   (if (and (> stop start)
                            (char= (char text (1- stop)) #\Return))
                       (subseq text start (1- stop))
                       (subseq text start stop)))
        :while end))

(defun text-hits (matcher text)
  "Return the lines of TEXT that MATCHER finds something in, as
LINE-HITs, and how many matches there are in all."
  (let ((hits '())
        (count 0))
    (when (may-match-p matcher text)
      (loop :for line :in (text-lines text)
            :for number :from 1
            :do (let ((ranges (line-ranges matcher line)))
                  (when ranges
                    (incf count (length ranges))
                    (push (make-line-hit
                           :number number
                           :text (subseq line 0
                                         (min (length line)
                                              *longest-line*))
                           :ranges ranges)
                          hits)))))
    (values (nreverse hits) count)))

(defun relative-path (relative name)
  "Return NAME as it is under the directory RELATIVE, a path from where
the search began, which is empty at the start."
  (if (string= relative "")
      name
      (concatenate 'string relative "/" name)))

(defun search-content (root matcher &key include exclude cancelled-p
                                      on-batch (max-matches 20000)
                                      (max-size 2000000)
                                      (batch-size 20))
  "Look through the text files under the directory ROOT for MATCHER, and
call ON-BATCH with a list of FILE-HITs when BATCH-SIZE of them have
been found, or a tenth of a second has gone by, and at the end. A file
is left out when a glob in EXCLUDE matches it, or those in INCLUDE, if
there are any, do not, or it has more than MAX-SIZE bytes, or is not
UTF-8 text. The search stops when there are MAX-MATCHES matches, or when
CANCELLED-P, a function, returns true. Return the number of files
looked through, and true when it stopped at the most matches."
  (let ((batch '())
        (batch-start (get-internal-real-time))
        (looked 0)
        (total 0)
        (truncated nil))
    (labels ((stopped-p ()
               (or truncated (and cancelled-p (funcall cancelled-p))))
             (flush ()
               (when (and batch on-batch)
                 (funcall on-batch (nreverse batch)))
               (setf batch '()
                     batch-start (get-internal-real-time)))
             (visit (entry relative)
               (incf looked)
               (when (and (<= (entry-size entry) max-size)
                          (or (null include)
                              (glob-matches-p include relative)))
                 (let ((text (handler-case (read-text-file
                                            (entry-path entry))
                               (error () nil))))
                   (when text
                     (multiple-value-bind (lines count)
                         (text-hits matcher text)
                       (when lines
                         (incf total count)
                         (push (make-file-hit :path (entry-path entry)
                                              :name relative
                                              :lines lines
                                              :count count)
                               batch)
                         (when (>= total max-matches)
                           (setf truncated t))
                         (when (or (>= (length batch) batch-size)
                                   (> (- (get-internal-real-time)
                                         batch-start)
                                      (/ internal-time-units-per-second
                                         10)))
                           (flush))))))))
             (walk (directory relative)
               (dolist (entry (handler-case
                                  (list-directory directory
                                                  :show-hidden t)
                                (unreadable-directory () '())))
                 (when (stopped-p) (return))
                 (let ((path (relative-path relative (entry-name entry))))
                   (unless (and exclude (glob-matches-p exclude path))
                     (case (entry-kind entry)
                       (:directory
                        (unless (or (entry-link-p entry)
                                    (member (entry-name entry)
                                            *skipped-directories*
                                            :test #'string=))
                          (walk (entry-path entry) path)))
                       (:file (visit entry path))))))))
      (walk root "")
      (unless (and cancelled-p (funcall cancelled-p))
        (flush)))
    (values looked truncated)))


;;; Replacing

(defun replace-in-text (text matcher replacement &key only)
  "Return TEXT with the matches of MATCHER put in place by REPLACEMENT,
and how many there were. For a regular expression REPLACEMENT may hold
$1 and the like (see EXPAND-REPLACEMENT), and for a text it is taken as
it is. When ONLY is (LINE . START), just the match that begins at the
column START of the line number LINE, counted from one, is put in place.
The line breaks are kept as they are."
  (let ((count 0)
        (lines (loop :for start := 0 :then (1+ end)
                     :for end := (position #\Newline text :start start)
                     :collect (subseq text start end)
                     :while end)))
    (values
     (format nil "~{~A~^~%~}"
             (loop :for line :in lines
                   :for number :from 1
                   :collect
                   (let* ((cr (and (plusp (length line))
                                   (char= (char line (1- (length line)))
                                          #\Return)))
                          (body (if cr
                                    (subseq line 0 (1- (length line)))
                                    line)))
                     (if (or (null only) (= number (car only)))
                         (let ((new (replace-line body matcher
                                                  replacement
                                                  (and only (cdr only)))))
                           (incf count (cdr new))
                           (if cr
                               (concatenate 'string (car new)
                                            (string #\Return))
                               (car new)))
                         line))))
     count)))

(defun replace-line (line matcher replacement start-only)
  "Return LINE with the matches of MATCHER put in place by REPLACEMENT,
or, when START-ONLY is a column, only the one that begins there, and how
many were put in place, as a pair."
  (let ((out (make-string-output-stream))
        (count 0)
        (copied 0)
        (start 0))
    (loop
      (when (> start (length line)) (return))
      (multiple-value-bind (from to registers)
          (funcall (matcher-scan matcher) line start)
        (unless from (return))
        (cond
          ((= to from) (setf start (1+ from)))
          (t
           (setf start to)
           (when (or (null start-only) (= from start-only))
             (write-string line out :start copied :end from)
             (write-string (if (matcher-regex-p matcher)
                               (expand-replacement replacement line
                                                   from to registers)
                               replacement)
                           out)
             (setf copied to)
             (incf count))))))
    (write-string line out :start copied)
    (cons (get-output-stream-string out) count)))

(defun replace-in-file (path matcher replacement &key only)
  "Put REPLACEMENT in place of the matches of MATCHER in the file at
PATH, as REPLACE-IN-TEXT does, and write the file when there was any.
Return how many there were. Signal NOT-TEXT-FILE when the file is not
UTF-8 text."
  (multiple-value-bind (text count)
      (replace-in-text (read-text-file path) matcher replacement
                       :only only)
    (when (plusp count)
      (write-text-file path text))
    count))
