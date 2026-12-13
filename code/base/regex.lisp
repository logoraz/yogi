(defpackage :yogi/base/regex
  (:use :cl)
  (:export #:regex-error
           #:compile-regex
           #:regex-scan
           #:regex-groups
           #:expand-replacement
           #:glob-regex)
  (:documentation "A small regular expression matcher, with no libraries.

It reads the usual syntax: characters, a dot, sets like [a-z] and [^0-9],
the classes \\d \\w \\s and their capitals, the anchors ^ and $, the word
edges \\b and \\B, groups (...) and (?:...), alternatives with |, the
repeats * + ? {n} {n,} {n,m} with a ? after for the lazy kind, and
back references like \\1. It matches within one line, so ^ and $ are the
ends of the string. COMPILE-REGEX reads a pattern, and REGEX-SCAN finds
it in a string. GLOB-REGEX says a file glob as a pattern."))

(in-package :yogi/base/regex)


;;; Code:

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
