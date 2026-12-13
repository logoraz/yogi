(defpackage :yogi/base/grep
  (:use :cl)
  (:import-from :yogi/base/buffer
                #:not-text-file
                #:read-text-file
                #:write-text-file)
  (:import-from :yogi/base/files
                #:entry-kind
                #:entry-link-p
                #:entry-name
                #:entry-path
                #:entry-size
                #:list-directory
                #:unreadable-directory)
  (:import-from :yogi/base/regex
                #:compile-regex
                #:expand-replacement
                #:glob-regex
                #:regex-scan)
  (:export #:make-matcher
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
  (:documentation "Search for text in files, with no GTK in sight, as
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

(in-package :yogi/base/grep)


;;; Code:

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

(defun word-char-p (char)
  "True when CHAR is a letter, a digit or an underscore."
  (or (alphanumericp char) (char= char #\_)))

(defun whole-word-p (string start end)
  "True when the text of STRING from START to END has no word character
next to it on either side."
  (and (or (zerop start)
           (not (word-char-p (char string (1- start)))))
       (or (= end (length string))
           (not (word-char-p (char string end))))))

(defun make-matcher (query &key case-sensitive whole-word regex)
  "Return the matcher for QUERY, a string, or NIL when it is empty. A
REGEX query is a regular expression (see YOGI/BASE/REGEX, whose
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
