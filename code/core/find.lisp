(defpackage :yogi/core/find
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-edits
                #:buffer-store)
  (:import-from :yogi/core/regex
                #:expand-replacement
                #:matcher-regex-p
                #:matcher-scan)
  (:import-from :yogi/core/text
                #:store-length
                #:store-line-count
                #:store-line-start
                #:store-offset-line
                #:store-string)
  (:export #:*find-limit*
           #:find-matches
           #:match-start
           #:match-end
           #:match-index-from
           #:match-index-before
           #:match-index-at
           #:match-replacement
           #:replace-matches)
  (:documentation "Finding text in the text of one buffer, with no
toolkit in sight, as the find bar of a code editor does.

FIND-MATCHES looks through the lines of a buffer with a matcher of
YOGI/CORE/REGEX, the one the search of the sidebar uses, so that the
case, the whole words and the regular expressions mean the same in both,
and returns where each match is as a vector of (START . END), the offsets
of the text of the buffer, from the first. A match is within a line, and a
match with nothing in it is left out. MATCH-INDEX-FROM,
MATCH-INDEX-BEFORE and MATCH-INDEX-AT pick one from the vector for a place
in the text, so that the next and the previous are found with a search for
the place and not a walk. MATCH-REPLACEMENT says what a match is replaced
with, and REPLACE-MATCHES replaces many as one change, so one undo puts
them all back."))

(in-package :yogi/core/find)


;;; Code:

(defparameter *find-limit* 100000
  "The most matches that are kept, so that a text that is all one
character, looked through for it, does not fill the memory.")

(declaim (inline match-start match-end))

(defun match-start (match)
  "Return the offset where MATCH begins."
  (car match))

(defun match-end (match)
  "Return the offset where MATCH ends, which is the place after it."
  (cdr match))

(defun line-bounds (store line)
  "Return where LINE of STORE begins and where its text ends, which is
before the line break."
  (let* ((start (store-line-start store line))
         (next (store-line-start store (1+ line)))
         (length (store-length store)))
    (values start (if next (1- next) length))))

(defun line-matches (matcher text base)
  "Return the matches of MATCHER in TEXT, a line that begins at BASE in
the text, as a list of (START . END), from the first. A match with
nothing in it is left out."
  (let ((found '())
        (scan (matcher-scan matcher))
        (start 0))
    (loop
      (when (> start (length text))
        (return))
      (multiple-value-bind (from to) (funcall scan text start)
        (unless from
          (return))
        (cond ((> to from)
               (push (cons (+ base from) (+ base to)) found)
               (setf start to))
              (t (setf start (1+ from))))))
    (nreverse found)))

(defun find-matches (buffer matcher)
  "Return the matches of MATCHER in the text of BUFFER, as a vector of
(START . END), from the first, not more than *FIND-LIMIT*. A MATCHER of
NIL, which an empty query makes, finds none."
  (if (null matcher)
      (vector)
      (let* ((store (buffer-store buffer))
             (all '())
             (total 0))
        (block scan
          (dotimes (line (store-line-count store))
            (multiple-value-bind (start end) (line-bounds store line)
              (when (< start end)
                (dolist (match (line-matches
                                matcher (store-string store start end)
                                start))
                  (push match all)
                  (when (>= (incf total) *find-limit*)
                    (return-from scan)))))))
        (coerce (nreverse all) 'simple-vector))))

(defun match-index-from (matches offset)
  "Return the index of the first of MATCHES, a vector from FIND-MATCHES,
that begins at OFFSET or after it, or NIL when there is none."
  (let ((low 0)
        (high (length matches)))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (< (match-start (svref matches middle)) offset)
                    (setf low (1+ middle))
                    (setf high middle))))
    (and (< low (length matches)) low)))

(defun match-index-before (matches offset)
  "Return the index of the last of MATCHES that begins before OFFSET, or
NIL when there is none."
  (let ((next (match-index-from matches offset)))
    (cond ((null next) (and (plusp (length matches))
                            (1- (length matches))))
          ((plusp next) (1- next))
          (t nil))))

(defun match-index-at (matches start end)
  "Return the index of the match of MATCHES that goes from START to END,
which is the text that is selected, or NIL when none does."
  (let ((index (match-index-from matches start)))
    (and index
         (let ((match (svref matches index)))
           (and (= (match-start match) start)
                (= (match-end match) end)))
         index)))

(defun match-replacement (buffer matcher match template)
  "Return the text that MATCH, a match of MATCHER in BUFFER, is replaced
with: TEMPLATE as it is, or, when MATCHER is for a regular expression, with
what $0, $1 and the like stand for, as EXPAND-REPLACEMENT says."
  (if (not (matcher-regex-p matcher))
      template
      (let* ((store (buffer-store buffer))
             (line (store-offset-line store (match-start match))))
        (multiple-value-bind (start end) (line-bounds store line)
          (let* ((text (store-string store start end))
                 (from (- (match-start match) start)))
            (multiple-value-bind (found to registers)
                (funcall (matcher-scan matcher) text from)
              (if (and found (= found from))
                  (expand-replacement template text found to registers)
                  template)))))))

(defun replace-matches (buffer matcher matches template)
  "Replace each of MATCHES, a sequence of matches of MATCHER in BUFFER, as
MATCH-REPLACEMENT says, as one change of the text. Return how many were
replaced."
  (let ((edits '()))
    (map nil
         (lambda (match)
           (push (list (match-start match)
                       (- (match-end match) (match-start match))
                       (match-replacement buffer matcher match template))
                 edits))
         matches)
    (when edits
      (buffer-edits buffer (reverse edits)))
    (length edits)))
