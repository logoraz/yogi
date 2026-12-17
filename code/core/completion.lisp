(defpackage :yogi/core/completion
  (:use :cl)
  (:export #:fuzzy-match
           #:fuzzy-filter)
  (:documentation "Fuzzy matching: whether the letters of a query are in
a candidate, in order, though not next to each other, and how good the
match is. A match is better when its letters are together, when they
start a word or a part of a path, and when it leaves less of the
candidate over. It is the scoring of fzy, with the scores kept as
doubles. The history uses it now, and the search for files will."))

(in-package :yogi/core/completion)

;;; Code:

(defconstant +none+ -1d20
  "The score of what cannot be matched, far below any score there is.")

(defconstant +gap-leading+ -0.005d0
  "The score of each letter of the candidate before the first match.")

(defconstant +gap-trailing+ -0.005d0
  "The score of each letter of the candidate after the last match.")

(defconstant +gap-inner+ -0.01d0
  "The score of each letter of the candidate between two matches.")

(defconstant +consecutive+ 1d0
  "The score of a match next to the one before it.")

(defconstant +slash+ 0.9d0
  "The score of a match that starts a part of a path.")

(defconstant +word+ 0.8d0
  "The score of a match that starts a word.")

(defconstant +capital+ 0.7d0
  "The score of a capital letter that follows a small one.")

(defconstant +dot+ 0.6d0
  "The score of a match right after a dot.")

(defconstant +longest+ 1024
  "The length of the longest candidate that is matched.")

(defun bonus (previous char)
  "Return the score of a match of CHAR, which has PREVIOUS before it, for
where it is: PREVIOUS is NIL at the start of the candidate."
  (cond ((or (null previous) (char= previous #\/))
         +slash+)
        ((find previous "-_ ") +word+)
        ((char= previous #\.) +dot+)
        ((and (lower-case-p previous) (upper-case-p char)) +capital+)
        (t 0d0)))

(defun subsequence-p (query candidate same)
  "True when the letters of QUERY are in CANDIDATE in order, compared
with the function SAME."
  (let ((start 0))
    (every (lambda (char)
             (let ((at (position char candidate :start start :test same)))
               (and at (setf start (1+ at)))))
           query)))

(defun fuzzy-match (query candidate)
  "Return the score of the match of QUERY in CANDIDATE, both strings, a
double that is higher for a better match, and the places in CANDIDATE
of the letters of QUERY, as a list, or NIL when QUERY is not in it. The
case is ignored, unless QUERY has a capital letter. An empty QUERY
matches everything with a score of 0."
  (let* ((n (length query))
         (m (length candidate))
         (same (if (some #'upper-case-p query) #'char= #'char-equal)))
    (cond ((zerop n) (values 0d0 '()))
          ((or (> n m) (> m +longest+)
               (not (subsequence-p query candidate same)))
           nil)
          (t
           (let ((best (make-array (list n m) :element-type 'double-float))
                 (ending (make-array (list n m)
                                     :element-type 'double-float))
                 (bonuses (make-array m :element-type 'double-float)))
             (dotimes (j m)
               (setf (aref bonuses j)
                     (bonus (and (plusp j) (char candidate (1- j)))
                            (char candidate j))))
             (dotimes (i n)
               (let ((previous +none+)
                     (gap (if (= i (1- n)) +gap-trailing+ +gap-inner+)))
                 (dotimes (j m)
                   (if (funcall same (char query i) (char candidate j))
                       (let ((score
                               (cond ((zerop i)
                                      (+ (* j +gap-leading+)
                                         (aref bonuses j)))
                                     ((plusp j)
                                      (max (+ (aref best (1- i) (1- j))
                                              (aref bonuses j))
                                           (+ (aref ending (1- i) (1- j))
                                              +consecutive+)))
                                     (t +none+))))
                         (setf (aref ending i j) score
                               previous (max score (+ previous gap))
                               (aref best i j) previous))
                       (setf (aref ending i j) +none+
                             previous (+ previous gap)
                             (aref best i j) previous)))))
             (let ((places '())
                   (required nil)
                   (j (1- m)))
               (loop :for i :from (1- n) :downto 0
                     :do (loop :while (>= j 0)
                               :do (when (and (> (aref ending i j) -1d19)
                                              (or required
                                                  (= (aref ending i j)
                                                     (aref best i j))))
                                     (setf required
                                           (and (plusp i)
                                                (plusp j)
                                                (= (aref best i j)
                                                   (+ (aref ending
                                                            (1- i) (1- j))
                                                      +consecutive+))))
                                     (push j places)
                                     (decf j)
                                     (return))
                                   (decf j)))
               (values (aref best (1- n) (1- m)) places)))))))

(defun fuzzy-filter (query candidates &key (key #'identity))
  "Return the CANDIDATES, a sequence, that QUERY matches, best match
first, and those that match as well in the order they have, each as a
list of the candidate, its score, and the places of the letters that
matched. KEY gives the string of a candidate."
  (let ((found '()))
    (map nil (lambda (candidate)
               (multiple-value-bind (score places)
                   (fuzzy-match query (funcall key candidate))
                 (when score
                   (push (list candidate score places) found))))
         candidates)
    (stable-sort (nreverse found) #'> :key #'second)))
