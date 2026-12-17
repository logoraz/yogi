(defpackage :yogi/core/text
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/files
                #:not-text-file
                #:read-text-file)
  (:export #:string-store
           #:make-string-store
           #:rope-store
           #:make-rope-store
           #:load-text-store
           #:*lazy-size*
           #:store-length
           #:store-string
           #:store-replace
           #:store-snapshot
           #:store-line-count
           #:store-line-start
           #:store-offset-line
           #:store-longest-line
           #:store-write
           #:store-rebase
           #:store-common-prefix
           #:store-common-suffix
           #:file-changed
           #:file-changed-path)
  (:documentation "The text of a buffer, and how it is kept.

A store holds text as characters, counted from zero, and answers four
questions: how long it is, what is between two places, what happens when
a range is put in place of another, and where the lines begin, and how
long the longest of them is. The first
three are STORE-LENGTH, STORE-STRING and STORE-REPLACE, and a store of
any kind needs only those and the line ones.

A STRING-STORE keeps one string and copies it on each change. It is the
plain answer, to test the other by.

A ROPE-STORE keeps the text as a rope: a tree, with chunks of text in its
leaves, that holds in each node how many characters and lines are below
it, and how long the longest line is. A change makes new nodes along one
path and shares all the others with the old tree, so an edit anywhere
costs about as much as the depth of the tree, a place by character or by
line is found by going down it, and STORE-SNAPSHOT is only a second name
for the tree as it is, which later changes do not touch. The garbage
collector frees what no snapshot holds.

A leaf of a rope may be lazy. LOAD-TEXT-STORE does not read a file that
is large: it goes through it once, in pieces, to find where the leaves
are and what each holds, and keeps no text. A lazy leaf points into the
file and is read when it is first needed, and kept only while something
holds it. A leaf that is changed is text like any other. The file stays
open, so a leaf reads what was there when it was opened, even when the
file is replaced by another; a file that is changed in place is told, as
FILE-CHANGED. After the text is written to its file, STORE-REBASE has the
leaves point into the new one."))

(in-package :yogi/core/text)

;;; Code:

(deftype text ()
  "A string of characters, as the leaves of a rope hold them."
  '(simple-array character (*)))

(defun text (string)
  "Return STRING as a TEXT."
  (coerce string 'text))


;;; The generics

(defun line-stats (string)
  "Return three numbers for STRING: how many characters come before its
first line break, how many after its last, and how many are in its
longest line, the parts at the ends being counted as lines. Without a line
break they are all its length."
  (let* ((length (length string))
         (first (position #\Newline string)))
    (if (null first)
        (values length length length)
        (let ((longest first)
              (previous first))
          (loop :for next := (position #\Newline string
                                      :start (1+ previous))
                :while next
                :do (setf longest (max longest (- next previous 1))
                          previous next))
          (let ((tail (- length previous 1)))
            (values first tail (max longest tail)))))))

(defgeneric store-length (store)
  (:documentation "Return the number of characters STORE holds."))

(defgeneric store-string (store start end)
  (:documentation "Return the characters of STORE from START up to END,
as a string."))

(defgeneric store-replace (store start end string)
  (:documentation "Put STRING in place of the characters of STORE from
START up to END. This is the one way the text of a store changes."))

(defgeneric store-snapshot (store)
  (:documentation "Return a store that holds the text STORE holds now,
and does not change when STORE does."))

(defgeneric store-line-count (store)
  (:documentation "Return the number of lines of STORE: one more than the
line breaks, so an empty text has one."))

(defgeneric store-line-start (store line)
  (:documentation "Return the offset at which LINE, counted from zero,
begins, or NIL when STORE has no such line."))

(defgeneric store-longest-line (store)
  (:documentation "Return the number of characters in the longest line of
STORE, not counting its line break."))

(defgeneric store-offset-line (store offset)
  (:documentation "Return the line, counted from zero, that the place
OFFSET is in."))

(defgeneric store-write (store stream)
  (:documentation "Write the text of STORE to STREAM, a binary stream, as
UTF-8. Return what STORE-REBASE needs to know of what was written."))

(defgeneric store-rebase (store pieces path)
  (:documentation "Say that the text of STORE was written to the file at
PATH, as PIECES, which STORE-WRITE gave, tell: a store that reads from a
file reads from that one from now on.")
  (:method (store pieces path)
    (declare (ignore pieces path))
    store))

(defun store-common-prefix (one two)
  "Return how many characters the texts of the stores ONE and TWO begin
with in common."
  (let ((limit (min (store-length one) (store-length two)))
        (block 4096))
    (loop :for start :from 0 :below limit :by block
          :for end := (min limit (+ start block))
          :for different := (mismatch (store-string one start end)
                                      (store-string two start end))
          :when different
            :return (+ start different)
          :finally (return limit))))

(defun store-common-suffix (one two room)
  "Return how many characters the texts of the stores ONE and TWO end with
in common, up to ROOM."
  (let ((block 4096)
        (end-one (store-length one))
        (end-two (store-length two)))
    (loop :with done := 0
          :while (< done room)
          :do (let* ((count (min block (- room done)))
                     (a (store-string one (- end-one done count)
                                      (- end-one done)))
                     (b (store-string two (- end-two done count)
                                      (- end-two done)))
                     (different (mismatch a b :from-end t)))
                (when different
                  (return (+ done (- count different))))
                (incf done count))
          :finally (return done))))


;;; A string

(defclass string-store ()
  ((text :initarg :text :accessor store-text :type text))
  (:default-initargs :text (text ""))
  (:documentation "A store that holds its text as one string, copied on
each change."))

(defun make-string-store (&optional (string ""))
  "Return a string store that holds STRING."
  (make-instance 'string-store :text (text string)))

(defmethod store-length ((store string-store))
  (length (store-text store)))

(defmethod store-string ((store string-store) start end)
  (subseq (store-text store) start end))

(defmethod store-replace ((store string-store) start end string)
  (let ((old (store-text store)))
    (setf (store-text store)
          (concatenate 'text (subseq old 0 start) string (subseq old end))))
  store)

(defmethod store-snapshot ((store string-store))
  (make-instance 'string-store :text (store-text store)))

(defmethod store-line-count ((store string-store))
  (1+ (count #\Newline (store-text store))))

(defmethod store-line-start ((store string-store) line)
  (let ((offset 0))
    (dotimes (i line offset)
      (let ((break (position #\Newline (store-text store) :start offset)))
        (unless break
          (return nil))
        (setf offset (1+ break))))))

(defmethod store-longest-line ((store string-store))
  (nth-value 2 (line-stats (store-text store))))

(defmethod store-offset-line ((store string-store) offset)
  (count #\Newline (store-text store) :end offset))

(defmethod store-write ((store string-store) stream)
  (write-sequence (sb-ext:string-to-octets (store-text store)
                                           :external-format :utf-8)
                  stream)
  nil)


;;; Files that are read in pieces

(define-condition file-changed (error)
  ((path :initarg :path :reader file-changed-path))
  (:report (lambda (condition stream)
             (format stream "~A was changed while it was open"
                     (file-changed-path condition))))
  (:documentation "Signaled when a file that a text reads from has been
changed in place, so that what the text has of it is no longer there."))

(defstruct (source (:constructor %make-source))
  "A file that leaves of a rope read from: it is kept open, so that it is
the file as it was when opened that is read, with a lock so that the
leaves may be read from more than one thread."
  (path "" :type string)
  stream
  (lock (sb-thread:make-mutex :name "text source"))
  (size 0 :type integer)
  (mtime 0 :type integer))

(defun open-source (path)
  "Return a source for the file at PATH, which is open until the source
is no longer used."
  (let* ((stream (open path :element-type '(unsigned-byte 8)))
         (stat (psx:fstat (sb-sys:fd-stream-fd stream)))
         (source (%make-source :path path :stream stream
                               :size (psx:stat-size stat)
                               :mtime (psx:stat-mtime stat))))
    (sb-ext:finalize source (lambda () (close stream)) :dont-save t)
    source))

(defun read-source (source start bytes)
  "Return the text of the BYTES of SOURCE from the byte START. Signal
FILE-CHANGED when the file is not as it was."
  (sb-thread:with-mutex ((source-lock source))
    (let* ((stream (source-stream source))
           (stat (psx:fstat (sb-sys:fd-stream-fd stream)))
           (octets (make-array bytes :element-type '(unsigned-byte 8))))
      (unless (and (= (psx:stat-size stat) (source-size source))
                   (= (psx:stat-mtime stat) (source-mtime source)))
        (error 'file-changed :path (source-path source)))
      (file-position stream start)
      (read-sequence octets stream)
      (handler-case
          (sb-ext:octets-to-string
           octets :external-format '(:utf-8 :replacement nil))
        (sb-int:character-decoding-error ()
          (error 'file-changed :path (source-path source)))))))


;;; Nodes of a rope

(defconstant +leaf-max+ 4096
  "The most characters a leaf that is made from text holds.")

(defconstant +leaf-fill+ 2048
  "How many characters a leaf holds when many are made at once.")

(defconstant +branch-max+ 16
  "The most children a branch has.")

(defstruct (node (:constructor nil))
  "A part of a rope: how many characters and line breaks are in it, how
many characters come before the first line break and after the last, and
how long its longest line is, the ends counted as lines."
  (chars 0 :type fixnum)
  (lines 0 :type fixnum)
  (head 0 :type fixnum)
  (tail 0 :type fixnum)
  (longest 0 :type fixnum))

(defstruct (leaf (:include node) (:constructor %make-leaf))
  "A leaf holds text, or, when it is lazy, tells where in a file the text
is. The text of a lazy leaf is kept, once it is read, only while
something else holds it."
  (text nil :type (or null text))
  (source nil :type (or null source))
  (start 0 :type integer)
  (bytes 0 :type integer)
  (cache nil))

(defstruct (branch (:include node) (:constructor %make-branch))
  "A branch holds children that are all as high as each other."
  (height 1 :type fixnum)
  (children #() :type simple-vector))

(defun make-leaf (string)
  "Return a leaf that holds STRING."
  (let ((text (text string)))
    (multiple-value-bind (head tail longest) (line-stats text)
      (%make-leaf :chars (length text) :lines (count #\Newline text)
                  :head head :tail tail :longest longest :text text))))

(defun make-lazy-leaf (source start bytes chars lines head tail longest)
  "Return a leaf for the BYTES of SOURCE from START, that are CHARS
characters, with LINES line breaks, HEAD characters before the first,
TAIL after the last, and LONGEST in the longest line."
  (%make-leaf :chars chars :lines lines :head head :tail tail
              :longest longest :source source :start start :bytes bytes))

(defun leaf-string (leaf)
  "Return the text of LEAF, reading it when it is lazy."
  (or (leaf-text leaf)
      (let ((cached (and (leaf-cache leaf)
                         (sb-ext:weak-pointer-value (leaf-cache leaf)))))
        (or cached
            (let ((string (text (read-source (leaf-source leaf)
                                             (leaf-start leaf)
                                             (leaf-bytes leaf)))))
              (unless (= (length string) (node-chars leaf))
                (error 'file-changed :path (source-path
                                            (leaf-source leaf))))
              (setf (leaf-cache leaf) (sb-ext:make-weak-pointer string))
              string)))))

(defun node-height (node)
  "Return how high NODE is: a leaf is 0."
  (if (leaf-p node) 0 (branch-height node)))

(defun make-branch (children)
  "Return a branch of the vector CHILDREN, which are all as high as each
other."
  (let ((chars 0) (lines 0) (head 0) (tail 0) (longest 0))
    (loop :for child :across children
          :do (setf longest (max longest (node-longest child)
                                 (+ tail (node-head child)))
                    head (if (zerop lines)
                             (+ chars (node-head child))
                             head)
                    tail (if (zerop (node-lines child))
                             (+ tail (node-chars child))
                             (node-tail child)))
              (incf chars (node-chars child))
              (incf lines (node-lines child)))
    (%make-branch :chars chars :lines lines :head head :tail tail
                  :longest longest
                  :height (1+ (node-height (svref children 0)))
                  :children children)))

(defun branch-of (children start end)
  "Return a branch of the CHILDREN from START up to END, or NIL when there
are none."
  (and (< start end) (make-branch (subseq children start end))))

(defun branches-of (children)
  "Return a node of the vector CHILDREN, which is as high as they are
plus one, or plus two when there are more than a branch holds, so that it
has two branches."
  (let ((count (length children)))
    (if (<= count +branch-max+)
        (make-branch children)
        (let ((half (ceiling count 2)))
          (make-branch (vector (make-branch (subseq children 0 half))
                               (make-branch (subseq children half))))))))

(defun build-tree (nodes)
  "Return one node, a tree, of the vector NODES, which are all as high as
each other, or NIL when there are none."
  (loop :while (> (length nodes) 1)
        :do (let* ((groups (ceiling (length nodes) +branch-max+))
                   (size (ceiling (length nodes) groups)))
              (setf nodes (coerce (loop :for start :from 0 :below
                                                       (length nodes)
                                          :by size
                                        :collect (make-branch
                                                  (subseq nodes start
                                                          (min (length nodes)
                                                               (+ start
                                                                  size)))))
                                  'simple-vector))))
  (and (plusp (length nodes)) (svref nodes 0)))

(defun leaves-of (string)
  "Return a tree of leaves that hold STRING, or NIL when it is empty."
  (let ((length (length string)))
    (cond ((zerop length) nil)
          ((<= length +leaf-max+) (make-leaf string))
          (t (build-tree
              (coerce (loop :for start :from 0 :below length :by +leaf-fill+
                            :collect (make-leaf
                                      (subseq string start
                                              (min length
                                                   (+ start +leaf-fill+)))))
                      'simple-vector))))))


;;; Joining and splitting

(declaim (ftype function join))

(defun join-equal (a b)
  "Join A and B, which are as high as each other."
  (if (leaf-p a)
      (if (and (leaf-text a) (leaf-text b)
               (<= (+ (node-chars a) (node-chars b)) +leaf-max+))
          (make-leaf (concatenate 'text (leaf-text a) (leaf-text b)))
          (make-branch (vector a b)))
      (branches-of (concatenate 'simple-vector (branch-children a)
                                (branch-children b)))))

(defun join-right (a b)
  "Join A, which is higher, and B, by going down the right side of A."
  (let* ((children (branch-children a))
         (last (1- (length children)))
         (joined (join (svref children last) b)))
    (if (< (node-height joined) (node-height a))
        (let ((new (copy-seq children)))
          (setf (svref new last) joined)
          (make-branch new))
        (branches-of (concatenate 'simple-vector
                                  (subseq children 0 last)
                                  (branch-children joined))))))

(defun join-left (a b)
  "Join A and B, which is higher, by going down the left side of B."
  (let* ((children (branch-children b))
         (joined (join a (svref children 0))))
    (if (< (node-height joined) (node-height b))
        (let ((new (copy-seq children)))
          (setf (svref new 0) joined)
          (make-branch new))
        (branches-of (concatenate 'simple-vector
                                  (branch-children joined)
                                  (subseq children 1))))))

(defun join (a b)
  "Return the tree that is A followed by B, which may be NIL or of any
height."
  (cond ((null a) b)
        ((null b) a)
        (t (let ((ha (node-height a)) (hb (node-height b)))
             (cond ((= ha hb) (join-equal a b))
                   ((> ha hb) (join-right a b))
                   (t (join-left a b)))))))

(defun split (node offset)
  "Return two trees, the first OFFSET characters of NODE and the rest, of
which one is NIL when it is empty."
  (cond
    ((<= offset 0) (values nil node))
    ((>= offset (node-chars node)) (values node nil))
    ((leaf-p node)
     (let ((string (leaf-string node)))
       (values (make-leaf (subseq string 0 offset))
               (make-leaf (subseq string offset)))))
    (t
     (let ((children (branch-children node))
           (before 0))
       (dotimes (i (length children))
         (let* ((child (svref children i))
                (inside (- offset before)))
           (when (< inside (node-chars child))
             (return
               (if (zerop inside)
                   (values (branch-of children 0 i)
                           (branch-of children i (length children)))
                   (multiple-value-bind (left right) (split child inside)
                     (values (join (branch-of children 0 i) left)
                             (join right
                                   (branch-of children (1+ i)
                                              (length children))))))))
           (incf before (node-chars child))))))))

(defun normalize (node)
  "Return NODE with the branches that have one child taken off the top."
  (loop :while (and node (branch-p node)
                    (= 1 (length (branch-children node))))
        :do (setf node (svref (branch-children node) 0)))
  node)


;;; The rope store

(defclass rope-store ()
  ((root :initform nil :initarg :root :accessor rope-root
         :documentation "The tree, or NIL when the text is empty.")
   (lazy :initform nil :initarg :lazy :accessor rope-lazy-p
         :documentation "True when leaves may point into a file."))
  (:documentation "A store that keeps its text as a rope."))

(defun make-rope-store (&optional (string ""))
  "Return a rope store that holds STRING."
  (make-instance 'rope-store :root (leaves-of string)))

(defmethod store-length ((store rope-store))
  (if (rope-root store) (node-chars (rope-root store)) 0))

(defun copy-range (node start end result at)
  "Put the characters of NODE from START up to END in RESULT, from AT."
  (if (leaf-p node)
      (replace result (leaf-string node) :start1 at :start2 start :end2 end)
      (let ((before 0))
        (loop :for child :across (branch-children node)
              :for next := (+ before (node-chars child))
              :while (< before end)
              :do (when (and (< start next) (< before end))
                    (let ((from (max start before))
                          (to (min end next)))
                      (copy-range child (- from before) (- to before)
                                  result (+ at (- from start)))))
                  (setf before next)))))

(defmethod store-string ((store rope-store) start end)
  (unless (<= 0 start end (store-length store))
    (error "The range ~D to ~D is not in a text of ~D characters."
           start end (store-length store)))
  (let ((result (make-string (- end start))))
    (when (< start end)
      (copy-range (rope-root store) start end result 0))
    result))

(defun replace-fast (node start end string)
  "Return NODE with STRING in place of the characters from START up to
END when that is within one leaf, which stays small, or NIL when it is
not."
  (if (leaf-p node)
      (let* ((old (leaf-string node))
             (new (concatenate 'text (subseq old 0 start) string
                               (subseq old end))))
        (and (< 0 (length new) (1+ +leaf-max+))
             (make-leaf new)))
      (let ((before 0)
            (children (branch-children node)))
        (dotimes (i (length children) nil)
          (let ((child (svref children i)))
            (when (and (<= before start)
                       (<= end (+ before (node-chars child))))
              (let ((new (replace-fast child (- start before)
                                       (- end before) string)))
                (return
                  (and new
                       (let ((copy (copy-seq children)))
                         (setf (svref copy i) new)
                         (make-branch copy))))))
            (incf before (node-chars child)))))))

(defun replace-general (root start end string)
  "Return ROOT with STRING in place of the characters from START up to
END, by cutting it in two places and joining what is left with the new
text."
  (multiple-value-bind (left rest) (if root (split root start) (values))
    (let ((right (and rest (nth-value 1 (split rest (- end start))))))
      (normalize (join (join left (leaves-of string)) right)))))

(defmethod store-replace ((store rope-store) start end string)
  (let ((root (rope-root store))
        (string (text string)))
    (setf (rope-root store)
          (or (and root (replace-fast root start end string))
              (replace-general root start end string))))
  store)

(defmethod store-snapshot ((store rope-store))
  (make-instance 'rope-store :root (rope-root store)
                             :lazy (rope-lazy-p store)))

(defmethod store-longest-line ((store rope-store))
  (if (rope-root store) (node-longest (rope-root store)) 0))

(defmethod store-line-count ((store rope-store))
  (1+ (if (rope-root store) (node-lines (rope-root store)) 0)))

(defmethod store-offset-line ((store rope-store) offset)
  (let ((node (rope-root store))
        (lines 0))
    (loop
      (cond ((null node) (return lines))
            ((leaf-p node)
             (return (+ lines (count #\Newline (leaf-string node)
                                     :end offset))))
            (t (let ((next nil))
                 (loop :for child :across (branch-children node)
                       :do (if (<= offset (node-chars child))
                               (progn (setf next child) (return))
                               (progn (incf lines (node-lines child))
                                      (decf offset (node-chars child)))))
                 (if next
                     (setf node next)
                     (return lines))))))))

(defmethod store-line-start ((store rope-store) line)
  (let ((node (rope-root store))
        (before 0)
        (left line))
    (cond ((zerop line) 0)
          ((or (null node) (> line (node-lines node))) nil)
          (t
           (loop
             (if (leaf-p node)
                 (let ((text (leaf-string node))
                       (at -1))
                   (dotimes (i left)
                     (setf at (position #\Newline text :start (1+ at))))
                   (return (+ before at 1)))
                 (let ((next nil))
                   (loop :for child :across (branch-children node)
                         :do (if (<= left (node-lines child))
                                 (progn (setf next child) (return))
                                 (progn (decf left (node-lines child))
                                        (incf before (node-chars child)))))
                   (setf node next))))))))

(defstruct (piece (:constructor make-piece (chars lines bytes head tail
                                              longest)))
  "What STORE-WRITE says of a leaf it wrote: its characters, its line
breaks, the bytes it came to, and what it has of its lines: HEAD, TAIL and
LONGEST, as a node has."
  chars lines bytes head tail longest)

(defun map-leaves (function node)
  "Call FUNCTION with each leaf of NODE, in order."
  (cond ((null node))
        ((leaf-p node) (funcall function node))
        (t (loop :for child :across (branch-children node)
                 :do (map-leaves function child)))))

(defmethod store-write ((store rope-store) stream)
  (let ((pieces '()))
    (map-leaves (lambda (leaf)
                  (let ((octets (sb-ext:string-to-octets
                                 (leaf-string leaf)
                                 :external-format :utf-8)))
                    (write-sequence octets stream)
                    (push (make-piece (node-chars leaf) (node-lines leaf)
                                      (length octets) (node-head leaf)
                                      (node-tail leaf) (node-longest leaf))
                          pieces)))
                (rope-root store))
    (nreverse pieces)))

(defmethod store-rebase ((store rope-store) pieces path)
  (when (rope-lazy-p store)
    (let ((source (open-source path))
          (start 0)
          (leaves '()))
      (dolist (piece pieces)
        (push (make-lazy-leaf source start (piece-bytes piece)
                              (piece-chars piece) (piece-lines piece)
                              (piece-head piece) (piece-tail piece)
                              (piece-longest piece))
              leaves)
        (incf start (piece-bytes piece)))
      (setf (rope-root store)
            (build-tree (coerce (nreverse leaves) 'simple-vector)))))
  store)


;;; Reading a file

(defparameter *lazy-size* (* 1024 1024)
  "The size, in bytes, above which a file is not read in whole: its text
is read in pieces, as it is needed.")

(defconstant +window+ 65536
  "How many bytes of a file are looked at at once when finding its
leaves.")

(defconstant +reach+ 8200
  "How many bytes a leaf and the start of the next may take.")

(defun scan-leaves (source)
  "Return a vector of the lazy leaves of SOURCE, going through the file once
in pieces. Signal NOT-TEXT-FILE when it has a NUL, or is not UTF-8."
  (let* ((stream (source-stream source))
         (path (source-path source))
         (size (source-size source))
         (buffer (make-array +window+ :element-type '(unsigned-byte 8)))
         (base 0) (position 0) (fill 0)
         (leaves (make-array 0 :adjustable t :fill-pointer t)))
    (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
             (type fixnum base position fill))
    (file-position stream 0)
    (setf fill (read-sequence buffer stream))
    (loop :while (< position fill)
          :do (when (and (< (- fill position) +reach+)
                         (< (+ base fill) size))
                (replace buffer (subseq buffer position fill))
                (incf base position)
                (decf fill position)
                (setf position 0
                      fill (read-sequence buffer stream :start fill)))
              (let ((count 0)
                    (cut fill))
                (declare (type fixnum count cut))
                (loop :for i :of-type fixnum :from position :below fill
                      :for byte := (aref buffer i)
                      :do (when (zerop byte)
                            (error 'not-text-file :path path))
                          (when (/= (logand byte #xC0) #x80)
                            (when (= count +leaf-fill+)
                              (setf cut i)
                              (return))
                            (incf count)))
                (let ((string (handler-case
                                  (sb-ext:octets-to-string
                                   buffer :start position :end cut
                                          :external-format
                                          '(:utf-8 :replacement nil))
                                (sb-int:character-decoding-error ()
                                  (error 'not-text-file :path path)))))
                  (multiple-value-bind (head tail longest)
                      (line-stats string)
                    (vector-push-extend
                     (make-lazy-leaf source (+ base position)
                                     (- cut position) (length string)
                                     (count #\Newline string)
                                     head tail longest)
                     leaves)))
                (setf position cut)))
    (coerce leaves 'simple-vector)))

(defun load-text-store (path)
  "Return a rope store for the text of the file at PATH. A file of more
than *LAZY-SIZE* bytes is not read in whole, only gone through, and its
leaves are read as they are needed. Signal NOT-TEXT-FILE when the file is
not UTF-8 text."
  (let ((size (with-open-file (in path :element-type '(unsigned-byte 8))
                (file-length in))))
    (if (<= size *lazy-size*)
        (make-rope-store (read-text-file path))
        (let ((source (open-source path)))
          (make-instance 'rope-store
                         :root (build-tree (scan-leaves source))
                         :lazy t)))))
