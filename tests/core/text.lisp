(defpackage :yogi/tests/core/text
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/files
                #:not-text-file)
  (:import-from :yogi/core/text
                #:*lazy-size*
                #:file-changed
                #:load-text-store
                #:make-rope-store
                #:make-string-store
                #:store-common-prefix
                #:store-common-suffix
                #:store-length
                #:store-line-count
                #:store-line-start
                #:store-longest-line
                #:store-offset-line
                #:store-rebase
                #:store-replace
                #:store-snapshot
                #:store-string
                #:store-write)
  (:documentation "Tests for YOGI/CORE/TEXT."))

(in-package :yogi/tests/core/text)

;;; Code:

(in-suite core-suite)

(defun whole (store)
  "Return all the text of STORE."
  (store-string store 0 (store-length store)))

(defun height (node)
  "Return the height of the rope node NODE."
  (yogi/core/text::node-height node))

(defun valid-p (store)
  "True when the rope of STORE holds together: each node counts what is
below it, the children of a branch are as high as each other and not more
than a branch holds, and the leaves are not larger than a leaf may be."
  (labels ((check (node)
             (if (yogi/core/text::leaf-p node)
                 (and (<= (yogi/core/text::node-chars node)
                          yogi/core/text::+leaf-max+)
                      (= (yogi/core/text::node-chars node)
                         (length (yogi/core/text::leaf-string node)))
                      (= (yogi/core/text::node-lines node)
                         (count #\Newline
                                (yogi/core/text::leaf-string node))))
                 (let* ((children (yogi/core/text::branch-children node))
                        (heights (map 'list #'height children)))
                   (and (<= 1 (length children)
                            yogi/core/text::+branch-max+)
                        (every #'= heights (rest heights))
                        (= (yogi/core/text::node-height node)
                           (1+ (first heights)))
                        (= (yogi/core/text::node-chars node)
                           (reduce #'+ children
                                   :key #'yogi/core/text::node-chars))
                        (= (yogi/core/text::node-lines node)
                           (reduce #'+ children
                                   :key #'yogi/core/text::node-lines))
                        (every #'check children))))))
    (let ((root (yogi/core/text::rope-root store)))
      (or (null root) (check root)))))

(defun lines-text (count)
  "Return COUNT lines of text, each as long as its number."
  (with-output-to-string (out)
    (dotimes (i count)
      (format out "~A~%" (make-string (mod i 37) :initial-element #\x)))))

(test a-rope-holds-text
  "A rope of any size gives back what it was made of, and any range."
  (dolist (size '(0 1 4095 4096 4097 20000 100000))
    (let* ((text (make-string size :initial-element #\a))
           (store (make-rope-store text)))
      (is (= size (store-length store)))
      (is (string= text (whole store)))
      (is (valid-p store))
      (when (> size 10)
        (is (string= (subseq text 3 (- size 3))
                     (store-string store 3 (- size 3))))))))

(test a-rope-takes-the-same-edits-as-a-string
  "Thousands of edits of every size, in a rope and in a string, leave the
same text, and the rope stays whole."
  (let ((rope (make-rope-store (lines-text 300)))
        (string (make-string-store (lines-text 300)))
        (state (sb-ext:seed-random-state 42)))
    (dotimes (i 3000)
      (let* ((length (store-length string))
             (start (random (1+ length) state))
             (end (min length (+ start (case (random 5 state)
                                         (0 0) (1 1) (2 7) (3 300)
                                         (t 6000)))))
             (new (make-string (case (random 4 state)
                                 (0 0) (1 1) (2 40) (t 5000))
                               :initial-element
                               (if (zerop (random 3 state))
                                   #\Newline
                                   #\b))))
        (store-replace rope start end new)
        (store-replace string start end new)
        (when (zerop (mod i 100))
          (is (valid-p rope))
          (is (= (store-longest-line string) (store-longest-line rope)))
          (is (string= (whole string) (whole rope))))))
    (is (valid-p rope))
    (is (string= (whole string) (whole rope)))
    (is (= (store-longest-line string) (store-longest-line rope)))
    (is (= (store-line-count string) (store-line-count rope)))))

(test the-longest-line-is-told
  "The longest line is counted without its break, across leaves, and a
line that is split between leaves is one line."
  (flet ((both (text)
           (list (store-longest-line (make-string-store text))
                 (store-longest-line (make-rope-store text)))))
    (is (equal '(0 0) (both "")))
    (is (equal '(5 5) (both "hello")))
    (is (equal '(0 0) (both (string #\Newline))))
    (is (equal '(3 3) (both (format nil "ab~%abc~%a"))))
    (is (equal '(9000 9000)
               (both (concatenate 'string "x"
                                  (string #\Newline)
                                  (make-string 9000
                                               :initial-element #\y)
                                  (string #\Newline) "z"))))
    (is (equal '(20000 20000)
               (both (make-string 20000 :initial-element #\a)))))
  (let ((rope (make-rope-store (make-string 10000 :initial-element #\a))))
    (store-replace rope 5000 5000 (string #\Newline))
    (is (= 5000 (store-longest-line rope)))
    (store-replace rope 5000 5001 "")
    (is (= 10000 (store-longest-line rope)))))

(test typing-one-character-at-a-time-keeps-leaves-small
  "A run of typing and deleting in one place leaves a rope that is whole."
  (let ((store (make-rope-store (lines-text 500))))
    (dotimes (i 6000)
      (store-replace store 1000 1000 "x"))
    (dotimes (i 5000)
      (store-replace store 1000 1001 ""))
    (is (valid-p store))
    (is (= (length (lines-text 500)) (- (store-length store) 1000)))))

(test a-snapshot-does-not-change
  "A snapshot is the text as it was, whatever is done to the store after."
  (dolist (make (list #'make-rope-store #'make-string-store))
    (let* ((store (funcall make "hello world"))
           (snapshot (store-snapshot store)))
      (store-replace store 0 5 "goodbye")
      (store-replace store 0 0 (make-string 9000 :initial-element #\z))
      (is (string= "hello world" (whole snapshot)))
      (is (= 11 (store-length snapshot)))
      (is (= 9013 (store-length store))))))

(test lines-are-found-by-number-and-by-place
  "The place a line begins at, and the line a place is in, are as a string
gives them, for a rope of one leaf and one of many."
  (dolist (size '(3 400 3000))
    (let ((rope (make-rope-store (lines-text size)))
          (string (make-string-store (lines-text size))))
      (is (= (store-line-count string) (store-line-count rope)))
      (dolist (line (list 0 1 2 (floor size 2) (1- size) size (1+ size)))
        (is (eql (store-line-start string line)
                 (store-line-start rope line))))
      (dolist (offset (list 0 1 (min 100 (store-length string))
                            (floor (store-length string) 2)
                            (store-length string)))
        (is (= (store-offset-line string offset)
               (store-offset-line rope offset)))))))

(test an-empty-rope-has-one-line
  "A text with nothing in it is one line, that begins at the start."
  (let ((store (make-rope-store "")))
    (is (= 1 (store-line-count store)))
    (is (eql 0 (store-line-start store 0)))
    (is (null (store-line-start store 1)))
    (is (= 0 (store-offset-line store 0)))))

(test stores-say-what-they-have-in-common
  "The length of the start two texts share, and of the end, as far as
there is room."
  (let ((one (make-rope-store
              (concatenate 'string (make-string 9000 :initial-element #\a)
                           "XYZ" (make-string 7000 :initial-element #\b))))
        (two (make-rope-store
              (concatenate 'string (make-string 9000 :initial-element #\a)
                           "Q" (make-string 7000 :initial-element #\b)))))
    (is (= 9000 (store-common-prefix one two)))
    (is (= 7000 (store-common-suffix one two 7000)))
    (is (= 100 (store-common-suffix one two 100)))
    (is (= 0 (store-common-suffix one two 0)))
    (is (= 16003 (store-common-prefix one one)))))

(defmacro with-lazy-file ((path text) &body body)
  "Do BODY with PATH the path of a file that holds TEXT, which is
read in pieces, as it is larger than the size *LAZY-SIZE* is made."
  `(with-temp-tree (root '("big.txt"))
     (let ((,path (tree-path root "big.txt"))
           (*lazy-size* 1000))
       (with-open-file (out ,path :direction :output :if-exists :supersede
                                  :external-format :utf-8)
         (write-string ,text out))
       ,@body)))

(defun leaf-states (store)
  "Return, for each leaf of STORE, true when it points into a file."
  (let ((states '()))
    (yogi/core/text::map-leaves
     (lambda (leaf)
       (push (null (yogi/core/text::leaf-text leaf)) states))
     (yogi/core/text::rope-root store))
    (nreverse states)))

(test a-large-file-is-not-read-in-whole
  "The leaves of a large file point into it, and are read when asked for,
and the text is what the file holds, with letters that take more bytes."
  (let ((text (with-output-to-string (out)
                (dotimes (i 3000)
                  (format out "line ~D caf~C ~C~%" i (code-char 233)
                          (code-char 955))))))
    (with-lazy-file (path text)
      (let ((store (load-text-store path)))
        (is (every #'identity (leaf-states store)))
        (is (< 1 (length (leaf-states store))))
        (is (= (length text) (store-length store)))
        (is (valid-p store))
        (is (string= (subseq text 5000 9000)
                     (store-string store 5000 9000)))
        (is (= (count #\Newline text) (1- (store-line-count store))))
        (is (= (store-longest-line (make-string-store text))
               (store-longest-line store)))
        (is (string= text (whole store)))))))

(test an-edited-leaf-is-text
  "A leaf that is changed holds its text, and the others still point into
the file."
  (let ((text (lines-text 3000)))
    (with-lazy-file (path text)
      (let ((store (load-text-store path)))
        (store-replace store 10000 10000 "NEW")
        (is (= 1 (count nil (leaf-states store))))
        (is (< 1 (count t (leaf-states store))))
        (is (string= (concatenate 'string (subseq text 0 10000) "NEW"
                                  (subseq text 10000))
                     (whole store)))
        (is (valid-p store))))))

(test a-large-file-that-is-not-text-is-refused
  "A large file with a NUL, or that is not UTF-8, signals when it is
opened."
  (with-lazy-file (path (lines-text 3000))
    (with-open-file (out path :direction :output :if-exists :append
                              :element-type '(unsigned-byte 8))
      (write-sequence #(65 0 66) out))
    (signals not-text-file (load-text-store path)))
  (with-lazy-file (path (lines-text 3000))
    (with-open-file (out path :direction :output :if-exists :append
                              :element-type '(unsigned-byte 8))
      (write-sequence #(255 254 253) out))
    (signals not-text-file (load-text-store path))))

(test a-file-replaced-while-open-is-still-read-as-it-was
  "A lazy text reads from the file it opened, even after another file is
put in its place, as a save does."
  (let ((text (lines-text 3000)))
    (with-lazy-file (path text)
      (let ((store (load-text-store path)))
        (yogi/core/files:write-text-file path "something else")
        (is (string= text (whole store)))))))

(test a-file-changed-in-place-is-told
  "Reading a leaf of a file that was changed where it is signals."
  (let ((text (lines-text 3000)))
    (with-lazy-file (path text)
      (let ((store (load-text-store path)))
        (with-open-file (out path :direction :output :if-exists :append)
          (write-string "more" out))
        (signals file-changed (whole store))))))

(test a-saved-text-reads-from-its-new-file
  "After a text is written, a store that read from the old file reads
from the new one, with the edits in it, and the text is the same."
  (let ((text (lines-text 3000)))
    (with-lazy-file (path text)
      (let ((store (load-text-store path)))
        (store-replace store 0 0 "FIRST")
        (store-replace store 20000 20010 "")
        (let* ((expected (whole store))
               (pieces (yogi/core/files:call-with-replacement-file
                        path (lambda (out) (store-write store out)))))
          (store-rebase store pieces path)
          (is (every #'identity (leaf-states store)))
          (is (= (store-longest-line (make-string-store expected))
                 (store-longest-line store)))
          (yogi/core/files:write-text-file path "overwritten later")
          (is (string= expected (whole store)))
          (is (valid-p store)))))))

(test a-small-file-is-read-in-whole
  "A file that is not large is read at once, so its leaves hold text."
  (with-temp-tree (root '("small.txt"))
    (let ((path (tree-path root "small.txt")))
      (yogi/core/files:write-text-file path "small")
      (let ((store (load-text-store path)))
        (is (notany #'identity (leaf-states store)))
        (is (string= "small" (whole store)))))))
