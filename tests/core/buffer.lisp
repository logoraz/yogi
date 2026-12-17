(defpackage :yogi/tests/core/buffer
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
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-mode
                #:buffer-label
                #:buffer-name
                #:buffer-busy-p
                #:buffer-status
                #:find-buffer
                #:find-text-buffer
                #:log-message
                #:make-directory-buffer
                #:make-messages-buffer
                #:make-scratch-buffer
                #:make-search-buffer
                #:make-special-buffer
                #:make-text-buffer
                #:neighbor-buffer
                #:notify-buffers
                #:messages-lines
                #:not-text-file
                #:read-text-file
                #:register-buffer
                #:run-buffer-job
                #:search-buffer-hits
                #:search-buffer-query
                #:start-search
                #:text-buffer-modified-p
                #:text-buffer-path
                #:the-messages-buffer
                #:the-scratch-buffer
                #:unregister-buffer
                #:watch-buffers
                #:watch-messages
                #:write-text-file)
  (:import-from :yogi/core/process
                #:job-cancelled-p
                #:job-wait)
  (:import-from :yogi/core/files
                #:hit-name)
  (:documentation "Tests for YOGI/CORE/BUFFER."))

(in-package :yogi/tests/core/buffer)

;;; Code:

(in-suite core-suite)

(test kinds
  "Each sort of buffer says what it is."
  (is (eq :directory (buffer-kind (make-directory-buffer "d" nil))))
  (is (eq :text (buffer-kind (make-text-buffer "/tmp/a.lisp"))))
  (is (eq :messages (buffer-kind (make-messages-buffer))))
  (is (eq :special (buffer-kind (make-special-buffer "favorites")))))

(test scratch-buffer-is-text-with-no-file
  "The scratch buffer is a text that is in no file, until it is saved
to one, and no search for a file finds it."
  (let ((*buffers* '()))
    (let ((scratch (the-scratch-buffer)))
      (is (eq :text (buffer-kind scratch)))
      (is (string= "*scratch*" (buffer-name scratch)))
      (is (null (text-buffer-path scratch)))
      (is (string= "Not in a file" (buffer-label scratch)))
      (is (eq scratch (the-scratch-buffer)))
      (is (null (find-text-buffer "/tmp/a.lisp")))
      (is (typep (make-scratch-buffer) 'yogi/core/buffer:scratch-buffer)))))

(test buffer-mode-is-told-by-the-file
  "The scratch buffer is Lisp Interaction, a Lisp file is Lisp, and any
other text is Text."
  (let ((*buffers* '()))
    (is (string= "Lisp Interaction" (buffer-mode (the-scratch-buffer))))
    (is (string= "Lisp" (buffer-mode (make-text-buffer "/tmp/a.lisp"))))
    (is (string= "Text" (buffer-mode (make-text-buffer "/tmp/a.txt"))))))

(test neighbor-buffer-goes-round
  "The next and the previous buffer wrap at the ends, and a buffer that
is not in the list gives the first, or the last going back."
  (let ((list '(a b c)))
    (is (eq 'b (neighbor-buffer list 'a 1)))
    (is (eq 'a (neighbor-buffer list 'c 1)))
    (is (eq 'c (neighbor-buffer list 'a -1)))
    (is (eq 'a (neighbor-buffer list 'x 1)))
    (is (eq 'c (neighbor-buffer list 'x -1)))
    (is (null (neighbor-buffer '() 'a 1)))))

(test text-buffer-is-named-for-its-file
  "A text buffer is called by the last part of its path, unless named."
  (is (string= "a.lisp" (buffer-name (make-text-buffer "/tmp/a.lisp"))))
  (is (string= "x" (buffer-name (make-text-buffer "/tmp/a.lisp" "x")))))

(test registered-buffers-have-unique-names
  "A name that is taken gets a number, and buffers are found by name."
  (let ((*buffers* '()))
    (let ((one (register-buffer (make-text-buffer "/a/x.lisp")))
          (two (register-buffer (make-text-buffer "/b/x.lisp"))))
      (is (string= "x.lisp" (buffer-name one)))
      (is (string= "x.lisp<2>" (buffer-name two)))
      (is (eq two (find-buffer "x.lisp<2>")))
      (is (eq two (find-text-buffer "/b/x.lisp")))
      (is (null (find-text-buffer "/c/x.lisp")))
      (unregister-buffer one)
      (is (equal (list two) *buffers*)))))

(test messages-keep-lines-in-order
  "Lines are kept oldest first, and watchers hear each one."
  (let ((buffer (make-messages-buffer))
        (heard '()))
    (watch-messages buffer (lambda (line) (push line heard)))
    (log-message buffer "one")
    (is (equal '("two" "three") (log-message buffer
                                             (format nil "two~%three"))))
    (is (equal '("one" "two" "three") (messages-lines buffer)))
    (is (equal '("three" "two" "one") heard))))

(test messages-keep-only-the-limit
  "The oldest lines go when there are more than the limit."
  (let ((buffer (make-messages-buffer "*messages*" 2)))
    (dolist (text '("a" "b" "c"))
      (log-message buffer text))
    (is (equal '("b" "c") (messages-lines buffer)))))

(test text-files-round-trip
  "Text with non-ASCII letters is written and read back as it was, and
the file keeps its mode."
  (with-temp-tree (root '("a.txt"))
    (let ((path (tree-path root "a.txt"))
          (text (format nil "caf~C~%two" (code-char 233))))
      (sb-posix:chmod path #o640)
      (write-text-file path text)
      (is (string= text (read-text-file path)))
      (is (= #o640 (logand #o7777
                           (sb-posix:stat-mode (sb-posix:stat path))))))))

(test binary-files-are-not-text
  "A file with a NUL, or bytes that are not UTF-8, is not read."
  (with-temp-tree (root '("a.bin" "b.bin"))
    (let ((one (tree-path root "a.bin"))
          (two (tree-path root "b.bin")))
      (with-open-file (out one :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
        (write-sequence #(65 0 66) out))
      (with-open-file (out two :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
        (write-sequence #(255 254 253) out))
      (signals not-text-file (read-text-file one))
      (signals not-text-file (read-text-file two)))))

(test labels-say-what-a-buffer-holds
  "A text is labelled by its path, with a * once it was changed."
  (let ((buffer (make-text-buffer "/tmp/a.lisp")))
    (is (string= "/tmp/a.lisp" (buffer-label buffer)))
    (setf (text-buffer-modified-p buffer) t)
    (is (string= "/tmp/a.lisp*" (buffer-label buffer))))
  (is (string= "*messages*" (buffer-label (make-messages-buffer)))))

(test the-messages-buffer-is-opened-once
  "There is one messages buffer, however often it is asked for."
  (let ((*buffers* '()))
    (let ((buffer (the-messages-buffer)))
      (is (eq buffer (the-messages-buffer)))
      (is (equal (list buffer) *buffers*)))))

(test watchers-hear-of-buffers-opened-and-closed
  "A watcher is called when a buffer is registered, unregistered, or the
buffers are said to have changed."
  (let ((*buffers* '())
        (yogi/core/buffer::*buffer-watchers* '())
        (count 0))
    (watch-buffers (lambda () (incf count)))
    (let ((buffer (register-buffer (make-text-buffer "/tmp/a.lisp"))))
      (is (= 1 count))
      (notify-buffers)
      (is (= 2 count))
      (unregister-buffer buffer)
      (is (= 3 count)))))

(test a-buffer-has-no-work-at-first
  "A buffer is idle until work is started for it."
  (let ((buffer (make-text-buffer "/tmp/a.lisp")))
    (is (eq :idle (buffer-status buffer)))
    (is (not (buffer-busy-p buffer)))))

(test starting-work-cancels-the-work-before
  "A buffer has one job at a time: starting another cancels the one
that was going on, and tells the buffers when it is over."
  (let ((told 0)
        (buffer (make-text-buffer "/tmp/a.lisp"))
        (done '())
        (old yogi/core/buffer::*buffer-watchers*))
    (unwind-protect
         (progn
           (setf yogi/core/buffer::*buffer-watchers*
                 (list (lambda () (incf told))))
           (let ((first (run-buffer-job
                         buffer
                         (lambda (job)
                           (loop :until (job-cancelled-p job)
                                 :do (sleep 0.001))
                           :first)
                         :on-done (lambda (value) (push value done)))))
             (is (buffer-busy-p buffer))
             (let ((second (run-buffer-job
                            buffer
                            (lambda (job) (declare (ignore job)) :second)
                            :on-done (lambda (value)
                                       (push value done)))))
               (job-wait first)
               (job-wait second)
               (is (job-cancelled-p first))
               (is (equal '(:second) done))
               (is (eq :done (buffer-status buffer)))
               (is (= 1 told)))))
      (setf yogi/core/buffer::*buffer-watchers* old))))

(test search-buffer-collects-hits
  "A search fills the buffer with what it found, the best first."
  (with-temp-tree (root '("alpha.txt" "beta.txt" ("sub" . ("alpha2.txt"))))
    (let ((buffer (make-search-buffer root)))
      (job-wait (start-search buffer "alpha"))
      (is (equal '("alpha.txt" "sub/alpha2.txt")
                 (mapcar #'hit-name (search-buffer-hits buffer))))
      (is (string= "alpha" (search-buffer-query buffer)))
      (is (eq :done (buffer-status buffer))))))

(test a-new-search-drops-the-old-hits
  "Starting a search again begins from nothing."
  (with-temp-tree (root '("alpha.txt" "beta.txt"))
    (let ((buffer (make-search-buffer root)))
      (job-wait (start-search buffer "alpha"))
      (job-wait (start-search buffer "beta"))
      (is (equal '("beta.txt")
                 (mapcar #'hit-name (search-buffer-hits buffer)))))))

(test search-buffer-label-names-root-and-query
  "The label of a search says where, and for what."
  (let ((buffer (make-search-buffer "/tmp")))
    (is (eq :search (buffer-kind buffer)))
    (is (string= "/tmp" (buffer-label buffer)))))
