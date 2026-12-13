(defpackage :yogi/tests/base/buffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:find-buffer
                #:find-text-buffer
                #:log-message
                #:make-directory-buffer
                #:make-messages-buffer
                #:make-special-buffer
                #:make-text-buffer
                #:notify-buffers
                #:messages-lines
                #:not-text-file
                #:read-text-file
                #:register-buffer
                #:text-buffer-modified-p
                #:text-buffer-path
                #:the-messages-buffer
                #:unregister-buffer
                #:watch-buffers
                #:watch-messages
                #:write-text-file)
  (:documentation "Tests for YOGI/BASE/BUFFER."))

(in-package :yogi/tests/base/buffer)

(in-suite base-suite)

(test kinds
  "Each sort of buffer says what it is."
  (is (eq :directory (buffer-kind (make-directory-buffer "d" nil))))
  (is (eq :text (buffer-kind (make-text-buffer "/tmp/a.lisp"))))
  (is (eq :messages (buffer-kind (make-messages-buffer))))
  (is (eq :special (buffer-kind (make-special-buffer "favorites")))))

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
        (yogi/base/buffer::*buffer-watchers* '())
        (count 0))
    (watch-buffers (lambda () (incf count)))
    (let ((buffer (register-buffer (make-text-buffer "/tmp/a.lisp"))))
      (is (= 1 count))
      (notify-buffers)
      (is (= 2 count))
      (unregister-buffer buffer)
      (is (= 3 count)))))
