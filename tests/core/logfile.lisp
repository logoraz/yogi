(defpackage :yogi-tests/core/logfile
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:log-message
                #:make-messages-buffer)
  (:import-from :yogi/core/logfile
                #:*log-keep*
                #:*log-limit*
                #:capture-errors
                #:log-file
                #:rotate-log
                #:start-logging
                #:write-log)
  (:documentation "Tests for YOGI/CORE/LOGFILE."))

(in-package :yogi-tests/core/logfile)

;;; Code:

(in-suite core-suite)

(defun file-text (path)
  "Return what is in the file PATH, or NIL when there is none."
  (with-open-file (in path :if-does-not-exist nil :external-format :utf-8)
    (when in
      (let ((text (make-string (file-length in))))
        (subseq text 0 (read-sequence text in))))))

(defun put-text (path text)
  "Write TEXT to the file PATH, replacing what was there."
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(test the-place
  "The log is in the state directory."
  (with-temp-tree (root '())
    (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
      (is (string= (tree-path root "state" "yogi" "logs" "yogi.log")
                   (log-file))))))

(test lines-are-written
  "A line is added, after the time, to a file that is made if need be."
  (with-temp-tree (root '())
    (let ((file (tree-path root "yogi.log"))
          (time (encode-universal-time 5 4 3 2 1 2026)))
      (is (eq t (write-log "first" file time)))
      (is (eq t (write-log "second" file time)))
      (is (string= (format nil "2026-01-02 03:04:05 first~%~
                                2026-01-02 03:04:05 second~%")
                   (file-text file))))))

(test a-bad-place-is-no-error
  "A file that cannot be written is left alone."
  (with-temp-tree (root '())
    (is (null (write-log "lost" (tree-path root "none" "yogi.log"))))))

(test big-logs-are-put-aside
  "A log past the limit becomes the first of those put aside, the others
move up, and only *LOG-KEEP* are kept."
  (with-temp-tree (root '())
    (let ((file (tree-path root "yogi.log"))
          (*log-limit* 10)
          (*log-keep* 2))
      (put-text file "small")
      (is (null (rotate-log file)))
      (put-text file "aaaaaaaaaaaaaaaa")
      (is (rotate-log file))
      (is (null (file-text file)))
      (is (string= "aaaaaaaaaaaaaaaa" (file-text (tree-path root
                                                            "yogi.log.1"))))
      (put-text file "bbbbbbbbbbbbbbbb")
      (rotate-log file)
      (put-text file "cccccccccccccccc")
      (rotate-log file)
      (is (string= "cccccccccccccccc" (file-text (tree-path root
                                                            "yogi.log.1"))))
      (is (string= "bbbbbbbbbbbbbbbb" (file-text (tree-path root
                                                            "yogi.log.2"))))
      (is (null (file-text (tree-path root "yogi.log.3")))))))

(test messages-are-logged
  "What is said in the messages buffer reaches the file."
  (with-temp-tree (root '())
    (let ((file (tree-path root "yogi.log"))
          (buffer (make-messages-buffer "*log-test*")))
      (start-logging buffer file)
      (log-message buffer "hello")
      (is (search " hello" (file-text file))))))

(test errors-are-kept-in-a-file
  "What is written to the descriptor goes to the file, after a line that
says when yogi started; a terminal is left as it is."
  (with-temp-tree (root '())
    (let ((file (tree-path root "yogi.err"))
          (descriptor (sb-posix:open "/dev/null" sb-posix:o-wronly)))
      (unwind-protect
           (progn
             (is (equal file (capture-errors file descriptor)))
             (sb-unix:unix-write descriptor
                                 (sb-ext:string-to-octets "boom") 0 4)
             (let ((text (file-text file)))
               (is (search "--- yogi started" text))
               (is (search "boom" text))))
        (sb-posix:close descriptor)))))
