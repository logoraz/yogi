(defpackage :yogi-tests/core/result
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-name
                #:special-buffer-p)
  (:import-from :yogi/core/result
                #:open-result-buffer
                #:result-buffer-current
                #:result-buffer-matches
                #:step-result-current)
  (:documentation "Tests for YOGI/CORE/RESULT."))

(in-package :yogi-tests/core/result)

(in-suite core-suite)


;;; Code:

(test a-result-buffer-is-special-and-kept-once-for-a-file
  "A file that a search found is one special buffer, which a second search
of the same file gives its new matches and the first of them."
  (let ((*buffers* '()))
    (let ((buffer (open-result-buffer "/tmp/locutus.lisp"
                                      '((1 0 3) (4 2 5)))))
      (is (eq :result (buffer-kind buffer)))
      (is (special-buffer-p buffer))
      (is (equal "locutus.lisp" (buffer-name buffer)))
      (step-result-current buffer 1)
      (is (= 1 (result-buffer-current buffer)))
      (is (eq buffer (open-result-buffer "/tmp/locutus.lisp"
                                         '((9 1 2)))))
      (is (equal '((9 1 2)) (result-buffer-matches buffer)))
      (is (= 0 (result-buffer-current buffer)))
      (is (= 1 (length *buffers*))))))

(test the-current-match-goes-round
  "The next match after the last is the first, and the one before the
first is the last."
  (let ((*buffers* '()))
    (let ((buffer (open-result-buffer "/tmp/locutus.lisp"
                                      '((1 0 3) (4 2 5) (7 0 1)))))
      (is (= 2 (step-result-current buffer -1)))
      (is (= 0 (step-result-current buffer 1)))
      (is (= 1 (step-result-current buffer 1))))))

(test a-file-without-matches-has-no-current-match
  "Stepping in a file with no matches does nothing."
  (let ((*buffers* '()))
    (let ((buffer (open-result-buffer "/tmp/locutus.lisp" '())))
      (is (null (step-result-current buffer 1)))
      (is (= 0 (result-buffer-current buffer))))))
