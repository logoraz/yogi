(defpackage :yogi/tests/yogi
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:suite)
  (:documentation "Tests for YOGI, the entry point."))

(in-package :yogi/tests/yogi)

(in-suite suite)


;;; Code:

(test start-location
  "The first argument is where to start, else the home directory."
  (is (string= "/tmp" (yogi::start-location '("/tmp"))))
  (is (string= (yogi/base/paths:home-directory)
               (yogi::start-location '()))))

(test jobs-hand-over-in-order
  "What jobs hand over is queued, and run in the order it came."
  (let ((seen '()))
    (setf yogi::*pending* '())
    (yogi::post-to-main (lambda () (push 1 seen)))
    (yogi::post-to-main (lambda () (push 2 seen)))
    (is (null seen))
    (is (eq t (yogi::run-pending)))
    (is (equal '(2 1) seen))
    (is (null yogi::*pending*))))
