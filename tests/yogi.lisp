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
