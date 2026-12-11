(defpackage :yogi/tests/suite
  (:use :cl)
  (:import-from :fiveam
                #:def-suite)
  (:export #:suite
           #:base-suite
           #:view-suite)
  (:documentation "The test suites of yogi, one root and a child for each
part of the code."))

(in-package :yogi/tests/suite)


;;; Code:

(def-suite suite
  :description "All the tests of yogi.")

(def-suite base-suite
  :description "Files, directories and the browser, with no GTK."
  :in suite)

(def-suite view-suite
  :description "What the window shows, without opening one."
  :in suite)
