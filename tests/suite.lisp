(defpackage :yogi-tests/suite
  (:use :cl)
  (:import-from :fiveam
                #:def-suite)
  (:export #:suite
           #:core-suite
           #:library-suite
           #:workbench-suite)
  (:documentation "The test suites of yogi, one root and a child for each
part of the code."))

(in-package :yogi-tests/suite)


;;; Code:

(def-suite suite
  :description "All the tests of yogi.")

(def-suite core-suite
  :description "Files, directories and the browser, with no GTK."
  :in suite)

(def-suite library-suite
  :description "Matrices, paths and the canvas, with no yogi in them."
  :in suite)

(def-suite workbench-suite
  :description "What the window shows, without opening one."
  :in suite)
