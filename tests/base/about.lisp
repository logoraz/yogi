(defpackage :yogi/tests/base/about
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/about
                #:lisp-description
                #:yogi-version)
  (:documentation "Tests for YOGI/BASE/ABOUT."))

(in-package :yogi/tests/base/about)

(in-suite base-suite)


;;; Code:

(test version-is-the-one-of-the-system
  "The version is a string of numbers and dots, the one of the system."
  (is (string= (asdf:component-version (asdf:find-system :yogi))
               (yogi-version)))
  (is (every (lambda (char) (or (digit-char-p char) (char= char #\.)))
             (yogi-version))))

(test lisp-is-named-with-its-version
  "The description holds the name and the version of the implementation."
  (is (search (lisp-implementation-type) (lisp-description)))
  (is (search (lisp-implementation-version) (lisp-description))))
