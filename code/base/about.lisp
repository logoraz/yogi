(defpackage :yogi/base/about
  (:use :cl)
  (:export #:yogi-version
           #:lisp-description)
  (:documentation "What yogi can say about itself and what it runs on:
its version, which the system definition has, from data/version.sexp, and
the Lisp implementation that runs it, with its version."))

(in-package :yogi/base/about)


;;; Code:

(defun yogi-version ()
  "Return the version of yogi, as a string, or \"unknown\" when the
system is not known to ASDF, as in an image that was saved without it."
  (or (let ((system (asdf:find-system :yogi nil)))
        (and system (asdf:component-version system)))
      "unknown"))

(defun lisp-description ()
  "Return the Lisp implementation and its version, as \"SBCL 2.5.0\"."
  (format nil "~A ~A"
          (lisp-implementation-type)
          (lisp-implementation-version)))
