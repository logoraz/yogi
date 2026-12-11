(defpackage :yogi/tests/harness/env
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:export #:with-environment)
  (:documentation "Sets an environment variable for a test, and puts it
back afterwards."))

(in-package :yogi/tests/harness/env)


;;; Code:

(defmacro with-environment ((name value) &body body)
  "Run BODY with the environment variable NAME set to VALUE, or unset
when VALUE is NIL, and put it back as it was afterwards."
  `(let ((old (psx:getenv ,name)))
     (if ,value
         (psx:setenv ,name ,value 1)
         (psx:unsetenv ,name))
     (unwind-protect (progn ,@body)
       (if old
           (psx:setenv ,name old 1)
           (psx:unsetenv ,name)))))
