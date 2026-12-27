(defpackage :yogi-tests/yogi
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:is-true
                #:test)
  (:import-from :yogi-tests/suite
                #:suite)
  (:documentation "Tests for YOGI, the entry point."))

(in-package :yogi-tests/yogi)

(in-suite suite)


;;; Code:

(test start-location
  "The first argument is where to start, else the home directory."
  (is (string= "/tmp" (yogi::start-location '("/tmp"))))
  (is (string= (yogi/core/files:home-directory)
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

(defun count-matches (needle text)
  "Return how many times NEEDLE occurs in TEXT."
  (loop :for start := (search needle text)
          :then (search needle text :start2 (1+ start))
        :while start
        :count t))

(defun held-back (thunk)
  "Call THUNK and return its value and what was written on the error
output meanwhile."
  (let* ((text (make-string-output-stream))
         (value (let ((*error-output* text))
                  (funcall thunk))))
    (values value (get-output-stream-string text))))

(test guarded-passes-values
  "A guarded function takes its arguments and gives its value."
  (is (= 5 (funcall (yogi::guarded #'+) 2 3)))
  (is (equal '(1 2) (multiple-value-list
                     (funcall (yogi::guarded (lambda () (values 1 2))))))))

(test guarded-holds-back-errors
  "An error in a guarded function is written, not signaled, with the
backtrace, and the value is NIL."
  (multiple-value-bind (value text)
      (held-back (lambda ()
                   (funcall (yogi::guarded
                             (lambda () (error "locutus.txt broke"))))))
    (is (null value))
    (is (search "error held back: locutus.txt broke" text))
    (is (search "Backtrace" text))))

(test guarded-leaves-other-conditions
  "A warning passes through a guarded function, which is no error."
  (let ((seen nil))
    (handler-bind ((warning (lambda (c)
                              (setf seen t)
                              (muffle-warning c))))
      (is (eq :done (funcall (yogi::guarded
                              (lambda () (warn "careful") :done))))))
    (is-true seen)))

(test run-pending-survives-a-failing-job
  "A job that fails does not keep the jobs after it from running, and the
timer that calls RUN-PENDING goes on."
  (let ((seen '()))
    (setf yogi::*pending* '())
    (yogi::post-to-main (lambda () (error "locutus")))
    (yogi::post-to-main (lambda () (push :after seen)))
    (multiple-value-bind (value text) (held-back #'yogi::run-pending)
      (is (eq t value))
      (is (search "locutus" text)))
    (is (equal '(:after) seen))))

(test guard-callbacks-wraps-what-glib-calls
  "After GUARD-CALLBACKS, a function given to GLib to call, and so one
given twice, is guarded: it holds its errors back, once."
  (yogi::guard-callbacks)
  (yogi::guard-callbacks)
  (let* ((id (glib::put-object (lambda () (error "locutus idle"))))
         (function (glib::get-object id)))
    (unwind-protect
         (multiple-value-bind (value text) (held-back function)
           (is (null value))
           (is (= 1 (count-matches "error held back" text))))
      (bt:with-lock-held (glib::*objects-lock*)
        (remhash id glib::*objects*)))))
