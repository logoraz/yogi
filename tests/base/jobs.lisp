(defpackage :yogi/tests/base/jobs
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/jobs
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:job-running-p
                #:job-status
                #:job-wait
                #:start-job)
  (:documentation "Tests for YOGI/BASE/JOBS."))

(in-package :yogi/tests/base/jobs)

(in-suite base-suite)


;;; Code:

(test job-hands-over-its-value
  "What the work returns goes to the done function, and the job is
done."
  (let* ((seen '())
         (job (start-job (lambda (job) (declare (ignore job)) 42)
                         :on-done (lambda (value) (push value seen)))))
    (job-wait job)
    (is (equal '(42) seen))
    (is (eq :done (job-status job)))
    (is (not (job-running-p job)))))

(test job-posts-pieces-in-order
  "The pieces the work posts arrive in order, before the end."
  (let* ((seen '())
         (job (start-job (lambda (job)
                           (dotimes (i 3) (job-post job i))
                           :end)
                         :on-result (lambda (piece) (push piece seen))
                         :on-done (lambda (value) (push value seen)))))
    (job-wait job)
    (is (equal '(0 1 2 :end) (reverse seen)))))

(test job-error-goes-to-error-function
  "An error in the work is handed over, not thrown at the program."
  (let* ((seen nil)
         (job (start-job (lambda (job)
                           (declare (ignore job))
                           (error "boom"))
                         :on-error (lambda (condition)
                                     (setf seen condition)))))
    (job-wait job)
    (is (typep seen 'error))
    (is (eq :failed (job-status job)))))

(test cancelled-job-hands-over-nothing
  "A job that was cancelled before the dispatcher ran its results gets
none of them used, though the work went on."
  (let ((seen '())
        (queue '())
        (old yogi/base/jobs:*dispatcher*))
    (unwind-protect
         (let ((job (progn
                      (setf yogi/base/jobs:*dispatcher*
                            (lambda (thunk) (push thunk queue)))
                      (start-job (lambda (job)
                                   (job-post job :late)
                                   :value)
                                 :on-result (lambda (piece)
                                              (push piece seen))
                                 :on-done (lambda (value)
                                            (push value seen))))))
           (job-wait job)
           (job-cancel job)
           (dolist (thunk (reverse queue))
             (funcall thunk))
           (is (null seen))
           (is (job-cancelled-p job))
           (is (eq :cancelled (job-status job))))
      (setf yogi/base/jobs:*dispatcher* old))))

(test cancelling-a-finished-job-does-nothing
  "A job that is over keeps its status."
  (let ((job (start-job (lambda (job) (declare (ignore job)) 1))))
    (job-wait job)
    (job-cancel job)
    (is (eq :done (job-status job)))))

(test work-sees-cancellation
  "The work can look whether it was cancelled, and stop."
  (let* ((stopped nil)
         (job (start-job (lambda (job)
                           (loop :until (job-cancelled-p job)
                                 :do (sleep 0.001))
                           (setf stopped t)))))
    (job-cancel job)
    (job-wait job)
    (is (eq t stopped))))
