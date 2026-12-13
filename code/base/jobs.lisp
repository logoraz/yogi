(defpackage :yogi/base/jobs
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:export #:*dispatcher*
           #:job
           #:job-name
           #:job-status
           #:job-running-p
           #:job-cancelled-p
           #:job-cancel
           #:job-wait
           #:job-post
           #:start-job)
  (:documentation "Work that goes on in the background, with no GTK in
sight, so that the window does not wait for it.

A job runs a function on a thread of its own. What the function finds is
not used there: it is handed over, a piece at a time or all at once, to
the functions the job was started with, and those are called through
*DISPATCHER*, which the window sets to run them on its own thread, the
only one that may touch a widget. A job that was cancelled hands over
nothing more, even what was already on its way, so an answer that came
late cannot cover a newer one."))

(in-package :yogi/base/jobs)


;;; Code:

(defvar *dispatcher* #'funcall
  "The function that runs a thunk where the results of jobs are used. It
calls the thunk where it is, which is right for a program with no window
and for tests. The window sets it to run the thunk on its main thread.")

(defstruct (job (:copier nil) (:constructor %make-job))
  "A piece of work in the background. STATUS is :RUNNING until it is
over, and then :DONE, :FAILED or :CANCELLED. THREAD is the thread it
runs on, and ON-RESULT the function that gets the pieces it posts."
  (name "job" :type string :read-only t)
  (status :running :type (member :running :done :failed :cancelled))
  (cancelled-p nil)
  (on-result nil)
  (thread nil))

(defun job-running-p (job)
  "True while JOB has not finished, failed or been cancelled."
  (eq (job-status job) :running))

(defun job-cancel (job)
  "Tell JOB to stop. The function it runs should look at JOB-CANCELLED-P
now and then and return when it is true; what it finds after this is
not handed over. Nothing happens to a job that is over. Return JOB."
  (when (job-running-p job)
    (setf (job-cancelled-p job) t
          (job-status job) :cancelled))
  job)

(defun job-wait (job)
  "Wait until the thread of JOB has returned and what it handed over has
been called, if the dispatcher calls it where it is. Return JOB."
  (when (job-thread job)
    (bt2:join-thread (job-thread job)))
  job)

(defun deliver (job function &rest arguments)
  "Have FUNCTION called with ARGUMENTS where results are used, unless JOB
was cancelled by the time it gets there. Nothing is done when FUNCTION
is NIL."
  (when function
    (funcall *dispatcher*
             (lambda ()
               (unless (job-cancelled-p job)
                 (apply function arguments))
               nil))))

(defun job-post (job value)
  "Hand VALUE, a piece of what JOB finds, to its result function. This
is for the function that JOB runs; the result is used on the main thread."
  (deliver job (job-on-result job) value))

(defun finish (job status function &rest arguments)
  "Set the status of JOB to STATUS, where results are used, and call
FUNCTION with ARGUMENTS, unless JOB was cancelled by then."
  (funcall *dispatcher*
           (lambda ()
             (unless (job-cancelled-p job)
               (setf (job-status job) status)
               (when function
                 (apply function arguments)))
             nil)))

(defun start-job (work &key (name "job") on-result on-done on-error)
  "Run WORK, a function of the job, on a thread of its own, and return
the job. WORK may call JOB-POST to hand over pieces, which go to
ON-RESULT, a function of one argument. What WORK returns goes to
ON-DONE, a function of one argument, and when it signals an error that
goes to ON-ERROR, a function of the condition. All three are called
where *DISPATCHER* says, and none of them after the job was cancelled."
  (let ((job (%make-job :name name :on-result on-result)))
    (setf (job-thread job)
          (bt2:make-thread
           (lambda ()
             (handler-case
                 (let ((value (funcall work job)))
                   (finish job :done on-done value))
               (error (condition)
                 (finish job :failed on-error condition))))
           :name (format nil "yogi ~A" name)))
    job))
