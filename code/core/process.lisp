(defpackage :yogi/core/process
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:export #:*program*
           #:doas-active-p
           #:enable-doas
           #:disable-doas
           #:doas-output
           #:run-doas
           #:*dispatcher*
           #:run-on-main
           #:job
           #:job-name
           #:job-status
           #:job-running-p
           #:job-cancelled-p
           #:job-cancel
           #:job-wait
           #:job-post
           #:running-jobs
           #:start-job)
  (:documentation "Work apart from the main thread: background jobs, and
commands run as root.

Doing things as root with doas, the way the sudo
extension of Emacs does for dired.

ENABLE-DOAS takes the password of the user and checks it. From then on
DOAS-ACTIVE-P is true, and the file operations run their programs
through RUN-DOAS, which asks doas to run them as root, until
DISABLE-DOAS forgets the password again.

doas reads its password from the terminal of the process, not from its
input, so it is run on a terminal of its own that this program holds
the other end of: setsid makes that terminal the one doas sees, and the
password is typed into it when doas asks. The password is kept in
memory only, and is wiped by DISABLE-DOAS.

Work that goes on in the background, with no GTK in
sight, so that the window does not wait for it.

A job runs a function on a thread of its own. What the function finds is
not used there: it is handed over, a piece at a time or all at once, to
the functions the job was started with, and those are called through
*DISPATCHER*, which the window sets to run them on its own thread, the
only one that may touch a widget. A job that was cancelled hands over
nothing more, even what was already on its way, so an answer that came
late cannot cover a newer one."))

(in-package :yogi/core/process)

;;; Doas

(defvar *program* "doas"
  "The program that runs a command as root.")

(defvar *launcher* '("setsid" "-c" "-w")
  "The command that gives what it runs a terminal of its own, which is
the standard input of it, to be its controlling terminal, and waits for
it so that the exit status is the one of the program.")

(defvar *password* nil
  "The password that is typed when doas asks for one, or NIL when doas is
not on.")

(defvar *prompt-wait* 0.01
  "The seconds to wait before looking for more output of doas again.")

(defun doas-active-p ()
  "True when file operations are to be done as root."
  (and *password* t))

(defun wipe (password)
  "Write over the characters of PASSWORD, so that it does not stay in
memory longer than it is needed."
  (when password
    (fill password #\nul)))

(defun disable-doas ()
  "Forget the password, so that file operations are done as the user
again."
  (let ((password *password*))
    (setf *password* nil)
    (wipe password)))

(defun read-available (stream)
  "Return what can be read from STREAM now, a terminal, without waiting,
and true as the second value when there is no more to come."
  (with-output-to-string (out)
    (loop
      (let ((char (handler-case (read-char-no-hang stream nil :eof)
                    (error () :eof))))
        (cond ((null char)
               (return))
              ((eq char :eof)
               (return-from read-available
                 (values (get-output-stream-string out) t)))
              (t
               (write-char char out)))))))

(defun prompt-p (text)
  "True when TEXT, what doas has written since the last line, ends in
the question for the password."
  (let ((trimmed (string-right-trim '(#\space) text)))
    (and (plusp (length trimmed))
         (char= (char trimmed (1- (length trimmed))) #\:)
         (search "assword" text))))

(defun clean (text)
  "Return TEXT with the carriage returns of the terminal taken out, and
the blank ends cut off."
  (string-trim '(#\space #\newline)
               (remove #\return text)))

(defun last-line (text start)
  "Return what TEXT holds after START and after the last line end."
  (let ((cut (position #\newline text :start start :from-end t)))
    (subseq text (if cut (1+ cut) start))))

(defun type-password (stream password)
  "Type PASSWORD, and the end of the line, into STREAM."
  (write-string password stream)
  (write-char #\newline stream)
  (finish-output stream))

(defun run-on-terminal (command password)
  "Run COMMAND, a list of a program and its arguments, as root through
doas. Type PASSWORD when asked. Return the exit status, and what the
program wrote after the password was taken, which is the standard output
and the error output of it together. Asked for the password a second
time, give up with the status 1: it was wrong."
  (let* ((process (sb-ext:run-program
                   (first *launcher*)
                   (append (rest *launcher*) (list *program* "--") command)
                   :search t :pty t :wait nil
                   :input nil :output nil :error nil))
         (stream (sb-ext:process-pty process))
         (text (make-array 0 :element-type 'character :adjustable t
                             :fill-pointer 0))
         (mark nil))
    (unwind-protect
         (loop
           (multiple-value-bind (chunk eof) (read-available stream)
             (loop :for char :across chunk
                   :do (vector-push-extend char text))
             (when (and (plusp (length chunk))
                        (prompt-p (last-line text (or mark 0))))
               (cond (mark
                      (sb-ext:process-kill process 15)
                      (return (values 1 "Authentication failed")))
                     (t
                      (setf mark (length text))
                      (type-password stream password))))
             (when (or eof (not (sb-ext:process-alive-p process)))
               (let ((rest (read-available stream)))
                 (loop :for char :across rest
                       :do (vector-push-extend char text)))
               (sb-ext:process-wait process)
               (return (values (sb-ext:process-exit-code process)
                               (clean (subseq text (or mark 0))))))
             (when (zerop (length chunk))
               (sleep *prompt-wait*))))
      (ignore-errors (sb-ext:process-close process)))))

(defun doas-output (command)
  "Run COMMAND, a list of a program and its arguments, as root. Return
the exit status and what it wrote, or NIL and the reason when it could
not be run, or doas is not on."
  (let ((password (and *password* (copy-seq *password*))))
    (if (null password)
        (values nil "doas is not on")
        (unwind-protect
             (handler-case (run-on-terminal command password)
               (error (condition)
                 (values nil (princ-to-string condition))))
          (wipe password)))))

(defun run-doas (command)
  "Run COMMAND as root. Return NIL when it worked, else the message that
says why it did not."
  (multiple-value-bind (status text) (doas-output command)
    (cond ((eql status 0)
           nil)
          ((string= text "")
           (format nil "~A failed" (first command)))
          (t
           text))))

(defun enable-doas (password)
  "Turn doas on, with PASSWORD, after checking that it lets a command
run. Return NIL when it worked, else the reason it did not, and then doas
stays off."
  (disable-doas)
  (setf *password* (copy-seq password))
  (let ((problem (run-doas (list "true"))))
    (when problem
      (disable-doas))
    problem))

;;; Jobs

(defvar *dispatcher* #'funcall
  "The function that runs a thunk where the results of jobs are used. It
calls the thunk where it is, which is right for a program with no window
and for tests. The window sets it to run the thunk on its main thread.")

(defun run-on-main (function)
  "Have FUNCTION called, with no arguments, where the results of jobs are
used: the main thread, in a window. This is safe from any thread, as
GLib is not called, and it is how a thread asks for something to be
done to a widget. Return NIL."
  (funcall *dispatcher* function)
  nil)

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

(defvar *jobs* '()
  "The jobs that were started and that were not found over yet.")

(defun running-jobs ()
  "Return the jobs that are running, the first started first. The jobs
that are over are forgotten here."
  (setf *jobs* (remove-if-not #'job-running-p *jobs*))
  (reverse *jobs*))

(defun start-job (work &key (name "job") on-result on-done on-error)
  "Run WORK, a function of the job, on a thread of its own, and return
the job. WORK may call JOB-POST to hand over pieces, which go to
ON-RESULT, a function of one argument. What WORK returns goes to
ON-DONE, a function of one argument, and when it signals an error that
goes to ON-ERROR, a function of the condition. All three are called
where *DISPATCHER* says, and none of them after the job was cancelled."
  (let ((job (%make-job :name name :on-result on-result)))
    (setf *jobs* (remove-if-not #'job-running-p *jobs*))
    (push job *jobs*)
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
