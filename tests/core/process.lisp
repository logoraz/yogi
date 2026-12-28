(defpackage :yogi-tests/core/process
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/process
                #:*program*
                #:disable-doas
                #:doas-active-p
                #:doas-output
                #:enable-doas
                #:run-doas
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:job-running-p
                #:job-status
                #:job-wait
                #:run-on-main
                #:start-job)
  (:import-from :yogi/core/files
                #:perform)
  (:documentation "Tests for background jobs and running commands as root.

Tests for YOGI/CORE/PROCESS, with a stand-in for doas
that asks for a password on the terminal as the real one does.

Tests for YOGI/CORE/PROCESS."))

(in-package :yogi-tests/core/process)

;;; Doas

(in-suite core-suite)


;;; Code:

(defparameter *script*
  "#!/bin/sh
# A doas that wants the password locutus, asked for on the terminal.
[ \"$1\" = \"--\" ] && shift
printf 'doas (locutus@host) password: ' > /dev/tty
stty -echo < /dev/tty
read -r word < /dev/tty
stty echo < /dev/tty
printf '\\n' > /dev/tty
if [ \"$word\" != \"locutus\" ]; then
  echo 'doas: Authentication failed' >&2
  exit 1
fi
exec \"$@\"
"
  "The text of the stand-in for doas.")

(defmacro with-stand-in ((directory) &body body)
  "Run BODY with doas stood in for by a script in DIRECTORY, a temporary
directory, and doas off before and after."
  `(with-temp-tree (,directory '(("bin") ("work" ("a.txt" . "alpha"))))
     (let ((script (tree-path ,directory "bin/doas")))
       (with-open-file (out script :direction :output)
         (write-string *script* out))
       (sb-posix:chmod script #o755)
       (let ((*program* script))
         (disable-doas)
         (unwind-protect (progn ,@body)
           (disable-doas))))))

(test doas-is-off-to-begin-with
  "Nothing is done as root until a password was taken."
  (disable-doas)
  (is (not (doas-active-p)))
  (is (null (doas-output (list "true")))))

(test doas-takes-the-right-password
  "The right password turns doas on and a command runs through it."
  (with-stand-in (directory)
    (is (null (enable-doas "locutus")))
    (is (doas-active-p))
    (multiple-value-bind (status text)
        (doas-output (list "sh" "-c" "echo out; echo err >&2; exit 3"))
      (is (eql 3 status))
      (is (string= (format nil "out~%err") text)))
    (is (null (run-doas (list "true"))))))

(test doas-refuses-the-wrong-password
  "A wrong password says why, and leaves doas off."
  (with-stand-in (directory)
    (is (string= "doas: Authentication failed" (enable-doas "borg")))
    (is (not (doas-active-p)))))

(test doas-turns-off
  "Turning doas off forgets the password."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (disable-doas)
    (is (not (doas-active-p)))
    (is (null (doas-output (list "true"))))))

(test doas-reports-a-failure
  "A command that fails is reported with what it wrote."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (is (search "No such file"
                (run-doas (list "ls" "--" "/no/such/place"))))))

(test doas-runs-file-operations
  "A copy is done through doas when it is on."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (multiple-value-bind (done failed)
        (perform :copy (list (tree-path directory "work/a.txt"))
                 (tree-path directory "bin"))
      (is (= 1 (length done)))
      (is (null failed))
      (is (probe-file (tree-path directory "bin/a.txt"))))))

;;; Jobs

(in-suite core-suite)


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
        (old yogi/core/process:*dispatcher*))
    (unwind-protect
         (let ((job (progn
                      (setf yogi/core/process:*dispatcher*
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
      (setf yogi/core/process:*dispatcher* old))))

(test run-on-main-hands-the-function-to-the-dispatcher
  "A function given to RUN-ON-MAIN is not called where it is asked, but
handed to the dispatcher, which runs it where it likes."
  (let ((queue '())
        (ran nil)
        (old yogi/core/process:*dispatcher*))
    (unwind-protect
         (progn
           (setf yogi/core/process:*dispatcher*
                 (lambda (thunk) (push thunk queue)))
           (is (null (run-on-main (lambda () (setf ran t)))))
           (is (null ran))
           (is (= 1 (length queue)))
           (funcall (first queue))
           (is (eq t ran)))
      (setf yogi/core/process:*dispatcher* old))))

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
