(defpackage :yogi/base/doas
  (:use :cl)
  (:export #:*program*
           #:doas-active-p
           #:enable-doas
           #:disable-doas
           #:doas-output
           #:run-doas)
  (:documentation "Doing things as root with doas, the way the sudo
extension of Emacs does for dired.

ENABLE-DOAS takes the password of the user and checks it. From then on
DOAS-ACTIVE-P is true, and the file operations run their programs
through RUN-DOAS, which asks doas to run them as root, until
DISABLE-DOAS forgets the password again.

doas reads its password from the terminal of the process, not from its
input, so it is run on a terminal of its own that this program holds
the other end of: setsid makes that terminal the one doas sees, and the
password is typed into it when doas asks. The password is kept in
memory only, and is wiped by DISABLE-DOAS."))

(in-package :yogi/base/doas)


;;; Code:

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
