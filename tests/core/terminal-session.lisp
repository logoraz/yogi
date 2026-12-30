(defpackage :yogi-tests/core/terminal-session
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/pty
                #:*launcher*
                #:fresh-environment)
  (:import-from :yogi/core/terminal
                #:terminal-screen-lines)
  (:import-from :yogi/core/terminal-session
                #:session-close
                #:session-problem
                #:session-program
                #:session-current-directory
                #:session-resize
                #:session-shell
                #:session-status
                #:session-wait
                #:session-write
                #:start-session
                #:with-session-terminal)
  (:documentation "Tests for YOGI/CORE/TERMINAL-SESSION."))

(in-package :yogi-tests/core/terminal-session)

;;; Code:

(in-suite core-suite)

(defun screen (session)
  "Return the lines of the screen of SESSION."
  (with-session-terminal (terminal session)
    (terminal-screen-lines terminal)))

(defun wait-for-line (session text)
  "Wait until a line of the screen of SESSION is TEXT. Return true when it
is."
  (loop :repeat 300
        :do (when (member text (screen session) :test #'string=)
              (return t))
            (sleep 0.01)))

(defun shell (script &rest keys)
  "Start a session that runs the shell script SCRIPT, with KEYS for
START-SESSION, and no setsid."
  (let ((*launcher* nil))
    (apply #'start-session :program "/bin/sh" :arguments (list "-c" script)
                           keys)))

(defmacro with-shell ((session script &rest keys) &body body)
  "Run BODY with SESSION a session that runs the shell script SCRIPT, with
KEYS for START-SESSION. At the end the program is hung up on and waited
for, so that no program and no thread that reads it outlives the test."
  `(let ((,session (shell ,script ,@keys)))
     (unwind-protect (progn ,@body)
       (session-close ,session)
       (session-wait ,session 5))))

(test a-program-writes-to-the-screen
  "What a program writes is on the screen, and its exit code is kept."
  (with-shell (session "printf 'hello\\n'; exit 3")
    (is (session-wait session))
    (is (eql 3 (session-status session)))
    (is (string= "hello" (first (screen session))))))

(test an-error-in-what-is-fed-does-not-end-the-reading
  "A chunk that the screen cannot take is dropped and noted, and what the
program writes after it is read, and its exit code is kept."
  (let ((failed nil))
    (sb-int:encapsulate
     'yogi/core/terminal:terminal-feed 'locutus
     (lambda (function terminal string)
       (if (and (not failed) (search "borg" string))
           (progn (setf failed t) (error "locutus"))
           (funcall function terminal string))))
    (unwind-protect
         (with-shell (session (format nil "printf 'borg\\n'; sleep 0.3; ~
                                           printf 'ok\\n'; exit 4"))
           (is (session-wait session))
           (is (eql 4 (session-status session)))
           (is (equal "locutus" (session-problem session)))
           (is (member "ok" (screen session) :test #'string=)))
      (sb-int:unencapsulate 'yogi/core/terminal:terminal-feed 'locutus))))

(test the-program-has-its-size
  "The program sees the size of its terminal, and a new size when it is
changed."
  (with-shell (session "stty size; sleep 0.5; stty size"
                       :rows 7 :cols 33)
    (is (wait-for-line session "7 33"))
    (session-resize session 9 40)
    (is (wait-for-line session "9 40"))
    (is (session-wait session))))

(defun wait-for-directory (session directory)
  "Wait until the program of SESSION is in DIRECTORY. Return true when it
is."
  (loop :repeat 300
        :do (when (equal directory (session-current-directory session))
              (return t))
            (sleep 0.01)))

(test the-session-says-its-shell-and-where-it-is
  "The name of the program is kept, and the directory it is in is known
as it changes, with or without the launcher that it is started through."
  (with-shell (session "cd /tmp; echo here; sleep 0.3; cd /; sleep 30")
    (is (string= "sh" (session-shell session)))
    (is (wait-for-directory session "/tmp/"))
    (is (wait-for-directory session "/")))
  (let ((session (start-session :program "/bin/sh"
                                :arguments '("-c" "cd /tmp; sleep 30"))))
    (unwind-protect
         (is (wait-for-directory session "/tmp/"))
      (session-close session)
      (session-wait session 5))))

(test what-is-typed-reaches-the-program
  "What is written is read by the program, and echoed by the terminal."
  (with-shell (session "echo ready; exec cat" :rows 5 :cols 20)
    (is (wait-for-line session "ready"))
    (session-write session (format nil "abc~C" #\Return))
    (is (loop :repeat 300
              :do (when (= 2 (count "abc" (screen session)
                                    :test #'string=))
                    (return t))
                  (sleep 0.01)))
    (session-write session (string (code-char 4)))
    (is (session-wait session))
    (is (eql 0 (session-status session)))))

(test the-program-that-has-the-terminal-is-known
  "The name of the program that has the terminal is told, and it is the
one that the shell started in its place. The terminal is the one of the
program, as setsid makes it, which the launcher is not left out for."
  (let ((session (start-session :program "/bin/sh" :rows 5 :cols 20
                                :arguments
                                (list "-c" "echo ready; exec cat"))))
    (unwind-protect
         (progn
           (is (wait-for-line session "ready"))
           (is (loop :repeat 300
                     :do (when (equal "cat" (session-program session))
                           (return t))
                         (sleep 0.01))))
      (session-close session)
      (session-wait session 5))))

(test the-listener-is-told
  "The listener is told of output, and of the end."
  (let ((events '()))
    (with-shell (session "printf x"
                         :listener (lambda (session kind)
                                     (declare (ignore session))
                                     (push kind events)))
      (is (session-wait session))
      (sleep 0.1)
      (is (member :output events))
      (is (eq :exit (first events))))))

(test a-session-is-closed
  "Hanging up on a program ends it."
  (with-shell (session "sleep 30")
    (session-close session)
    (is (session-wait session 5))))

(test a-fresh-environment-keeps-only-what-the-session-is-in
  "A fresh environment drops what yogi was started in, as a Guix shell,
and keeps who the user is and where the session is."
  (let ((fresh (fresh-environment
                '("HOME=/home/locutus" "LC_ALL=C" "LC_TIME=C"
                  "WAYLAND_DISPLAY=wayland-1" "XDG_SESSION_TYPE=wayland"
                  "GUIX_ENVIRONMENT=/gnu/store/x" "LD_LIBRARY_PATH=/x/lib"
                  "PATH=/gnu/store/y/bin" "FOO=1" "LCX=1"))))
    (dolist (kept '("HOME=/home/locutus" "LC_ALL=C" "LC_TIME=C"
                    "WAYLAND_DISPLAY=wayland-1" "XDG_SESSION_TYPE=wayland"))
      (is (member kept fresh :test #'string=)))
    (dolist (dropped '("GUIX_ENVIRONMENT=/gnu/store/x"
                       "LD_LIBRARY_PATH=/x/lib" "PATH=/gnu/store/y/bin"
                       "FOO=1" "LCX=1"))
      (is (not (member dropped fresh :test #'string=))))
    (is (= 1 (count-if (lambda (entry) (eql 0 (search "PATH=" entry)))
                       fresh)))))

(test closing-a-session-ends-the-thread-that-reads-it
  "The thread that reads what the shell writes is gone once the session
is closed, though the shell never closed its end."
  (let* ((session (start-session :program "/bin/sh" :arguments '("-i")))
         (reader (yogi/core/terminal-session::session-thread session)))
    (session-close session)
    (is (not (bordeaux-threads-2:thread-alive-p reader)))))

