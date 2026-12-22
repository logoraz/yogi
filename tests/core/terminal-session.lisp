(defpackage :yogi/tests/core/terminal-session
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/pty
                #:*launcher*)
  (:import-from :yogi/core/terminal
                #:terminal-screen-lines)
  (:import-from :yogi/core/terminal-session
                #:session-close
                #:session-resize
                #:session-status
                #:session-wait
                #:session-write
                #:start-session
                #:with-session-terminal)
  (:documentation "Tests for YOGI/CORE/TERMINAL-SESSION."))

(in-package :yogi/tests/core/terminal-session)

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

(test a-program-writes-to-the-screen
  "What a program writes is on the screen, and its exit code is kept."
  (let ((session (shell "printf 'hello\\n'; exit 3")))
    (is (session-wait session))
    (is (eql 3 (session-status session)))
    (is (string= "hello" (first (screen session))))))

(test the-program-has-its-size
  "The program sees the size of its terminal, and a new size when it is
changed."
  (let ((session (shell "stty size; sleep 0.5; stty size"
                        :rows 7 :cols 33)))
    (is (wait-for-line session "7 33"))
    (session-resize session 9 40)
    (is (wait-for-line session "9 40"))
    (is (session-wait session))))

(test what-is-typed-reaches-the-program
  "What is written is read by the program, and echoed by the terminal."
  (let ((session (shell "echo ready; exec cat" :rows 5 :cols 20)))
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

(test the-listener-is-told
  "The listener is told of output, and of the end."
  (let* ((events '())
         (session (shell "printf x"
                         :listener (lambda (session kind)
                                     (declare (ignore session))
                                     (push kind events)))))
    (is (session-wait session))
    (sleep 0.1)
    (is (member :output events))
    (is (eq :exit (first events)))))

(test a-session-is-closed
  "Hanging up on a program ends it."
  (let ((session (shell "sleep 30")))
    (session-close session)
    (is (session-wait session 5))))
