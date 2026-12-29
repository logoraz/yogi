(defpackage :yogi/core/terminal-session
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :yogi/core/pty
                #:*fresh-environment*
                #:default-shell
                #:pty-foreground-program
                #:pty-hangup
                #:pty-resize
                #:pty-input
                #:pty-wait
                #:pty-write
                #:spawn-pty)
  (:import-from :yogi/core/terminal
                #:make-terminal
                #:terminal-cols
                #:terminal-feed
                #:terminal-resize
                #:terminal-rows)
  (:export #:session
           #:start-session
           #:session-terminal
           #:session-alive-p
           #:session-status
           #:session-write
           #:session-program
           #:session-resize
           #:session-close
           #:session-wait
           #:with-session-terminal)
  (:documentation "A program on a terminal and the screen that shows what it
writes: a shell that yogi runs, with a TERMINAL that is fed what the shell
writes, on a thread that reads it.

The screen is used from two threads, the one that reads and the one that
shows it, so it is only to be looked at inside WITH-SESSION-TERMINAL.
Whenever the screen has changed, or the program has ended, the LISTENER is
called, on the thread that reads, so it must not do more than ask the
window to look again. It is called with the session and the kind of the
event, :OUTPUT or :EXIT."))

(in-package :yogi/core/terminal-session)

;;; Code:

(defstruct (session (:copier nil))
  "A program on a terminal: the TERMINAL screen, the PTY, the LISTENER, the
LOCK that guards the screen, the WRITE-LOCK that keeps what is written to
the program in order, the THREAD that reads, and the STATUS, which is NIL
while the program runs, and its exit code after."
  terminal pty listener
  (lock (bt2:make-lock :name "terminal screen"))
  (write-lock (bt2:make-lock :name "terminal input"))
  thread
  (status nil))

(defmacro with-session-terminal ((terminal session) &body body)
  "Run BODY with TERMINAL the screen of SESSION, which is not changed
meanwhile."
  (let ((held (gensym "SESSION")))
    `(let ((,held ,session))
       (bt2:with-lock-held ((session-lock ,held))
         (let ((,terminal (session-terminal ,held)))
           ,@body)))))

(defun notify (session kind)
  "Tell the listener of SESSION that KIND, :OUTPUT or :EXIT, happened."
  (let ((listener (session-listener session)))
    (when listener
      (ignore-errors (funcall listener session kind)))))

(defun read-chunk (stream)
  "Wait for something from STREAM, and return it, as much as there is, or
NIL at its end."
  (let ((first (handler-case (read-char stream nil nil)
                 (error () nil))))
    (when first
      (let ((chunk (make-array 64 :element-type 'character
                                  :adjustable t :fill-pointer 0)))
        (vector-push-extend first chunk)
        (loop :while (and (< (length chunk) 65536)
                          (handler-case (listen stream)
                            (error () nil)))
              :do (let ((char (handler-case (read-char stream nil nil)
                                (error () nil))))
                    (if char
                        (vector-push-extend char chunk)
                        (return))))
        (coerce chunk 'simple-string)))))

(defun read-loop (session)
  "Feed the screen of SESSION what its program writes, until it ends, then
wait for its exit code."
  (let ((stream (pty-input (session-pty session))))
    (loop
      (let ((chunk (read-chunk stream)))
        (unless chunk
          (return))
        (bt2:with-lock-held ((session-lock session))
          (terminal-feed (session-terminal session) chunk))
        (notify session :output))))
  (setf (session-status session) (pty-wait (session-pty session)))
  (notify session :exit))

(defun start-session (&key (rows 24) (cols 80) directory
                        (program (default-shell) program-p) arguments
                        listener terminal)
  "Run PROGRAM, the shell of the user unless given, in DIRECTORY, on a
screen of ROWS lines of COLS cells, and read what it writes on a thread of
its own. LISTENER is a function of the session and :OUTPUT or :EXIT. With
TERMINAL, that screen is used again, as it is. The shell of the user is a
login shell, in a fresh environment, as *FRESH-ENVIRONMENT* says. Return
the session."
  (let* ((fresh (and *fresh-environment* (not program-p)))
         (arguments (if (and fresh (null arguments)) (list "-l") arguments))
         (session (make-session :listener listener))
         (terminal (or terminal
                       (make-terminal
                        rows cols
                        :responder (lambda (text)
                                     (session-write session text))))))
    (setf (session-terminal session) terminal)
    (unless (and (= (terminal-rows terminal) rows)
                 (= (terminal-cols terminal) cols))
      (terminal-resize terminal rows cols))
    (setf (session-pty session)
          (spawn-pty program arguments :directory directory
                                       :rows rows :cols cols
                                       :fresh fresh)
          (session-thread session)
          (bt2:make-thread (lambda () (read-loop session))
                           :name "terminal"))
    session))

(defun session-alive-p (session)
  "True when the program of SESSION is still running."
  (null (session-status session)))

(defun session-write (session string)
  "Write STRING, what is typed, to the program of SESSION."
  (bt2:with-lock-held ((session-write-lock session))
    (pty-write (session-pty session) string)))

(defun session-program (session)
  "Return the name of the program that has the terminal of SESSION, which
is the shell, or what the shell is running, or NIL when that is not known."
  (pty-foreground-program (session-pty session)))

(defun session-resize (session rows cols)
  "Make the screen of SESSION, and the terminal of its program, ROWS lines
of COLS cells."
  (bt2:with-lock-held ((session-lock session))
    (terminal-resize (session-terminal session) rows cols))
  (pty-resize (session-pty session) rows cols))

(defun session-close (session)
  "End the program of SESSION, by hanging up on it."
  (pty-hangup (session-pty session) (session-thread session)))

(defun session-wait (session &optional (seconds 10))
  "Wait for the program of SESSION to end and its output to be read, for at
most SECONDS. Return true when it did."
  (loop :repeat (* seconds 100)
        :until (session-status session)
        :do (sleep 0.01))
  (and (session-status session) t))
