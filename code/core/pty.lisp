(defpackage :yogi/core/pty
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:export #:pty
           #:spawn-pty
           #:pty-stream
           #:pty-input
           #:pty-process
           #:pty-write
           #:pty-resize
           #:pty-alive-p
           #:pty-exit-status
           #:pty-wait
           #:pty-hangup
           #:pty-foreground-program
           #:pty-directory
           #:default-shell
           #:fresh-environment
           #:*fresh-environment*
           #:*kept-variables*
           #:*launcher*
           #:*prepare*)
  (:documentation "A program run on a terminal of its own, which yogi holds
the other end of: what the program writes to its terminal is read from
PTY-STREAM, and what is typed is written with PTY-WRITE. The size of the
terminal is told with PTY-RESIZE, which the program is told of by the
system, as it is of a window that changed size.

The program is started through setsid, which makes the terminal the one
the program sees as its own, so that a shell can control its jobs."))

(in-package :yogi/core/pty)

;;; Code:

(defvar *launcher* '("setsid" "-c" "-w")
  "The program, and its arguments, that the program that is run on the
terminal is started through, so that it has the terminal for its own. Set
it to NIL to run the program directly, in which case a shell has no job
control.")

(defvar *prepare* "stty sane iutf8 2>/dev/null; exec \"$@\""
  "A shell script that is run first, with the program and its arguments as
its own, so that the terminal is as a terminal is expected to be, with the
characters typed echoed and UTF-8 known, and then the program is run. It is
what the terminal of the system is made by, which is not that. Set it to NIL
to run the program as it is.")

(defconstant +tiocswinsz+ #x5414
  "The request of ioctl that sets the size of a terminal, on Linux.")

(defstruct (pty (:copier nil))
  "A program on a terminal: its PROCESS, the STREAM of the terminal, which
only its size is set through, the INPUT stream that what the program
writes is read from, and the OUTPUT stream that what is typed is written
to. The last two are on a copy of the descriptor each, as a stream is
not for two threads, and the one that reads waits in it for the program."
  process stream input output)

(defun default-shell ()
  "Return the shell of the user, as $SHELL has it, or /bin/sh."
  (let ((shell (sb-ext:posix-getenv "SHELL")))
    (if (and shell (plusp (length shell)))
        shell
        "/bin/sh")))

(defvar *fresh-environment* t
  "True to start the shell of a terminal with a fresh environment: only the
variables of *KEPT-VARIABLES* of the environment of yogi, and a login shell
that makes the rest as it is made when the user logs in. Then what yogi
was started in, as a Guix shell, is not what the terminals are in. NIL to
let the shell have all that yogi has.")

(defvar *kept-variables*
  '("HOME" "USER" "LOGNAME" "SHELL" "LANG" "LANGUAGE" "LC_*" "TZ"
    "DISPLAY" "WAYLAND_DISPLAY" "XAUTHORITY" "XDG_RUNTIME_DIR"
    "XDG_SESSION_*" "XDG_CURRENT_DESKTOP" "XDG_SEAT" "XDG_VTNR"
    "DBUS_SESSION_BUS_ADDRESS" "SWAYSOCK" "I3SOCK" "SSH_AUTH_SOCK"
    "SSH_AGENT_PID" "GPG_AGENT_INFO")
  "The names of the variables that a fresh environment keeps from that of
yogi; one that ends in * stands for all that start so.")

(defun kept-variable-p (entry)
  "True when ENTRY, a NAME=VALUE string, is one of *KEPT-VARIABLES*."
  (let ((name (subseq entry 0 (position #\= entry))))
    (some (lambda (kept)
            (if (char= #\* (char kept (1- (length kept))))
                (let ((prefix (subseq kept 0 (1- (length kept)))))
                  (and (>= (length name) (length prefix))
                       (string= prefix name :end2 (length prefix))))
                (string= kept name)))
          *kept-variables*)))

(defun fresh-environment (environment)
  "Return the NAME=VALUE strings of ENVIRONMENT that a shell that starts
fresh keeps, with a PATH that is enough to start it, which the login of the
shell makes what it is."
  (cons (format nil "PATH=~A:/run/current-system/profile/bin:/usr/bin:/bin"
                (directory-namestring (default-shell)))
        (remove-if-not #'kept-variable-p environment)))

(defun terminal-environment (extra &optional fresh)
  "Return the environment of the program: that of yogi, or with FRESH only
what a fresh one keeps of it, with the kind of terminal it is told it has,
and EXTRA, a list of NAME=VALUE strings."
  (let ((names (list* "TERM=" "COLORTERM=" (mapcar (lambda (entry)
                                                    (subseq entry 0
                                                            (1+ (position
                                                                 #\= entry))))
                                                  extra))))
    (append (list "TERM=xterm-256color" "COLORTERM=truecolor")
            extra
            (remove-if (lambda (entry)
                         (some (lambda (name)
                                 (eql 0 (search name entry)))
                               names))
                       (if fresh
                           (fresh-environment (sb-ext:posix-environ))
                           (sb-ext:posix-environ))))))

(defun set-window-size (stream rows cols)
  "Tell the terminal that has STREAM that it is ROWS lines of COLS cells.
Return true when the system took it."
  (sb-alien:with-alien ((size (array sb-alien:unsigned-short 4)))
    (setf (sb-alien:deref size 0) rows
          (sb-alien:deref size 1) cols
          (sb-alien:deref size 2) 0
          (sb-alien:deref size 3) 0)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "ioctl"
                                   (function sb-alien:int sb-alien:int
                                             sb-alien:unsigned-long
                                             (* t)))
            (sb-sys:fd-stream-fd stream) +tiocswinsz+
            (sb-alien:alien-sap size)))))

(defun duplicate-stream (descriptor direction)
  "Return a stream in DIRECTION, :INPUT or :OUTPUT, on a copy of the
file DESCRIPTOR, so that it shares nothing with another stream on it."
  (sb-sys:make-fd-stream (sb-unix:unix-dup descriptor)
                         :input (eq direction :input)
                         :output (eq direction :output)
                         :buffering :full
                         :auto-close t
                         :external-format '(:utf-8 :replacement #\?)))

(defun spawn-pty (program arguments &key directory (rows 24) (cols 80)
                                      environment fresh)
  "Run PROGRAM, with ARGUMENTS, on a terminal of ROWS lines of COLS cells,
in DIRECTORY, a string, when given. ENVIRONMENT is a list of NAME=VALUE
strings that are added to the environment. With FRESH the environment of
yogi is not all of it, as for *FRESH-ENVIRONMENT*. Return the PTY."
  (let* ((command (if *prepare*
                      (append (list "/bin/sh" "-c" *prepare* "sh" program)
                              arguments)
                      (cons program arguments)))
         (process (sb-ext:run-program
                   (or (first *launcher*) (first command))
                   (if *launcher*
                       (append (rest *launcher*) command)
                       (rest command))
                   :search t :pty t :wait nil
                   :directory directory
                   :environment (terminal-environment environment fresh)
                   :external-format '(:utf-8 :replacement #\?)))
         (stream (sb-ext:process-pty process))
         (descriptor (sb-sys:fd-stream-fd stream)))
    (set-window-size stream rows cols)
    (make-pty :process process :stream stream
              :input (duplicate-stream descriptor :input)
              :output (duplicate-stream descriptor :output))))

(defun pty-write (pty string)
  "Write STRING, what is typed, to the program on PTY."
  (let ((stream (pty-output pty)))
    (ignore-errors
     (write-string string stream)
     (finish-output stream))))

(defun pty-resize (pty rows cols)
  "Tell the program on PTY that its terminal is ROWS lines of COLS cells."
  (set-window-size (pty-stream pty) rows cols))

(defun pty-alive-p (pty)
  "True when the program on PTY is running."
  (and (sb-ext:process-alive-p (pty-process pty)) t))

(defun pty-exit-status (pty)
  "Return the exit code of the program on PTY, or NIL while it runs. A
program that was killed gives the number of the signal."
  (let ((process (pty-process pty)))
    (unless (sb-ext:process-alive-p process)
      (sb-ext:process-exit-code process))))

(defun pty-wait (pty)
  "Wait until the program on PTY has ended, and return its exit code."
  (sb-ext:process-wait (pty-process pty))
  (pty-exit-status pty))

(defun pty-foreground-program (pty)
  "Return the name of the program that has the terminal of PTY: the one
at the head of its foreground process group, as the system names it, such
as \"zsh\" or \"vim\", or NIL when that is not known."
  (ignore-errors
   (let ((group (sb-alien:alien-funcall
                 (sb-alien:extern-alien "tcgetpgrp"
                                        (function sb-alien:int
                                                  sb-alien:int))
                 (sb-sys:fd-stream-fd (pty-stream pty)))))
     (when (plusp group)
       (with-open-file (in (format nil "/proc/~D/comm" group))
         (string-trim '(#\Newline) (read-line in)))))))

(defun process-directory (pid)
  "Return the directory that the process PID is in, as a string with a
slash at its end, or NIL when that is not known."
  (ignore-errors
   (let ((link (sb-posix:readlink (format nil "/proc/~D/cwd" pid))))
     (and (plusp (length link))
          (if (char= (char link (1- (length link))) #\/)
              link
              (concatenate 'string link "/"))))))

(defun launcher-p (pid)
  "True when the process PID is the launcher that a program is started
through, which then is in the directory it was started in."
  (ignore-errors
   (with-open-file (in (format nil "/proc/~D/comm" pid))
     (string= (string-trim '(#\Newline) (read-line in))
              (file-namestring (or (first *launcher*) ""))))))

(defun program-pid (pty)
  "Return the process of the program on PTY: the one that was started, or,
when it was started through a launcher, the first child of that."
  (let ((pid (sb-ext:process-pid (pty-process pty))))
    (when (launcher-p pid)
      (let ((child (ignore-errors
                    (with-open-file
                        (in (format nil "/proc/~D/task/~D/children" pid pid))
                      (let ((text (read-line in nil "")))
                        (parse-integer text :junk-allowed t))))))
        (when child
          (setf pid child))))
    pid))

(defun pty-directory (pty)
  "Return the directory that the program on PTY is in now, as a string with
a slash at its end, or NIL when that is not known. A program that was
started through a launcher is looked for under it."
  (ignore-errors
   (process-directory (program-pid pty))))

(defun signal-group (pid signal)
  "Send SIGNAL to the processes of the group that the process PID leads,
those that it started too, which a signal to it alone does not reach. Do
nothing when PID does not lead a group of its own, as yogi's own would be
signaled then."
  (ignore-errors
   (when (eql pid (sb-posix:getpgid pid))
     (sb-posix:kill (- pid) signal))))

(defun pty-hangup (pty &optional reader)
  "Hang up the terminal of the program on PTY, as closing a window does,
and close it on this side. READER is the thread that reads from PTY, if
there is one: it is given a moment to see the end of what the program
writes, and the program is killed when it does not. The thread is never
ended from outside, as it may hold a lock or be inside a foreign call, and
its end of PTY is closed only once it has gone, since a descriptor that is
closed under a thread that waits on it leaves that thread behind, and it
can spin. A thread that stays is left to end by itself, when what it reads
from ends."
  (let ((leader (ignore-errors (program-pid pty))))
    (when leader
      (signal-group leader 1))
    (ignore-errors (sb-ext:process-kill (pty-process pty) 1))
    (hangup-wait pty reader leader)))

(defun hangup-wait (pty reader leader)
  "Do the rest of PTY-HANGUP: give READER, the thread that reads PTY, a
moment to end, kill the program and its group, LEADER, when it does not,
and close what is left."
  (let ((waits (and reader (not (eq reader (bt2:current-thread))))))
    (when waits
      (loop :repeat 5
            :while (bt2:thread-alive-p reader)
            :do (sleep 0.02))
      (when (bt2:thread-alive-p reader)
        (when leader
          (signal-group leader 9))
        (ignore-errors (sb-ext:process-kill (pty-process pty) 9))
        (loop :repeat 10
              :while (bt2:thread-alive-p reader)
              :do (sleep 0.02))))
    (dolist (stream (if (and waits (bt2:thread-alive-p reader))
                        (list (pty-output pty))
                        (list (pty-output pty) (pty-input pty)
                              (pty-stream pty))))
      (ignore-errors (close stream :abort t)))))
