(defpackage :yogi/core/logfile
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
  (:import-from :yogi/core/buffer
                #:watch-messages)
  (:import-from :yogi/core/files
                #:join-path)
  (:import-from :yogi/core/layout
                #:log-directory)
  (:export #:*log-limit*
           #:*log-keep*
           #:log-file
           #:error-file
           #:capture-errors
           #:rotate-log
           #:write-log
           #:start-logging)
  (:documentation "What yogi says, kept in a file.

Each line said in the messages buffer is also written to the log file,
yogi.log in the log directory, with the time. When yogi starts and the
file has grown past *LOG-LIMIT*, it becomes yogi.log.1, the one that
was yogi.log.1 becomes yogi.log.2, and so on, and the oldest of
*LOG-KEEP* is dropped.

Nothing here ever keeps yogi from starting or from saying something: a
file that cannot be written is left alone."))

(in-package :yogi/core/logfile)

;;; Code:

(defparameter *log-limit* (* 1024 1024)
  "The size in bytes from which the log file is put aside when yogi
starts.")

(defparameter *log-keep* 3
  "How many of the log files that were put aside are kept.")

(defvar *log-lock* (bt2:make-lock :name "yogi log")
  "Held while the log file is written or put aside, since a job says
things from a thread of its own.")

(defun log-file ()
  "Return the name of the log file."
  (join-path (log-directory) "yogi.log"))

(defun error-file ()
  "Return the name of the file that what stops yogi is written in."
  (join-path (log-directory) "yogi.err"))

(defun numbered (file number)
  "Return the name of FILE as it is called once put aside NUMBER times."
  (format nil "~A.~D" file number))

(defun file-size (file)
  "Return the size of FILE in bytes, or NIL when there is no such file."
  (handler-case (psx:stat-size (psx:stat file))
    (error () nil)))

(defun rotate-log (&optional (file (log-file)))
  "Put FILE aside when it is bigger than *LOG-LIMIT*: each one that was
put aside before moves up a number, the oldest of *LOG-KEEP* is removed,
and FILE becomes the first. Return true when it was put aside."
  (let ((size (file-size file)))
    (when (and size (> size *log-limit*))
      (ignore-errors (delete-file (numbered file *log-keep*)))
      (loop :for number :from (1- *log-keep*) :downto 1
            :do (when (file-size (numbered file number))
                  (psx:rename (numbered file number)
                              (numbered file (1+ number)))))
      (psx:rename file (numbered file 1))
      t)))

(defun time-text (&optional (time (get-universal-time)))
  "Return TIME, a universal time, as the log writes it, such as
2026-12-21 09:30:05, in the time of the user."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
            year month day hour minute second)))

(defun write-log (line &optional (file (log-file))
                         (time (get-universal-time)))
  "Add LINE to FILE, after the TIME, making the file if need be. Return
true when it was written, and NIL, without a signal, when it was not."
  (bt2:with-lock-held (*log-lock*)
    (handler-case
        (with-open-file (out (sb-ext:parse-native-namestring file)
                             :direction :output :if-exists :append
                             :if-does-not-exist :create
                             :external-format :utf-8)
          (format out "~A ~A~%" (time-text time) line)
          t)
      (error () nil))))

(defun capture-errors (&optional (file (error-file)) (descriptor 2))
  "Have what is written to DESCRIPTOR, the standard error output, where
GTK and the Lisp say what stops yogi, go to FILE, with a line that says
when yogi started. A terminal is left as it is, since it shows it. Return
FILE, or NIL when nothing was done; this never keeps yogi from starting."
  (handler-case
      (unless (eql 1 (sb-unix:unix-isatty descriptor))
        (rotate-log file)
        (let ((out (psx:open file
                             (logior psx:o-wronly psx:o-creat psx:o-append)
                             #o644)))
          (unwind-protect
               (progn
                 (psx:dup2 out descriptor)
                 (let ((line (sb-ext:string-to-octets
                              (format nil "~&--- yogi started ~A ---~%"
                                      (time-text)))))
                   (sb-unix:unix-write descriptor line 0 (length line))))
            (psx:close out)))
        file)
    (error () nil)))

(defun start-logging (buffer &optional (file (log-file)))
  "Put the old log file aside if it is big, and have each line said in
the messages BUFFER written to FILE from now on. Return FILE."
  (ignore-errors (rotate-log file))
  (watch-messages buffer (lambda (line) (write-log line file)))
  file)
