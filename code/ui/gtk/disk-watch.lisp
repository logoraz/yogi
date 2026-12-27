(defpackage :yogi/ui/gtk/disk-watch
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :gtk
                #:connect)
  (:export #:make-disk-watch
           #:file-base-name
           #:watch-directories
           #:stop-disk-watch
           #:disk-watch-directories)
  (:documentation "One way to be told that something changed on disk, for
the listing of a directory and the tree of a project alike.

A DISK-WATCH watches a set of directories, and calls its function, on the
main loop, soon after anything in them is made, removed, renamed or
written. The first change after a quiet time is answered within LATENCY
milliseconds, and changes that go on, as a build writes them, are answered
no more often than every INTERVAL milliseconds, with a last call once they
stop, so that what is shown is never behind by more than that."))

(in-package :yogi/ui/gtk/disk-watch)

(defparameter *latency* 20
  "How many milliseconds it takes to answer the first change after a quiet
time. The events of one change come in a bunch, which this joins.")

(defparameter *interval* 120
  "The fewest milliseconds between two calls while changes go on.")

(defparameter *rate-limit* 20
  "How many milliseconds GIO holds back the events of a file that is
written. Its own limit is 800, which is what made a listing late.")

(defparameter *most-watches* 2000
  "The most directories that are watched, as the system limits them.")

(defparameter *event-types* '(0 1 2 3 4 7 8 9 10)
  "The kinds of events of GIO that are a change: changed, done changing,
deleted, created, attributes changed, moved, renamed, moved in and moved
out. The others tell of a mount.")

(defstruct (disk-watch (:constructor %make-disk-watch
                           (function latency interval filter)))
  "The FUNCTION to call, the LATENCY and INTERVAL it is called with, the
FILTER that says which events count, or NIL for all of them, the
MONITORS by directory, each as the monitor and the inode of the directory it
was made for, the TIMER that is waiting, if one is, when it was LAST called
in milliseconds, and whether the watch is STOPPED."
  function
  latency
  interval
  filter
  (monitors (make-hash-table :test #'equal))
  (timer nil)
  (last 0)
  (stopped nil))

(defun now-ms ()
  "Return the time in milliseconds, from some start."
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun make-disk-watch (function &key (latency *latency*)
                                   (interval *interval*) filter)
  "Return a watch that calls FUNCTION, with no arguments, as the package
says. FILTER, when given, is a function of the directory, the file that
changed, a GFile, and the kind of the event, that says whether the change
counts. It watches nothing until WATCH-DIRECTORIES is called."
  (%make-disk-watch function latency interval filter))

(defun file-base-name (file)
  "Return the name of FILE, a GFile, without its directory."
  (let ((pointer (cffi:foreign-funcall-pointer
                  (cffi:foreign-symbol-pointer "g_file_get_basename") ()
                  :pointer (gir::this-of file) :pointer)))
    (prog1 (cffi:foreign-string-to-lisp pointer)
      (cffi:foreign-funcall-pointer
       (cffi:foreign-symbol-pointer "g_free") () :pointer pointer :void))))

(defun poke (watch)
  "Note a change, and make sure that FUNCTION is called for it soon."
  (unless (or (disk-watch-timer watch) (disk-watch-stopped watch))
    (let* ((since (- (now-ms) (disk-watch-last watch)))
           (delay (max (disk-watch-latency watch)
                       (- (disk-watch-interval watch) since))))
      (setf (disk-watch-timer watch)
            (glib:timeout-add
             delay
             (lambda ()
               (setf (disk-watch-timer watch) nil
                     (disk-watch-last watch) (now-ms))
               (unless (disk-watch-stopped watch)
                 (funcall (disk-watch-function watch)))
               nil))))))

(defun inode (directory)
  "Return the inode of DIRECTORY, or NIL when it is not there."
  (ignore-errors (psx:stat-ino (psx:stat directory))))

(defun add-monitor (watch directory)
  "Start watching DIRECTORY for WATCH, if it is there."
  (let ((inode (inode directory)))
    (when inode
      (ignore-errors
       (let* ((file (gio:file-new-for-path directory))
              (monitor (gir:invoke (file 'monitor-directory) 0 nil)))
         (setf (gir:property monitor "rate-limit") *rate-limit*)
         (connect monitor "changed"
                  (lambda (monitor file other type)
                    (declare (ignore monitor other))
                    (when (and (member type *event-types*)
                               (or (null (disk-watch-filter watch))
                                   (funcall (disk-watch-filter watch)
                                            directory file type)))
                      (poke watch))))
         (setf (gethash directory (disk-watch-monitors watch))
               (cons monitor inode)))))))

(defun drop-monitor (watch directory)
  "Stop watching DIRECTORY for WATCH."
  (let ((entry (gethash directory (disk-watch-monitors watch))))
    (when entry
      (ignore-errors (gir:invoke ((car entry) 'cancel)))
      (remhash directory (disk-watch-monitors watch)))))

(defun disk-watch-directories (watch)
  "Return the directories that WATCH watches."
  (loop :for directory :being :the :hash-keys
          :of (disk-watch-monitors watch)
        :collect directory))

(defun watch-directories (watch directories)
  "Make WATCH watch DIRECTORIES, a list of paths, and no others. A
directory that is gone is let go, and one that was made again since is
watched again, so this is to be called whenever the function was called.
Return WATCH."
  (unless (disk-watch-stopped watch)
    (let ((wanted (subseq directories 0 (min (length directories)
                                              *most-watches*))))
      (dolist (directory (disk-watch-directories watch))
        (unless (member directory wanted :test #'string=)
          (drop-monitor watch directory)))
      (dolist (directory wanted)
        (let ((entry (gethash directory (disk-watch-monitors watch))))
          (when (and entry (not (eql (cdr entry) (inode directory))))
            (drop-monitor watch directory)
            (setf entry nil))
          (unless entry
            (add-monitor watch directory))))))
  watch)

(defun stop-disk-watch (watch)
  "Stop WATCH for good. Calling this again does no harm."
  (setf (disk-watch-stopped watch) t)
  (dolist (directory (disk-watch-directories watch))
    (drop-monitor watch directory)))
