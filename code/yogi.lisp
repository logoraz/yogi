(defpackage :yogi
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:connect
                #:make-application
                #:window-present)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/basket
                #:default-baskets)
  (:import-from :yogi/core/context
                #:contexts-file-name
                #:load-contexts)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer
                #:the-scratch-buffer)
  (:import-from :yogi/core/files
                #:unreadable-directory)
  (:import-from :yogi/core/extension
                #:load-core-extensions
                #:load-extension-state
                #:start-extensions)
  (:import-from :yogi/core/layout
                #:ensure-yogi-directories)
  (:import-from :yogi/core/logfile
                #:capture-errors
                #:start-logging)
  (:import-from :yogi/core/history
                #:history-file
                #:load-history
                #:prune-history
                #:save-history)
  (:import-from :yogi/core/process
                #:*dispatcher*)
  (:import-from :yogi/core/keymap
                #:command-usage
                #:restore-command-usage)
  (:import-from :yogi/core/custom
                #:define-setting
                #:load-customs
                #:load-state
                #:save-state
                #:setting)
  (:import-from :yogi/core/files
                #:home-directory)
  (:import-from :yogi/workbench/landing
                #:show-start-page)
  (:import-from :yogi/workbench/basket
                #:restore-active-context
                #:save-active-context)
  (:import-from :yogi/workbench/startup
                #:config-summary
                #:load-config)
  (:import-from :yogi/ui/gtk/instances
                #:close-all-instances)
  (:import-from :yogi/ui/gtk/window
                #:make-browser-window)
  (:import-from :yogi/workbench/frame
                #:frame-history
                #:remember-view-modes
                #:alert)
  (:export #:main)
  (:documentation "Entry point for yogi."))

(in-package :yogi)


;;; Code:

(define-setting :history-limit 500
  :type '(integer 10 100000)
  :kind :config
  :documentation "How many places the history keeps when yogi is left.
The oldest ones that nothing was reached from go first.")

(define-setting :command-usage '()
  :type 'list
  :documentation "The commands that were run from a key or the palette,
the last one first, each with how many times. The palette lists the ones
run most first.")

(defparameter *application-id* "org.logoraz.yogi"
  "The id the application is known by on the session bus.")

(defvar *pending* '()
  "The functions that jobs have handed over to run on the main thread,
the last one first.")

(defvar *pending-lock* (bt2:make-lock :name "yogi pending")
  "Held while *PENDING* is read or changed.")

(defun post-to-main (thunk)
  "Hand THUNK to the main thread. It is only queued here, and no GLib or
GObject call is made, as those keep tables that are not safe to change
from two threads at once, and a job runs on a thread of its own."
  (bt2:with-lock-held (*pending-lock*)
    (push thunk *pending*))
  nil)

(defun run-pending ()
  "Run, on the main thread, the functions that jobs handed over, in the
order they came. Return true, so that the timer that calls this goes
on."
  (let ((thunks (bt2:with-lock-held (*pending-lock*)
                  (prog1 (nreverse *pending*)
                    (setf *pending* '())))))
    (dolist (thunk thunks)
      (funcall (guarded thunk))))
  t)

(defparameter *pending-interval* 20
  "The milliseconds between two times the main thread looks for what
jobs have handed over.")

(defun start-location (args)
  "Return the directory to open first: the first of ARGS, if there is
one, else the home directory."
  (or (first args) (home-directory)))

(defun synchronize-table (symbol)
  "Replace the hash table that is the value of SYMBOL by one that is
locked by itself, holding what it held. Do nothing when it is."
  (let ((old (symbol-value symbol)))
    (unless (sb-ext:hash-table-synchronized-p old)
      (let ((new (make-hash-table :test (hash-table-test old)
                                  :synchronized t)))
        (maphash (lambda (key value) (setf (gethash key new) value)) old)
        (setf (symbol-value symbol) new)))))

(defun report-callback-error (condition trace)
  "Say that CONDITION, an error in a function GTK called, was held back:
write it, and the TRACE of the calls that led to it, in the messages
buffer and on the error output, so that yogi goes on."
  (ignore-errors
   (log-message (the-messages-buffer)
                (format nil "Error held back: ~A~%~A" condition trace)))
  (ignore-errors
   (format *error-output* "~&yogi: error held back: ~A~%~A~%" condition
           trace)
   (finish-output *error-output*)))

(defun guarded (function)
  "Return a function that calls FUNCTION as it is, but that, when FUNCTION
signals an error, reports it with REPORT-CALLBACK-ERROR and returns NIL.
Without it an error in a function GTK calls, a signal handler, an idle
function or a timeout, would end yogi, as there is no handler of it
between the callback and the main loop."
  (lambda (&rest arguments)
    (block guard
      (handler-bind
          ((error (lambda (condition)
                    (report-callback-error
                     condition
                     (ignore-errors
                      (with-output-to-string (out)
                        (sb-debug:print-backtrace :stream out :count 12))))
                    (return-from guard nil))))
        (apply function arguments)))))

(defun guard-callbacks ()
  "Have each function that GLib or GObject introspection is given to call
back be a GUARDED one, so that an error in a handler, as one on a file name
it did not expect, is written in the messages buffer and does not end yogi.
Do nothing for a function the installed libraries do not have."
  (flet ((wrap (package name position)
           (let* ((symbol (find-symbol name package))
                  (guard 'yogi-guard))
             (when (and symbol (fboundp symbol))
               (sb-int:unencapsulate symbol guard)
               (sb-int:encapsulate
                symbol guard
                (lambda (function &rest arguments)
                  (let ((callback (nth position arguments)))
                    (apply function
                           (append (subseq arguments 0 position)
                                   (list (if (functionp callback)
                                             (guarded callback)
                                             callback))
                                   (nthcdr (1+ position) arguments))))))))))
    (wrap :glib "PUT-OBJECT" 0)
    (wrap :gir "MAKE-TRAMPOLINE" 0)))

(defun make-callbacks-safe ()
  "Make the tables of callbacks of GLib and of GObject introspection safe
for threads. One holds what an idle function or a timeout is to call, the
other what a signal handler is, and both are plain hash tables that are
changed from more than one thread: the thread of the window, a thread that
reads a terminal, and the one that frees what is no longer used, as the
handlers of a row that was thrown away. SBCL then stops with an error about
unsafe concurrent operations on the table."
  (dolist (name '("*OBJECTS*" "*TRAMPOLINES*"))
    (let ((symbol (find-symbol name (if (string= name "*OBJECTS*")
                                        :glib
                                        :gir))))
      (when (and symbol (boundp symbol)
                 (hash-table-p (symbol-value symbol)))
        (synchronize-table symbol)))))

(defun main (&optional (args (rest sb-ext:*posix-argv*)))
  "Start yogi on the directory first in ARGS, or on the home directory,
and return when its window is closed. The places visited, and how the
window was left, are kept from one run to the next. Exit with a message,
not a backtrace, when that directory cannot be read."
  (let ((browser (handler-case
                     (make-directory-buffer :location (start-location args)
                                   :history (load-history (history-file)))
                   (unreadable-directory (condition)
                     (format *error-output* "yogi: ~A~%" condition)
                     (sb-ext:exit :code 1 :abort t))))
        (baskets (append (default-baskets)
                         (list (load-contexts (contexts-file-name)))))
        (app (make-application :application-id *application-id*
                               :flags gio:+application-flags-flags-none+))
        (frame nil)
        (summary nil))
    (let ((failed (ensure-yogi-directories)))
      (capture-errors)
      (start-logging (the-messages-buffer))
      (log-message (the-messages-buffer) "Yogi started")
      (dolist (problem failed)
        (log-message (the-messages-buffer)
                     (format nil "Could not make ~A: ~A"
                             (car problem) (cdr problem)))))
    (make-callbacks-safe)
    (guard-callbacks)
    ;; Before anything can start a job, whose result is for this thread.
    (setf *dispatcher* #'post-to-main)
    (the-scratch-buffer)
    (load-state)
    (load-customs)
    (restore-command-usage (setting :command-usage))
    (load-extension-state)
    (load-core-extensions)
    (multiple-value-bind (loaded problems) (load-config)
      (setf summary (and problems (config-summary loaded problems))))
    (dolist (problem (start-extensions))
      (log-message (the-messages-buffer)
                   (format nil "Extension: ~A" problem)))
    (connect app "activate"
             (lambda (app)
               (glib:timeout-add *pending-interval* #'run-pending)
               (multiple-value-bind (window shown)
                   (make-browser-window app browser :baskets baskets)
                 (setf frame shown)
                 ;; A directory that was asked for is where to start,
                 ;; and not where the active context was left.
                 (unless args
                   (restore-active-context shown)
                   (show-start-page shown))
                 (when summary
                   (alert shown summary))
                 (window-present window))))
    (gio:application-run app nil)
    ;; The shells, the REPL readers and the Lisps that yogi started are
    ;; not left running when the window is gone.
    (close-all-instances)
    ;; A run that only handed its work to a window already open has
    ;; nothing new to save, and must not write over that window's history.
    (when frame
      (save-history (prune-history (frame-history frame)
                                   (setting :history-limit))
                    (history-file))
      (remember-view-modes frame)
      (save-active-context frame)
      (setf (setting :command-usage) (command-usage))
      (save-state))))
