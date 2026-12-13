(defpackage :yogi
  (:use :cl)
  (:import-from :gtk
                #:connect
                #:make-application
                #:window-present)
  (:import-from :yogi/base/browser
                #:make-browser)
  (:import-from :yogi/base/basket
                #:default-baskets)
  (:import-from :yogi/base/buffer
                #:log-message
                #:the-messages-buffer
                #:the-scratch-buffer)
  (:import-from :yogi/base/files
                #:unreadable-directory)
  (:import-from :yogi/base/history
                #:history-file
                #:load-history
                #:prune-history
                #:save-history)
  (:import-from :yogi/base/jobs
                #:*dispatcher*)
  (:import-from :yogi/base/keymap
                #:command-usage
                #:restore-command-usage)
  (:import-from :yogi/base/settings
                #:define-setting
                #:load-state
                #:save-state
                #:setting)
  (:import-from :yogi/base/paths
                #:home-directory)
  (:import-from :yogi/view/config
                #:config-summary
                #:load-config)
  (:import-from :yogi/view/frame
                #:frame-history
                #:remember-view-modes
                #:say)
  (:import-from :yogi/view/project-view
                #:restore-project-root)
  (:import-from :yogi/view/window
                #:make-browser-window)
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

(defun start-location (args)
  "Return the directory to open first: the first of ARGS, if there is
one, else the home directory."
  (or (first args) (home-directory)))

(defun main (&optional (args (rest sb-ext:*posix-argv*)))
  "Start yogi on the directory first in ARGS, or on the home directory,
and return when its window is closed. The places visited, and how the
window was left, are kept from one run to the next. Exit with a message,
not a backtrace, when that directory cannot be read."
  (let ((browser (handler-case
                     (make-browser :location (start-location args)
                                   :history (load-history (history-file)))
                   (unreadable-directory (condition)
                     (format *error-output* "yogi: ~A~%" condition)
                     (sb-ext:exit :code 1 :abort t))))
        (baskets (default-baskets))
        (app (make-application :application-id *application-id*
                               :flags gio:+application-flags-flags-none+))
        (frame nil)
        (summary nil))
    (log-message (the-messages-buffer) "Yogi started")
    (the-scratch-buffer)
    (load-state)
    (restore-project-root)
    (restore-command-usage (setting :command-usage))
    (multiple-value-bind (loaded problems) (load-config)
      (setf summary (and problems (config-summary loaded problems))))
    (setf *dispatcher* (lambda (thunk) (glib:idle-add thunk)))
    (connect app "activate"
             (lambda (app)
               (multiple-value-bind (window shown)
                   (make-browser-window app browser :baskets baskets)
                 (setf frame shown)
                 (when summary
                   (say shown summary))
                 (window-present window))))
    (gio:application-run app nil)
    ;; A run that only handed its work to a window already open has
    ;; nothing new to save, and must not write over that window's history.
    (when frame
      (save-history (prune-history (frame-history frame)
                                   (setting :history-limit))
                    (history-file))
      (remember-view-modes frame)
      (setf (setting :command-usage) (command-usage))
      (save-state))))
