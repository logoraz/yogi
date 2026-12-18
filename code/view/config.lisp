(defpackage :yogi-user
  (:use :cl)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-key
                #:unbind-key)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/mode
                #:add-mode-hook
                #:buffer-setting
                #:define-mode
                #:mode-setting
                #:set-buffer-mode)
  (:import-from :yogi/view/theme
                #:define-theme
                #:use-theme)
  (:documentation "The package the config file of the user is read in, so
that it can use what yogi offers to be configured with, and what the user
defines there stays apart from yogi.

DEFINE-KEY binds keys, DEFINE-COMMAND makes a command that the keys and
the palette can run, SETTING reads or, with SETF, changes a setting,
and DEFINE-THEME and USE-THEME choose the colors. MODE-SETTING sets a
setting for the texts of a mode, as (setf (mode-setting :text :word-wrap)
t), BUFFER-SETTING for one text, DEFINE-MODE makes a mode, ADD-MODE-HOOK
adds a function to call after each change of the texts of one, and
SET-BUFFER-MODE chooses the mode of a text."))

(defpackage :yogi/view/config
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:log-message
                #:text-buffer-path
                #:the-messages-buffer)
  (:import-from :yogi/core/mode
                #:define-mode)
  (:import-from :yogi/core/keymap
                #:define-command)
  (:import-from :yogi/core/files
                #:config-directory)
  (:import-from :yogi/view/pane
                #:*saved-functions*
                #:pane-frame)
  (:import-from :yogi/view/frame
                #:say)
  (:export #:config-file
           #:config-buffer-p
           #:load-config
           #:config-summary
           #:*config-loaded-functions*)
  (:documentation "The config file of the user: a Lisp file, in the
package YOGI-USER, that is read when yogi starts and when it is told to
read it again, to bind keys, define commands, choose a theme and change
settings, with DEFINE-KEY, DEFINE-COMMAND, DEFINE-THEME and SETTING.

A file that fails is no reason for yogi not to start: what it did before
the error stays, the error is said on the status line and kept in the
messages, and yogi goes on. Reading the file again does what it says
once more, on top of what is there, so a key that was taken out of the
file stays bound until yogi is started anew."))

(in-package :yogi/view/config)


;;; Code:

(defun config-file ()
  "Return the name of the config file, config.lisp in the directory of
yogi under $XDG_CONFIG_HOME, or under ~/.config when that is not set."
  (concatenate 'string (config-directory) "/config.lisp"))

(defun load-config (&optional (file (config-file)))
  "Read the config file FILE, in the package YOGI-USER, and return two
values: true when there was such a file, and a list of what went wrong,
as texts, the first problem first, which is a warning or the error that
stopped the reading. Each is also put in the messages. Nothing is
signalled, so a bad file cannot keep yogi from starting."
  (let ((problems '())
        (path (sb-ext:parse-native-namestring file)))
    (if (not (probe-file path))
        (values nil '())
        (progn
          (handler-case
              (handler-bind ((warning
                               (lambda (warning)
                                 (push (format nil "warning: ~A" warning)
                                       problems)
                                 (muffle-warning warning))))
                (let ((*package* (find-package :yogi-user))
                      (*error-output* (make-broadcast-stream)))
                  (load path)))
            (error (condition)
              (push (princ-to-string condition) problems)))
          (setf problems (nreverse problems))
          (dolist (problem problems)
            (log-message (the-messages-buffer)
                         (format nil "config: ~A" problem)))
          (values t problems)))))

(defun config-summary (loaded problems)
  "Return a line that says how reading the config went, as LOAD-CONFIG
returned LOADED and PROBLEMS: nothing is said, NIL, when yogi starts with
no file to read."
  (cond ((null loaded) nil)
        ((null problems) "Config loaded")
        (t (format nil "Config: ~A~:[~; (and ~D more, in the messages)~]"
                   (first problems) (rest problems)
                   (length (rest problems))))))


;;; Commands

(defvar *config-loaded-functions* '()
  "Functions with no arguments, called after the config file was read
again, so that what it changed shows: the theme, and the settings of the
texts.")

(defun reload-config (frame &optional (prefix ""))
  "Read the config file again, show the theme it chose, and say so in
FRAME, after PREFIX."
  (multiple-value-bind (loaded problems) (load-config)
    (dolist (function *config-loaded-functions*)
      (funcall function))
    (say frame (format nil "~A~A" prefix
                       (or (config-summary loaded problems)
                           (format nil "No config file at ~A"
                                   (config-file)))))))

(define-command :reload-config (frame)
  "Read the config file again, and show the theme it chose."
  (reload-config frame))


;;; Editing the file

(defun config-buffer-p (buffer)
  "True when the text BUFFER is the config file."
  (let ((path (text-buffer-path buffer)))
    (and path (string= path (config-file)))))

(define-mode :config :label "Config" :parent :lisp
  :match (lambda (buffer)
           (and (eq (buffer-kind buffer) :text) (config-buffer-p buffer))))

(pushnew (lambda (view buffer)
           (when (config-buffer-p buffer)
             (reload-config (pane-frame view)
                            (format nil "Wrote ~A; "
                                    (text-buffer-path buffer)))))
         *saved-functions*)
