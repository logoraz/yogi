(defpackage :yogi/core/layout
  (:use :cl)
  (:import-from :yogi/core/files
                #:cache-directory
                #:data-directory
                #:join-path
                #:state-directory)
  (:export #:extensions-directory
           #:extension-state-file
           #:log-directory
           #:yogi-directories
           #:ensure-yogi-directories)
  (:documentation "Where yogi keeps what it makes.

The directory of the user, the config directory, is theirs alone: what
is in it is what they put there, and yogi only reads it. What yogi
writes goes to one of the other three, by what it is:

| What                        | Where                    |
|-----------------------------|--------------------------|
| Extensions that were fetched| the data directory       |
| What was switched on or off | the state directory      |
| Logs                        | the state directory      |
| What can be made again      | the cache directory      |

ENSURE-YOGI-DIRECTORIES makes those directories when yogi starts, and
never makes anything under the config directory."))

(in-package :yogi/core/layout)

;;; Code:

(defun extensions-directory ()
  "Return the directory the extensions that yogi fetches are put in, one
directory for each, under the data directory."
  (join-path (data-directory) "extensions"))

(defun extension-state-file ()
  "Return the name of the file that says which extensions the user
switched on or off from the window, under the state directory."
  (join-path (state-directory) "extensions.sexp"))

(defun log-directory ()
  "Return the directory the logs are written in, under the state
directory."
  (join-path (state-directory) "logs"))

(defun yogi-directories ()
  "Return the directories yogi writes in, none of them under the config
directory."
  (list (data-directory)
        (extensions-directory)
        (state-directory)
        (log-directory)
        (cache-directory)))

(defun ensure-yogi-directories ()
  "Make the directories of YOGI-DIRECTORIES that are not there. Return
the list of the ones that could not be made, each as a cons of the
directory and the reason, which is empty when all went well. A directory
that is missing never keeps yogi from starting."
  (let ((failed '()))
    (dolist (directory (yogi-directories))
      (handler-case
          (ensure-directories-exist
           (sb-ext:parse-native-namestring
            (concatenate 'string directory "/")))
        (error (condition)
          (push (cons directory (princ-to-string condition)) failed))))
    (nreverse failed)))
