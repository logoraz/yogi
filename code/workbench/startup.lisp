(defpackage :yogi-user
  (:use :cl)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-key
                #:unbind-key)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/extension
                #:use-extension)
  (:import-from :yogi/core/mrepl
                #:gui)
  (:import-from :yogi/core/undo
                #:add-hook)
  (:import-from :yogi/core/mode
                #:add-mode-hook
                #:buffer-setting
                #:define-mode
                #:mode-setting
                #:set-buffer-mode)
  (:import-from :yogi/workbench/faces
                #:define-theme
                #:use-theme)
  (:import-from :yogi/workbench/fonts
                #:set-font)
  (:documentation "What happens at the start of yogi: the config file of the
user is read, and the lists of places and commands that the address bar offers
are made.

The package the config file of the user is read in, so
that it can use what yogi offers to be configured with, and what the user
defines there stays apart from yogi.

DEFINE-KEY binds keys, DEFINE-COMMAND makes a command that the keys and
the palette can run, SETTING reads or, with SETF, changes a setting,
DEFINE-THEME and USE-THEME choose the colors, and SET-FONT the family
and the size of a font, as (set-font :monospace \"JetBrains Mono\" 12).
USE-EXTENSION uses an extension, and ADD-HOOK puts a function on a list
of hooks. MODE-SETTING sets a setting for the texts of a mode, as
(setf (mode-setting :text :word-wrap) t), BUFFER-SETTING for one text,
DEFINE-MODE makes a mode, ADD-MODE-HOOK adds a function to call after
each change of the texts of one, and SET-BUFFER-MODE chooses the mode of a
text. GUI runs its body on the thread of the window, for what is
evaluated in the MREPL."))

(defpackage :yogi/workbench/startup
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:log-message
                #:text-buffer-path
                #:the-messages-buffer)
  (:import-from :yogi/core/mode
                #:define-mode)
  (:import-from :yogi/core/keymap
                #:*recent-commands*
                #:command-context
                #:command-count
                #:command-keymaps
                #:command-names
                #:define-command)
  (:import-from :yogi/core/files
                #:config-directory
                #:home-directory)
  (:import-from :yogi/workbench/window
                #:*saved-functions*
                #:alert
                #:pane-frame
                #:say)
  (:import-from :yogi/core/basket
                #:basket-ejectable-p
                #:basket-items
                #:item-name
                #:item-path)
  (:import-from :yogi/core/history
                #:node-children
                #:node-parent)
  (:export #:config-file
           #:config-buffer-p
           #:load-config
           #:config-summary
           #:*config-loaded-functions*
           #:*long-place*
           #:place-text
           #:history-lanes
           #:commands-text-p
           #:palette-query
           #:*modal-keymaps*
           #:palette-commands
           #:palette-order
           #:command-text
           #:first-sentence
           #:expand-query
           #:favorite-items
           #:favorite-text)
  (:documentation "The config file of the user: a Lisp file, in the
package YOGI-USER, that is read when yogi starts and when it is told to
read it again, to bind keys, define commands, choose a theme and change
settings, with DEFINE-KEY, DEFINE-COMMAND, DEFINE-THEME and SETTING.

A file that fails is no reason for yogi not to start: what it did before
the error stays, the error is said on the status line and kept in the
messages, and yogi goes on. Reading the file again does what it says
once more, on top of what is there, so a key that was taken out of the
file stays bound until yogi is started anew.

What the popup under the address bar lists, whatever
draws it: the places of the history, in lanes, the favorites, and the
commands of the palette, with how they are written and ordered. A query
starting with > asks for the palette, and one starting with ~ is a place
under the home directory."))

(in-package :yogi/workbench/startup)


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
    (funcall (if problems #'alert #'say)
             frame
             (format nil "~A~A" prefix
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


;;; Lookup

(defparameter *long-place* 40
  "The length from which a place in the history is written with ~ for the
home directory, as a place shorter than that is written in full.")

(defun place-text (path)
  "Return PATH as it is shown in the history: in full, but when it is
longer than *LONG-PLACE*, with the home directory written as ~."
  (let* ((home (home-directory))
         (end (length home)))
    (cond ((<= (length path) *long-place*) path)
          ((string= path home) "~")
          ((and (string/= home "/")
                (> (length path) end)
                (string= home path :end2 end)
                (char= (char path end) #\/))
           (concatenate 'string "~" (subseq path end)))
          (t path))))

(defun history-lanes (outline)
  "Return a hash table of the lane of each place in OUTLINE, the pairs of
depth and place of HISTORY-OUTLINE. The way the first visits went is one
lane, and each branch that was taken from a place instead of going on is
a lane to the right of it."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (item outline table)
      (let* ((node (cdr item))
             (parent (node-parent node)))
        (setf (gethash node table)
              (if parent
                  (+ (gethash parent table)
                     (if (eq node (first (node-children parent))) 0 1))
                  0))))))

(defun commands-text-p (text)
  "True when TEXT, what is typed in the address bar, asks for a command:
it starts with >."
  (and (plusp (length text))
       (char= (char text 0) #\>)))

(defun palette-query (text)
  "Return what is asked for in TEXT, which COMMANDS-TEXT-P holds for: what
follows the >, without the spaces around it."
  (string-trim " " (subseq text 1)))

(defparameter *modal-keymaps*
  '(:prompt :location-entry :basket :shelf-list :history :editor :lisp
    :auto-fill :search :search-list :search-panel :search-panel-list
    :find-panel)
  "The keymaps of keys that only mean something while one thing is being
done, such as answering a question. Their commands are not for the
palette.")

(defun palette-commands ()
  "Return the names of the commands the palette lists, sorted: the ones
for a view or a frame, which a key of a part of the window, such as a
question being asked, is not the only way to."
  (remove-if-not
   (lambda (name)
     (and (member (command-context name) '(:view :frame))
          (notany (lambda (keymap) (member keymap *modal-keymaps*))
                  (command-keymaps name))))
   (command-names)))

(defun palette-order (names &optional (recent *recent-commands*)
                                       (count #'command-count))
  "Return NAMES with the ones that were run first, the one that COUNT,
a function, says was run most often first, and the one in RECENT, a list
with the last one first, that was run later first among equals. The
others follow in their order."
  (let ((used (remove-if-not (lambda (name) (member name names))
                             recent)))
    (append (stable-sort (copy-list used) #'> :key count)
            (remove-if (lambda (name) (member name used)) names))))

(defun command-text (name)
  "Return the name of the command NAME as the palette shows it: in small
letters, without the colon."
  (string-downcase (symbol-name name)))

(defun first-sentence (text)
  "Return the first sentence of TEXT, on one line."
  (let ((end (or (search ". " text) (position #\Newline text))))
    (substitute #\Space #\Newline
                (string-right-trim "." (subseq text 0 end)))))

(defun expand-query (query)
  "Return QUERY with a ~ at its start, for the home directory, written
out."
  (if (and (plusp (length query))
           (char= (char query 0) #\~)
           (or (= (length query) 1) (char= (char query 1) #\/)))
      (concatenate 'string (home-directory) (subseq query 1))
      query))

(defun favorite-items (baskets)
  "Return the items of BASKETS that the list of favorites shows: those of
the baskets that are not drives, in the order of the baskets."
  (loop :for basket :in baskets
        :unless (basket-ejectable-p basket)
          :append (basket-items basket)))

(defun favorite-text (item)
  "Return the text a query is matched against for the favorite ITEM: its
name and its path, so either finds it."
  (format nil "~A ~A" (item-name item) (item-path item)))
