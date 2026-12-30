(defpackage :yogi/workbench/echelon
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-display-name
                #:buffer-kind
                #:buffer-name
                #:buffer-store
                #:editor-point
                #:preview-buffer-source
                #:scratch-buffer
                #:special-buffer-p
                #:splash-buffer-icon
                #:splash-buffer-title
                #:text-buffer-modified-p
                #:text-buffer-path)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/mode
                #:buffer-mode
                #:mode-label)
  (:import-from :yogi/core/dired
                #:listed-entries
                #:directory-location
                #:directory-flags
                #:directory-marks
                #:directory-show-hidden-p
                #:human-size)
  (:import-from :yogi/core/process
                #:disable-doas
                #:doas-active-p
                #:job-name
                #:running-jobs)
  (:import-from :yogi/core/files
                #:complete-path
                #:entry-directory-p
                #:entry-size
                #:free-space
                #:writable-p)
  (:import-from :yogi/core/text
                #:store-length
                #:store-line-count
                #:store-line-start
                #:store-offset-line)
  (:import-from :yogi/workbench/editor
                #:editor-state)
  (:import-from :yogi/workbench/faces
                #:file-icon-name)
  (:import-from :yogi/workbench/window
                #:alert-pane
                #:entry-at-point
                #:focus-entries
                #:pane-buffer
                #:pane-directory
                #:pane-editors
                #:pane-listing-p
                #:pane-mode
                #:pane-prompt
                #:refresh-echelon
                #:show-status
                #:status-text
                #:toggle-hidden-listing
                #:toggle-view-mode)
  (:import-from :yogi/core/keymap
                #:*before-command-functions*
                #:bind-key
                #:define-command
                #:modifier-key-p
                #:run-key)
  (:export #:segment
           #:segment-name
           #:segment-side
           #:segment-order
           #:segment-say
           #:segment-click
           #:segment-tooltip
           #:segment-icon
           #:segment-icon-name
           #:segment-warning-p
           #:segment-silver-p
           #:segment-mark
           #:define-segment
           #:side-segments
           #:segment-names
           #:segment-text
           #:items-text
           #:*notice-functions*
           #:notice-text
           #:notice-time
           #:note-notice
           #:notices
           #:unread-notices
           #:read-notices
           #:pending-keys-text
           #:pending-text-p
           #:*echo-functions*
           #:echo-text
           #:echo-label
           #:note-echo
           #:clear-echo
           #:current-echo
           #:echo-live-p
           #:echo-segment-text
           #:processes-text
           #:line-count
           #:cursor-position
           #:position-text
           #:lines-text
           #:name-text
           #:kind-icon
           #:access-icon
           #:unsaved-p
           #:unsaved-icon
           #:special-p
           #:special-icon
           #:prompt
           #:make-prompt
           #:prompt-kind
           #:prompt-question
           #:prompt-function
           #:typed-prompt-p
           #:matches-text
           #:open-prompt
           #:close-prompt
           #:prompt-input
           #:show-completion
           #:finish-prompt
           #:prompt-key
           #:ask-yes-or-no
           #:ask-path
           #:ask-choice
           #:ask-bar-text
           #:ask-in-bar
           #:ask-secret
           #:ask-text)
  (:documentation "What the echelon says: a line of small segments that
say how things stand, as the mode line of Emacs does, and as a code
editor has along the bottom of its window. It is one for the window, and
says what is true of the pane that has the focus.

The left side is about what the pane shows: the icon of the kind of file,
whether it can be written, its name, where the cursor is in it, as a line
and a column, and how many lines or entries it has. A directory has no
cursor, and says how many entries it lists and how many of them are
marked in place of the lines. The right side is about what is going on
and in what mode: the jobs that run, the files that are marked or free
room, how a directory is shown, doas, and the mode of a text, last. A
segment is defined with DEFINE-SEGMENT, from a function that returns its
text for a view, and none when it has nothing to say, and, if it has an
icon, a function that returns its name. One that has a function to call
when it is clicked is a button, so that a mode can be changed from where
it is shown.

What a command says about what it did is an echo, as in Emacs: the
last segment of the left side shows it, cut at 24 characters, until the
time of the setting :ECHO-SECONDS has gone, or, when that is NIL, until
the next command runs. What went wrong, and what a job or an evaluation
says when it ends, is an alert, which is not a segment but a notice: it
is kept, newest first, for a toolkit to show for a while and to list, as
the bell of a code editor does. Both are kept in the messages, tagged
[echo] or [alert]. The keys of a prefix that wait for the next one are a
segment, as they are in Emacs.

What a segment says comes from the active pane at that moment, so the
window asks the echelon to say it again whenever that may have changed.
A toolkit draws the segments.

The questions a pane asks, whatever draws them. A
question is either one to answer with a key, y or n, or one to answer
with a path, typed in an entry where Tab completes, Enter gives the
answer and Escape or Control+G gives up. A secret, such as a password, is
typed in the same way, with no completion and with the letters hidden.
While one is open, no other key does anything.

A toolkit shows the question, with methods of OPEN-PROMPT, CLOSE-PROMPT,
PROMPT-INPUT and SHOW-COMPLETION, and sends the keys to PROMPT-KEY."))

(in-package :yogi/workbench/echelon)


;;; Code:

(defstruct (segment (:conc-name segment-) (:copier nil))
  "One thing the echelon says. NAME is a keyword, SIDE :LEFT or :RIGHT,
and ORDER puts it among the others of its side, the lowest first. SAY is
a function of a view that returns the words, or NIL for none, CLICK a
function of a view to call on a click, or NIL, TOOLTIP what a pointer
resting on it is told, and ICON a function of a view that returns the
name of the icon it shows before its words, or NIL for none, and WARN a
function of a view that returns true when it is to be drawn as a warning,
or :SILVER when it is to be drawn in silver."
  (name nil :read-only t)
  (side :left :read-only t)
  (order 0 :read-only t)
  (say nil :read-only t)
  (click nil :read-only t)
  (tooltip nil :read-only t)
  (icon nil :read-only t)
  (warn nil :read-only t))

(defvar *segments* '()
  "The segments that are defined, in no particular order.")

(defun define-segment (name side order text
                       &key click tooltip icon warn)
  "Define the segment NAME, which goes on SIDE, :LEFT or :RIGHT, at
ORDER. TEXT is a function of a view that returns what it says, or NIL.
CLICK, a function of a view, makes it a button. ICON is a function of a
view that returns the name of an icon, or NIL. WARN is a function of a
view that returns true when the segment is to be drawn as a warning, or
:SILVER when it is to be drawn in silver. A
segment with an icon and no words is the icon alone. Defining a name again
replaces it.
Return NAME."
  (check-type name keyword)
  (check-type side (member :left :right))
  (setf *segments* (remove name *segments* :key #'segment-name))
  (push (make-segment :name name :side side :order order :say text
                      :click click :tooltip tooltip :icon icon :warn warn)
        *segments*)
  name)

(defun side-segments (side)
  "Return the segments on SIDE, :LEFT or :RIGHT, in the order they are
shown."
  (sort (remove side *segments* :key #'segment-side :test-not #'eq)
        #'< :key #'segment-order))

(defun segment-names (side)
  "Return the names of the segments on SIDE, :LEFT or :RIGHT, in the
order they are shown."
  (mapcar #'segment-name (side-segments side)))

(defun segment-text (name view)
  "Return what the segment NAME says about VIEW, or NIL when it says
nothing or an error stops it, which never reaches the window."
  (let ((segment (find name *segments* :key #'segment-name)))
    (and segment
         (handler-case (funcall (segment-say segment) view)
           (error () nil)))))

(defun segment-mark (name view)
  "Return how the segment NAME is to be drawn for VIEW: T for a warning,
:SILVER for silver, or NIL for as it is, which is also when it has no way
to tell, or an error stops it."
  (let ((segment (find name *segments* :key #'segment-name)))
    (and segment
         (segment-warn segment)
         (handler-case (let ((mark (funcall (segment-warn segment) view)))
                         (cond ((eq mark :silver) :silver)
                               (mark t)))
           (error () nil)))))

(defun segment-warning-p (name view)
  "True when the segment NAME is to be drawn as a warning for VIEW."
  (eq (segment-mark name view) t))

(defun segment-silver-p (name view)
  "True when the segment NAME is to be drawn in silver for VIEW."
  (eq (segment-mark name view) :silver))

(defun segment-icon-name (name view)
  "Return the name of the icon that the segment NAME shows for VIEW, or
NIL when it has none, or an error stops it."
  (let ((segment (find name *segments* :key #'segment-name)))
    (and segment
         (segment-icon segment)
         (handler-case (funcall (segment-icon segment) view)
           (error () nil)))))


;;; Notices

(defstruct (notice (:copier nil) (:constructor make-notice (text time)))
  "Something yogi said: its TEXT, and the universal TIME it was said."
  (text "" :type string :read-only t)
  (time 0 :type integer :read-only t))

(defvar *notices* '()
  "What yogi said, newest first, as notices. Not more than *NOTICE-LIMIT*.")

(defvar *notice-limit* 50
  "How many notices are kept.")

(defvar *unread* 0
  "How many notices came since they were last read.")

(defvar *notice-functions* '()
  "Functions called with each new notice, for a toolkit to show it.")

(defun note-notice (text)
  "Keep TEXT as a notice, and tell the *NOTICE-FUNCTIONS*. Return the
notice."
  (let ((notice (make-notice text (get-universal-time))))
    (push notice *notices*)
    (when (> (length *notices*) *notice-limit*)
      (setf *notices* (subseq *notices* 0 *notice-limit*)))
    (incf *unread*)
    (dolist (function *notice-functions*)
      (ignore-errors (funcall function notice)))
    notice))

(defun notices ()
  "Return the notices, newest first."
  (copy-list *notices*))

(defun unread-notices ()
  "Return how many notices came since they were last read."
  *unread*)

(defun read-notices ()
  "Say that the notices were read."
  (setf *unread* 0))


;;; Echoes

(define-setting :echo-seconds 5
  :type '(or null (real (0)))
  :kind :config
  :documentation "How many seconds the echo of a command stays in the
echelon. NIL keeps it until the next command runs.")

(defconstant +echo-width+ 24
  "How many characters an echo shows at most, the dots of a cut one
included.")

(defstruct (echo (:copier nil) (:constructor make-echo (text)))
  "What a command said about what it did: its TEXT."
  (text "" :type string :read-only t))

(defvar *echo* nil
  "The echo that the echelon shows now, or NIL when it shows none.")

(defvar *echo-functions* '()
  "Functions called with the echo, or NIL when it went, for a toolkit
to show it, and to take it away when :ECHO-SECONDS has gone.")

(defun current-echo ()
  "Return the echo that is shown now, or NIL."
  *echo*)

(defun echo-label (text)
  "Return the first line of TEXT, cut to +ECHO-WIDTH+ characters, with
three dots in place of what was cut."
  (let* ((line (subseq text 0 (position #\Newline text)))
         (cut (> (length line) +echo-width+)))
    (if cut
        (concatenate 'string
                     (string-right-trim " " (subseq line 0 (- +echo-width+
                                                              3)))
                     "...")
        line)))

(defun note-echo (text)
  "Make TEXT the echo, and tell the *ECHO-FUNCTIONS*. An empty TEXT
clears it. Return the echo, or NIL."
  (if (zerop (length text))
      (progn (clear-echo) nil)
      (let ((echo (make-echo text)))
        (setf *echo* echo)
        (dolist (function *echo-functions*)
          (ignore-errors (funcall function echo)))
        echo)))

(defun clear-echo (&optional echo)
  "Take the echo away, and tell the *ECHO-FUNCTIONS*, when there is one.
When ECHO is given, only if it is the one that is shown, so that an old
echo does not take a newer one away."
  (when (and *echo* (or (null echo) (eq echo *echo*)))
    (setf *echo* nil)
    (dolist (function *echo-functions*)
      (ignore-errors (funcall function nil)))
    t))

(defun echo-live-p (echo)
  "True when ECHO is the one that is shown."
  (and echo (eq echo *echo*)))

(defun echo-segment-text (view)
  "Return what the echo segment says: the echo, cut, or NIL for none."
  (declare (ignore view))
  (and *echo* (echo-label (echo-text *echo*))))

(defun clear-echo-before-command ()
  "Take the echo away when the command that runs now is the next one,
which is when :ECHO-SECONDS is NIL. With a number of seconds, the echo
goes when they have passed, and no sooner."
  (unless (setting :echo-seconds)
    (clear-echo)))

(pushnew 'clear-echo-before-command *before-command-functions*)


;;; What the Segments Say

(defun pending-text-p (text)
  "True when TEXT is the keys of a prefix that wait for the next one,
which the status line says as they end in a dash."
  (and (> (length text) 2)
       (string= " -" text :start2 (- (length text) 2))))

(defun pending-keys-text (view)
  "Return the keys of a prefix that wait for the next one, which the
status line of VIEW says as they end in a dash, or NIL."
  (let ((text (status-text view)))
    (and (pending-text-p text) text)))

(defun processes-text (jobs)
  "Return what to say about JOBS, the jobs that run: the name of the one
there is, or how many there are, or NIL for none."
  (cond ((null jobs) nil)
        ((null (rest jobs))
         (format nil "~A..." (job-name (first jobs))))
        (t (format nil "~D jobs..." (length jobs)))))

(defun items-text (browser)
  "Return how many entries BROWSER lists, and how many of them are
marked, and how many are flagged for deletion."
  (format nil "~D item~:P~@[, ~D marked~]~@[, ~D flagged~]"
          (length (listed-entries browser))
          (and (directory-marks browser) (length (directory-marks browser)))
          (and (directory-flags browser)
               (length (directory-flags browser)))))

(defvar *free-space* (make-hash-table :test #'equal)
  "What FREE-TEXT knows: the time free space was asked for, and the
answer, by place.")

(defun cached-free-space (place)
  "Return the free space where PLACE is, asking again only when the last
answer is more than a few seconds old, since the echelon asks often."
  (let ((known (gethash place *free-space*))
        (now (get-universal-time)))
    (if (and known (< (- now (car known)) 5))
        (cdr known)
        (cdr (setf (gethash place *free-space*)
                   (cons now (free-space place)))))))

(defun free-text (view)
  "Return how much space is free where the browser of VIEW is."
  (let ((bytes (cached-free-space
                (directory-location (pane-directory view)))))
    (and bytes (format nil "~A free" (human-size bytes)))))

(defun selection-text (view)
  "Return the size of the selected entry of VIEW, if it is a file."
  (let ((entry (entry-at-point view)))
    (and entry
         (not (entry-directory-p entry))
         (human-size (entry-size entry)))))

(define-segment :pending :left 50
  #'pending-keys-text
  :tooltip "The keys typed so far")

(define-segment :echo :left 60 #'echo-segment-text
  :icon (lambda (view)
          (declare (ignore view))
          (and *echo* "yogi-echo-symbolic"))
  :tooltip "What the last command said")

(define-segment :process :right 0
  (lambda (view)
    (declare (ignore view))
    (processes-text (running-jobs)))
  :tooltip "What yogi is working on")

(define-segment :doas :right 40
  (lambda (view)
    (declare (ignore view))
    (and (doas-active-p) "doas"))
  :click (lambda (view)
           (disable-doas)
           (refresh-echelon view))
  :tooltip "File operations are done as root; click to stop")

(defun listing-only (function)
  "Return a function of a view that says what FUNCTION says for it when
the pane shows a directory, and nothing when it shows a text, which has
no entries, no size and no hidden files."
  (lambda (view)
    (and (pane-listing-p view)
         (funcall function view))))

(define-segment :mode :right 110
  (lambda (view)
    (let ((buffer (pane-buffer view)))
      (and (eq (buffer-kind buffer) :text)
           (mode-label (buffer-mode buffer)))))
  :tooltip "The mode of the text")

(define-segment :view-mode :right 100
  (listing-only
   (lambda (view)
     (if (eq (pane-mode view) :grid) "Grid" "List")))
  :click #'toggle-view-mode
  :tooltip "Switch between list and grid")

(define-segment :hidden :right 30
  (listing-only
   (lambda (view)
     (and (directory-show-hidden-p (pane-directory view))
          "Hidden files shown")))
  :click (lambda (view)
           (toggle-hidden-listing view))
  :tooltip "Hide the hidden files")

(define-segment :selection :right 5 (listing-only #'selection-text)
  :tooltip "Size of the selected file")

(define-segment :free :right 20 (listing-only #'free-text)
  :tooltip "Space free where this folder is")


;;; The Left Side

(defun line-count (store)
  "Return the number of lines of the text in STORE, as an editor counts
them: a line that ends the text and is empty is not one more."
  (let ((count (store-line-count store)))
    (if (and (> count 1)
             (eql (store-line-start store (1- count))
                  (store-length store)))
        (1- count)
        count)))

(defun cursor-position (store offset)
  "Return the line, counted from 1, and the column, counted from 0, of the
character at OFFSET in STORE, as two values."
  (let ((line (store-offset-line store offset)))
    (values (1+ line)
            (- offset (or (store-line-start store line) 0)))))

(defun editor-of-text (view)
  "Return the state of the editor of the text VIEW shows, or NIL when it
shows no text or the editor is not there yet."
  (let ((buffer (pane-buffer view)))
    (and (eq (buffer-kind buffer) :text)
         (let ((editor (gethash buffer (pane-editors view))))
           (and editor (editor-state editor))))))

(defun position-text (view)
  "Return where the cursor of the text of VIEW is, as line:column, or NIL
when it shows no text."
  (let ((state (editor-of-text view)))
    (and state
         (multiple-value-bind (line column)
             (cursor-position (buffer-store (pane-buffer view))
                              (editor-point state))
           (format nil "~:D:~D" line column)))))

(defun lines-text (view)
  "Return how many lines the text of VIEW has, or how many entries the
directory it shows lists, or NIL for what is neither."
  (let ((buffer (pane-buffer view)))
    (case (buffer-kind buffer)
      (:text (let ((count (line-count (buffer-store buffer))))
               (format nil "~:D line~:P" count)))
      (:directory (items-text (pane-directory view))))))

(defun name-text (view)
  "Return the name of what VIEW shows: the name of the file, with a star
when it has changes that are not written, or the name of the folder."
  (let ((buffer (pane-buffer view)))
    (case (buffer-kind buffer)
      (:directory
       (let* ((place (string-right-trim "/"
                                        (directory-location
                                         (pane-directory view))))
              (slash (position #\/ place :from-end t)))
         (if (plusp (length place))
             (subseq place (if slash (1+ slash) 0))
             "/")))
      (:text (if (special-buffer-p buffer)
                 (buffer-display-name buffer)
                 (format nil "~A~:[~;*~]" (buffer-name buffer)
                         (text-buffer-modified-p buffer))))
      (:search "Search")
      (:scribe "Scribe")
      (:splash (splash-buffer-title buffer))
      (:messages "Messages")
      (:viewer (buffer-name buffer))
      (:diff (buffer-name buffer))
      (:preview (format nil "Preview of ~A"
                        (buffer-name (preview-buffer-source buffer))))
      (t ""))))

(defun kind-icon (view)
  "Return the name of the icon of the kind of what VIEW shows."
  (let ((buffer (pane-buffer view)))
    (case (buffer-kind buffer)
      (:directory "yogi-folder-symbolic")
      (:text (file-icon-name (buffer-name buffer)))
      (:search "yogi-search-symbolic")
      (:scribe "yogi-lambda-symbolic")
      (:splash (splash-buffer-icon buffer))
      (:messages "yogi-buffers-symbolic")
      (:preview "view-reveal-symbolic")
      (:viewer (file-icon-name (buffer-name buffer)))
      (:diff "yogi-branch-symbolic")
      (t nil))))

(defun unsaved-p (view)
  "True when VIEW shows a text that has changes that are not written."
  (let ((buffer (pane-buffer view)))
    (and (eq (buffer-kind buffer) :text)
         (not (special-buffer-p buffer))
         (text-buffer-modified-p buffer))))

(defun unsaved-icon (view)
  "Return the name of the icon that says VIEW shows a text with changes
that are not written, or NIL when it does not."
  (and (unsaved-p view) "yogi-save-symbolic"))

(defun special-p (view)
  "True when VIEW shows a buffer that is neither a file nor a folder: the
messages, a search, a difference, a preview, the splash and the scratch."
  (special-buffer-p (pane-buffer view)))

(defun name-mark (view)
  "Return how the name of VIEW is drawn: T as a warning when its text has
changes that are not written, :SILVER for a special buffer, or NIL."
  (cond ((unsaved-p view) t)
        ((special-p view) :silver)))

(defun special-icon (view)
  "Return the name of the icon that says VIEW shows the scratch buffer, or
NIL for any other."
  (and (typep (pane-buffer view) 'scratch-buffer) "yogi-lisp-symbolic"))

(defun access-icon (view)
  "Return the name of the icon that says whether the file or the folder
that VIEW shows can be written: a lock when it cannot, a pencil when it
can. A text that has no file yet can be written. NIL for what is neither
a file nor a folder."
  (let* ((buffer (pane-buffer view))
         (place (case (buffer-kind buffer)
                  (:directory (directory-location (pane-directory view)))
                  (:text (text-buffer-path buffer)))))
    (case (buffer-kind buffer)
      ((:directory :text)
       (if (or (null place) (not (probe-file place)) (writable-p place))
           "yogi-edit-symbolic"
           "yogi-lock-symbolic"))
      (t nil))))

(define-segment :kind :left 0 (constantly nil)
  :icon #'kind-icon
  :tooltip "The kind of file")

(define-segment :access :left 5 (constantly nil)
  :icon #'access-icon
  :tooltip "Whether the file can be written")

(define-segment :special :left 6 (constantly nil)
  :icon #'special-icon
  :tooltip "Notes in Lisp that are not kept")

(define-segment :unsaved :left 7 (constantly nil)
  :icon #'unsaved-icon
  :warn #'unsaved-p
  :tooltip "The text has changes that are not saved")

(define-segment :name :left 10 #'name-text
  :warn #'name-mark
  :tooltip "What the pane shows")

(define-segment :position :left 20 #'position-text
  :tooltip "The line and column of the cursor")

(define-segment :lines :left 30 #'lines-text
  :tooltip "How many lines or entries there are")


;;; Minibuffer

(defstruct (prompt (:copier nil))
  "A question being asked: its KIND, :CONFIRM, :PATH, :TEXT or :SECRET,
the QUESTION, and the FUNCTION to call with the answer, which for :PATH,
:TEXT and :SECRET is the text typed and for :CONFIRM nothing."
  (kind :confirm :read-only t)
  (question "" :type string :read-only t)
  (function nil :read-only t))

(defun typed-prompt-p (prompt)
  "True when PROMPT is answered with text typed in an entry."
  (member (prompt-kind prompt) '(:path :text :secret)))

(defun matches-text (matches)
  "Return the names MATCHES as a line for the status bar, no more than
eight of them."
  (format nil "~{~A~^  ~}~:[~; ...~]"
          (subseq matches 0 (min 8 (length matches)))
          (> (length matches) 8)))


;;; What a toolkit draws

(defgeneric open-prompt (view prompt text)
  (:documentation "Show PROMPT in VIEW. For a typed question, the entry
holds TEXT to begin with and has the focus, and hides what is typed in it
if the question is for a secret."))

(defgeneric close-prompt (view prompt)
  (:documentation "Take the question PROMPT away from VIEW, and wipe what
was typed for a secret."))

(defgeneric prompt-input (view)
  (:documentation "Return the text typed in the question of VIEW."))

(defgeneric show-completion (view text question)
  (:documentation "Put TEXT in the entry of the question of VIEW, with the
cursor at its end, and say QUESTION as the question."))


;;; Asking

(defun start-prompt (view prompt text)
  "Show PROMPT in VIEW, with TEXT in the entry if it takes typing."
  (setf (pane-prompt view) prompt)
  (open-prompt view prompt text))

(defun finish-prompt (view accepted &optional text)
  "Close the question being asked in VIEW. When ACCEPTED, call its
function with TEXT, if it is a question for typed text. What goes wrong
there is said on the status line."
  (let ((prompt (pane-prompt view)))
    (when prompt
      (close-prompt view prompt)
      (setf (pane-prompt view) nil)
      (focus-entries view)
      (show-status view)
      (when accepted
        (handler-case (if (typed-prompt-p prompt)
                          (funcall (prompt-function prompt) text)
                          (funcall (prompt-function prompt)))
          (error (condition)
            (alert-pane view (princ-to-string condition))))))))

(defun ask-yes-or-no (view question function)
  "Ask QUESTION in VIEW, to be answered with y or n, and call FUNCTION,
with no arguments, if the answer is y."
  (start-prompt view
                (make-prompt :kind :confirm
                             :question (format nil "~A (y or n)" question)
                             :function function)
                nil))

(defgeneric ask-in-bar (view question text function &key kind choices)
  (:documentation "Ask QUESTION in the address bar of VIEW, which then
holds TEXT, and call FUNCTION with the answer. KIND says what the answer
is, and what is listed under the bar: :DIRECTORIES, the default, for a
place, with the folders that match, :TEXT for any text, with nothing
listed, and :CHOICES for one of CHOICES, a list of strings, which are
listed and which what is typed narrows down. Return true when the bar was
used, and NIL when VIEW has no address bar to ask in.")
  (:method (view question text function &key kind choices)
    (declare (ignore view question text function kind choices))
    nil))

(defun ask-path (view question text function)
  "Ask QUESTION in VIEW, to be answered with a path, and call FUNCTION
with what was typed. The path is typed in the address bar, with the
folders that match listed under it, when VIEW has one, or else in an entry
that starts out holding TEXT at the bottom."
  (or (ask-in-bar view question text function)
      (start-prompt view
                    (make-prompt :kind :path :question question
                                 :function function)
                    text)))

(defun ask-text (view question function)
  "Ask QUESTION in VIEW, to be answered with any text typed in an entry,
and call FUNCTION with what was typed. Tab does not complete it. This is
for a question about what the pane shows, as a search in it is."
  (start-prompt view
                (make-prompt :kind :text :question question
                             :function function)
                ""))

(defun ask-bar-text (view question function)
  "Ask QUESTION in VIEW, to be answered with any text, and call FUNCTION
with what was typed. This is for a question that is not about what the
pane shows. The text is typed in the address bar, with nothing listed
under it, when VIEW has one, or else in an entry at the bottom."
  (or (ask-in-bar view question "" function :kind :text)
      (start-prompt view
                    (make-prompt :kind :text :question question
                                 :function function)
                    "")))

(defun ask-choice (view question choices function)
  "Ask QUESTION in VIEW, to be answered with one of CHOICES, a list of
strings, and call FUNCTION with the one chosen. The choices are listed
under the address bar, when VIEW has one, and what is typed narrows them
down. Or else the answer is typed in an entry at the bottom."
  (or (ask-in-bar view question "" function :kind :choices
                                            :choices choices)
      (start-prompt view
                    (make-prompt :kind :text
                                 :question (format nil "~A (~{~A~^/~})"
                                                   question choices)
                                 :function function)
                    "")))

(defun ask-secret (view question function)
  "Ask QUESTION in VIEW, to be answered with a secret typed in an entry
that shows no letters, and call FUNCTION with what was typed."
  (start-prompt view
                (make-prompt :kind :secret :question question
                             :function function)
                ""))

(defun complete-prompt (view)
  "Complete the path in the entry of VIEW, as Tab does, and list the
directories that match after the question. Text and a secret are not
completed."
  (let ((question (prompt-question (pane-prompt view))))
    (when (member (prompt-kind (pane-prompt view)) '(:text :secret))
      (return-from complete-prompt nil))
    (multiple-value-bind (text matches)
        (complete-path (prompt-input view)
                       (directory-location (pane-directory view)))
      (show-completion view text
                       (if (rest matches)
                           (format nil "~A  [~A]" question
                                   (matches-text matches))
                           question)))))

(define-command :complete-prompt (view)
  "Complete the path typed in the question, as far as it goes."
  (complete-prompt view))

(define-command :cancel-prompt (view)
  "Give up the question."
  (finish-prompt view nil))

(bind-key :prompt "Tab" :complete-prompt)
(bind-key :prompt "Escape" :cancel-prompt)
(bind-key :prompt "C-g" :cancel-prompt)

(defun prompt-key (view keyval state)
  "Answer the question being asked in VIEW with the key KEYVAL. A
question for a key is answered by y, or given up with any other key. One
for a path takes the keys of the :PROMPT keymap, Tab, Escape and
Control+G; the rest go to the entry. Return true when the key was used,
and NIL when there is no question or the key is for the entry."
  (let ((prompt (pane-prompt view)))
    (when prompt
      (cond ((modifier-key-p keyval) nil)
            ((eq (prompt-kind prompt) :confirm)
             (finish-prompt view (member keyval '(121 89)))
             t)
            (t
             (run-key :prompt keyval state view))))))
