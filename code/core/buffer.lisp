(defpackage :yogi/core/buffer
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:job-running-p
                #:job-status
                #:start-job)
  (:import-from :yogi/core/files
                #:call-with-replacement-file
                #:merge-hits
                #:search-files)
  (:import-from :yogi/core/history
                #:history-current
                #:history-root
                #:make-history
                #:node-active
                #:node-children
                #:node-parent
                #:node-value
                #:step-back
                #:step-forward
                #:visit)
  (:import-from :yogi/core/decoration
                #:add-decoration
                #:decorations-edit
                #:make-decorations
                #:map-range)
  (:import-from :yogi/core/text
                #:load-text-store
                #:make-rope-store
                #:store-common-prefix
                #:store-common-suffix
                #:store-length
                #:store-rebase
                #:store-replace
                #:store-string
                #:store-write)
  (:export #:buffer
           #:buffer-name
           #:initial-store
           #:buffer-store
           #:buffer-size
           #:buffer-string
           #:buffer-modified-p
           #:marker
           #:make-marker
           #:marker-buffer
           #:marker-gravity
           #:marker-position
           #:set-marker
           #:delete-marker
           #:add-change-hook
           #:remove-change-hook
           #:begin-change-group
           #:end-change-group
           #:with-change-group
           #:buffer-replace
           #:buffer-insert
           #:buffer-delete
           #:buffer-edits
           #:buffer-undo
           #:buffer-redo
           #:buffer-undo-history
           #:mark-buffer-saved
           #:buffer-saves
           #:buffer-reload
           #:editor
           #:open-editor
           #:close-editor
           #:editor-buffer
           #:editor-point
           #:editor-mark
           #:editor-mark-kind
           #:editor-on-close
           #:set-mark
           #:clear-mark
           #:buffer-kind
           #:buffer-label
           #:buffer-display-name
           #:special-buffer-p
           #:text-buffer
           #:make-text-buffer
           #:text-buffer-path
           #:text-buffer-modified-p
           #:scratch-buffer
           #:make-scratch-buffer
           #:the-scratch-buffer
           #:buffer-locals
           #:buffer-explicit-mode
           #:buffer-decorations
           #:buffer-version
           #:buffer-edits-since
           #:decorate-from-snapshot
           #:*edit-log-size*
           #:*mode-hooks-function*
           #:neighbor-buffer
           #:buffer-viewed
           #:buffer-entries
           #:note-buffer-entry
           #:note-buffer-viewed
           #:recent-buffers
           #:*lisp-types*
           #:*scratch-text*
           #:preview-buffer
           #:preview-buffer-source
           #:find-preview-buffer
           #:ensure-preview-buffer
           #:messages-buffer
           #:make-messages-buffer
           #:the-messages-buffer
           #:messages-lines
           #:log-message
           #:watch-messages
           #:scribe-buffer
           #:make-scribe-buffer
           #:the-scribe-buffer
           #:splash-buffer
           #:splash-buffer-actions
           #:splash-buffer-icon
           #:splash-buffer-text
           #:splash-buffer-title
           #:the-extensions-buffer
           #:the-dired-buffer
           #:dired-splash
           #:the-buffers-buffer
           #:the-search-buffer
           #:the-yogit-buffer
           #:special-buffer
           #:make-special-buffer
           #:buffer-keymap
           #:search-buffer
           #:make-search-buffer
           #:search-buffer-root
           #:search-buffer-query
           #:search-buffer-hits
           #:search-buffer-looked
           #:search-buffer-hit-limit
           #:search-buffer-show-hidden-p
           #:start-search
           #:watch-search
           #:buffer-job
           #:buffer-status
           #:buffer-busy-p
           #:run-buffer-job
           #:cancel-buffer-job
           #:*buffers*
           #:watch-buffers
           #:notify-buffers
           #:register-buffer
           #:unregister-buffer
           #:find-buffer
           #:find-text-buffer
           #:rename-buffer-paths
           #:save-buffer-text
           #:buffer-reload-file)
  (:documentation "What a pane shows, as plain data with no GTK in sight.

A buffer has a name and a kind. A directory buffer, a listing, is
defined with the browsing, in the dired file. A TEXT-BUFFER stands for a
file that is edited, and a MESSAGES-BUFFER keeps what yogi has said. A
SPECIAL-BUFFER is one that no pane shows, such as the places of the
sidebar, which is used as the minibuffer is in Emacs. A SEARCH-BUFFER
holds what a search for files found. A buffer can be shown in any number
of panes; the open ones are in *BUFFERS*, in the order they were opened.

A buffer holds its text, behind STORE-LENGTH, STORE-STRING and
STORE-REPLACE, and the markers in it. A marker is a place in the text
that moves with it, to the left or the right of what is put in at it. The
text changes only through BUFFER-REPLACE, which moves the markers, keeps
the change for undo, and calls the change hooks, so that whatever shows
the text is told, whoever made the change. An EDITOR is what shows a
buffer: it has a cursor and a mark of its own, as markers, so any number
of them can show one buffer. The changes of a group, such as the edits of
one command, are taken back by BUFFER-UNDO as one.

A buffer may have work going on in the background, a JOB (see
YOGI/CORE/PROCESS), such as a search. Starting another cancels the one that
was running. What the work finds is put in the buffer on the main thread,
so a buffer is never touched from two threads at once.

Text is read and written as UTF-8. A file that is not text is not read,
so that saving cannot spoil it."))

(in-package :yogi/core/buffer)

;;; Code:

(defclass buffer ()
  ((name :initarg :name :accessor buffer-name :type string
         :documentation "The name the buffer goes by, which is unique.")
   (job :initform nil :accessor buffer-job
        :documentation "The work going on in the background for the
buffer, or the last that did, or NIL.")
   (store :initform nil :accessor buffer-%store
          :documentation "What holds the text, made when the text is
first asked for.")
   (markers :initform '() :accessor buffer-markers
            :documentation "The markers in the text.")
   (hooks :initform '() :accessor buffer-hooks
          :documentation "The functions called after each change.")
   (undo :initform (make-history nil :test #'eq)
         :accessor buffer-undo-history
         :documentation "The tree of the changes made to the text. Each
place holds a group of changes, in the order they were made, which undo
takes back and redo makes again; the root holds none, and is the text as
it was read. Going back and making another change adds a branch, so
what was taken back is not lost.")
   (saved-place :initform nil :accessor buffer-saved-place
                :documentation "The place of the undo tree that the text
was at when it was read or saved.")
   (open-group :initform '() :accessor buffer-open-group
               :documentation "The changes of the group being made.")
   (group-depth :initform 0 :accessor buffer-group-depth
                :documentation "How many groups are begun and not ended.")
   (modified-p :initform nil :accessor buffer-modified-p
               :documentation "True when the text has changed since it
was read or saved.")
   (saves :initform 0 :accessor buffer-saves
          :documentation "How many times the text was written to its file,
which a page that is drawn when the text is saved watches.")
   (locals :initform nil :accessor buffer-locals
           :documentation "The settings that have a value of their own in
this buffer, by name, in a table made when the first is set, or NIL.")
   (explicit-mode :initform nil :accessor buffer-explicit-mode
                  :documentation "The mode that was chosen for the buffer,
or NIL when its mode is told by what it holds.")
   (%decorations :initform nil :accessor buffer-%decorations
                 :documentation "The decorations of the text, made when
the first is asked for, or NIL.")
   (version :initform 0 :accessor buffer-version
            :documentation "How many changes the text has had, as a
count that only goes up, and that work done on a copy is told it by.")
   (edit-log :initform nil :accessor buffer-edit-log
             :documentation "The last changes, newest first, each
(VERSION START DELETED INSERTED), as many as *EDIT-LOG-SIZE* allows.")
   (edit-log-count :initform 0 :accessor buffer-edit-log-count
                   :documentation "How many changes the log has.")
   (viewed :initform 0 :accessor buffer-viewed
           :documentation "When a pane last showed the buffer to be looked
at, as a count that only goes up, or 0 when none has.")
   (entries :initform '() :accessor buffer-entries
            :documentation "The names of the views of the rail that showed
the buffer, the one that showed it first first. It is one buffer for all
of them, and a stack in each."))
  (:documentation "What a pane shows. It holds a text, with the markers in
it, whatever the kind of the buffer, though only some kinds have one."))

(defmethod initialize-instance :after ((buffer buffer) &key)
  "The text of a new buffer is as it was read, which is the root of its
undo tree."
  (setf (buffer-saved-place buffer)
        (history-root (buffer-undo-history buffer))))

(defun buffer-status (buffer)
  "Return what the work of BUFFER is up to: :IDLE when it has had none,
else :RUNNING, :DONE, :FAILED or :CANCELLED."
  (if (buffer-job buffer)
      (job-status (buffer-job buffer))
      :idle))

(defun buffer-busy-p (buffer)
  "True while work is going on in the background for BUFFER."
  (and (buffer-job buffer) (job-running-p (buffer-job buffer)) t))

(defun cancel-buffer-job (buffer)
  "Stop the work going on for BUFFER, if there is some. Return BUFFER."
  (when (buffer-job buffer)
    (job-cancel (buffer-job buffer)))
  buffer)

(defun run-buffer-job (buffer work &key (name "job") on-result on-done
                                     on-error)
  "Run WORK in the background for BUFFER, as START-JOB does, after
cancelling what was going on. The functions are called on the main
thread, and the buffers are told when the work is over, since what a
list of them shows may change. Return the job."
  (cancel-buffer-job buffer)
  (setf (buffer-job buffer)
        (start-job work
                   :name name
                   :on-result on-result
                   :on-done (lambda (value)
                              (when on-done (funcall on-done value))
                              (notify-buffers))
                   :on-error (lambda (condition)
                               (when on-error
                                 (funcall on-error condition))
                               (notify-buffers)))))

;;; Text

(defgeneric initial-store (buffer)
  (:documentation "Return the store of the text BUFFER starts with, which
is made the first time the text is asked for.")
  (:method ((buffer buffer))
    (make-rope-store "")))

(defun buffer-store (buffer)
  "Return the store of the text of BUFFER, making it the first time."
  (or (buffer-%store buffer)
      (setf (buffer-%store buffer) (initial-store buffer))))

(defun buffer-size (buffer)
  "Return the number of characters in the text of BUFFER."
  (store-length (buffer-store buffer)))

(defun buffer-string (buffer &optional (start 0) end)
  "Return the text of BUFFER from START up to END, which is the end of
the text when not given."
  (store-string (buffer-store buffer) start (or end (buffer-size buffer))))

(defun text-buffer-modified-p (buffer)
  "True when the text of BUFFER has changed since it was read or saved."
  (buffer-modified-p buffer))

(defun (setf text-buffer-modified-p) (value buffer)
  "Say that the text of BUFFER has, or has not, changed since it was
read or saved."
  (setf (buffer-modified-p buffer) value))


;;; Markers

(defclass marker ()
  ((buffer :initarg :buffer :reader marker-buffer
           :documentation "The buffer the marker is a place in.")
   (position :initarg :position :accessor %marker-position)
   (gravity :initarg :gravity :reader marker-gravity
            :documentation "Which way the marker goes when text is put
in at it: :LEFT stays before the text, :RIGHT goes after it."))
  (:documentation "A place in the text of a buffer that moves as the text
is changed, so that it stays by the same words."))

(defun marker-position (marker)
  "Return the offset of MARKER in its buffer."
  (%marker-position marker))

(defun make-marker (buffer position &key (gravity :left))
  "Return a marker at POSITION in BUFFER, which keeps track of it. When
text is put in at the marker, it stays before that text for GRAVITY
:LEFT and goes after it for :RIGHT."
  (let ((marker (make-instance 'marker
                               :buffer buffer
                               :position (clamp position 0
                                                (buffer-size buffer))
                               :gravity gravity)))
    (push marker (buffer-markers buffer))
    marker))

(defun clamp (number low high)
  "Return NUMBER, or LOW or HIGH when it is beyond them."
  (max low (min high number)))

(defun set-marker (marker position)
  "Move MARKER to POSITION, or to an end of the text when that is
beyond it. Return the position it is at."
  (setf (%marker-position marker)
        (clamp position 0 (buffer-size (marker-buffer marker)))))

(defun delete-marker (marker)
  "Let go of MARKER: it no longer moves with the text."
  (let ((buffer (marker-buffer marker)))
    (setf (buffer-markers buffer) (delete marker (buffer-markers buffer))))
  nil)

(defvar *edit-log-size* 1000
  "How many of the last changes of a buffer are kept, for work that was
done on the text as it was and has to be moved to what it is.")

(defun buffer-decorations (buffer)
  "Return the decorations of BUFFER, which move with its text."
  (or (buffer-%decorations buffer)
      (setf (buffer-%decorations buffer) (make-decorations))))

(defun note-change (buffer start deleted inserted)
  "Do what a change of the text of BUFFER means to what is kept for it,
other than the markers: count it, put it in the log, and move the
decorations. DELETED and INSERTED are how many characters."
  (let ((version (incf (buffer-version buffer))))
    (push (list version start deleted inserted) (buffer-edit-log buffer))
    (when (> (incf (buffer-edit-log-count buffer)) (* 2 *edit-log-size*))
      (setf (buffer-edit-log buffer)
            (subseq (buffer-edit-log buffer) 0 *edit-log-size*)
            (buffer-edit-log-count buffer) *edit-log-size*)))
  (when (buffer-%decorations buffer)
    (decorations-edit (buffer-%decorations buffer) start deleted inserted)))

(defun buffer-edits-since (buffer version)
  "Return the changes made to the text of BUFFER after it had VERSION, as
(START DELETED INSERTED) with counts of characters, oldest first, or
:UNKNOWN when the log does not go back so far."
  (let ((log (buffer-edit-log buffer))
        (edits '()))
    (cond ((= version (buffer-version buffer)) '())
          ((> version (buffer-version buffer)) :unknown)
          (t
           (dolist (entry log :unknown)
             (when (<= (first entry) version)
               (return :unknown))
             (push (rest entry) edits)
             (when (= (first entry) (1+ version))
               (return edits)))))))

(defun decorate-from-snapshot (buffer version ranges &key (data nil))
  "Put in the decorations of BUFFER the RANGES, each (START END KIND DATA),
that were found in its text as it was at VERSION, moved to where they are
now. Those whose text has gone are left out. Return how many were put in,
or :UNKNOWN, with none, when the changes since are not all known. DATA is
used for those that have none."
  (let ((edits (buffer-edits-since buffer version))
        (count 0))
    (if (eq edits :unknown)
        :unknown
        (progn
          (loop :for (start end kind own) :in ranges
                :do (multiple-value-bind (new-start new-end)
                        (map-range start end edits)
                      (when new-start
                        (add-decoration (buffer-decorations buffer)
                                        new-start new-end kind
                                        :data (or own data))
                        (incf count))))
          count))))

(defun shift-markers (buffer start deleted inserted)
  "Move the markers of BUFFER for a change that put INSERTED characters
in place of the DELETED that began at START. It is done as the text is,
first the deleting and then the inserting, so that a marker in what was
deleted comes together at START, and one there goes after what is put in
when it has gravity :RIGHT."
  (dolist (marker (buffer-markers buffer))
    (let ((at (%marker-position marker)))
      (when (> at start)
        (setf at (if (> at (+ start deleted))
                     (- at deleted)
                     start)))
      (when (and (plusp inserted)
                 (or (> at start)
                     (and (= at start) (eq (marker-gravity marker)
                                           :right))))
        (incf at inserted))
      (setf (%marker-position marker) at))))


;;; Changes

(defstruct (change (:constructor make-change (start deleted inserted)))
  "One change of a text: the INSERTED text that is in place of the
DELETED that was at START."
  (start 0 :type fixnum)
  (deleted "" :type string)
  (inserted "" :type string))

(defparameter *merged-length* 20
  "How long a run of typing or deleting may grow while it is one change
for undo.")

(defun add-change-hook (buffer function)
  "Have FUNCTION called after each change of the text of BUFFER, with the
buffer, the start of the change, the text that was deleted, the text that
was put in, and the origin that was given for the change: the editor it
was made in, when a window did it, or :UNDO, :RELOAD or :PROGRAM. A
window that shows the text puts a change in its own view unless the
origin is its editor. Return FUNCTION."
  (setf (buffer-hooks buffer) (append (buffer-hooks buffer)
                                      (list function)))
  function)

(defvar *mode-hooks-function* nil
  "NIL, or a function of a buffer that returns the functions that the mode
of the buffer has asked to be called after its changes. The modes set it.")

(defun call-change-hooks (buffer start deleted inserted origin)
  "Call the change hooks of BUFFER, the ones it was given and then the
ones of its mode, for a change that began at START, took out DELETED, put
in INSERTED, and was made by ORIGIN."
  (dolist (hook (buffer-hooks buffer))
    (funcall hook buffer start deleted inserted origin))
  (when *mode-hooks-function*
    (dolist (hook (funcall *mode-hooks-function* buffer))
      (funcall hook buffer start deleted inserted origin))))

(defun remove-change-hook (buffer function)
  "Stop calling FUNCTION after the changes of BUFFER."
  (setf (buffer-hooks buffer) (remove function (buffer-hooks buffer)))
  nil)

(defun merged-change (old new)
  "Return the change that OLD and NEW make together when they are one run
of typing, or of deleting, or NIL when they are not."
  (let ((old-in (change-inserted old)) (new-in (change-inserted new))
        (old-out (change-deleted old)) (new-out (change-deleted new)))
    (cond
      ((and (zerop (length old-out)) (zerop (length new-out))
            (plusp (length old-in)) (plusp (length new-in))
            (= (change-start new)
               (+ (change-start old) (length old-in)))
            (not (find #\Newline old-in))
            (< (+ (length old-in) (length new-in)) *merged-length*))
       (make-change (change-start old) ""
                    (concatenate 'string old-in new-in)))
      ((and (zerop (length old-in)) (zerop (length new-in))
            (plusp (length old-out)) (plusp (length new-out))
            (< (+ (length old-out) (length new-out)) *merged-length*))
       (cond ((= (change-start new) (change-start old))
              (make-change (change-start old)
                           (concatenate 'string old-out new-out) ""))
             ((= (+ (change-start new) (length new-out))
                 (change-start old))
              (make-change (change-start new)
                           (concatenate 'string new-out old-out) ""))))
      (t nil))))

(defun update-modified (buffer)
  "Say that BUFFER is modified unless its undo is back where it was when
the text was last read or saved."
  (setf (buffer-modified-p buffer)
        (not (eq (history-current (buffer-undo-history buffer))
                 (buffer-saved-place buffer)))))

(defun add-group (buffer group)
  "Make GROUP, a list of changes in the order they were made, a place of
the undo tree of BUFFER that follows the current one."
  (let ((history (buffer-undo-history buffer)))
    (visit history group)
    (update-modified buffer)))

(defun record-change (buffer change)
  "Keep CHANGE of BUFFER for undo: in the group that is open, or as a
place of its own in the undo tree, which joins the one it follows when
they are one run of typing or of deleting. A place that has others after
it, or that is where the text was saved, is never added to."
  (cond
    ((plusp (buffer-group-depth buffer))
     (push change (buffer-open-group buffer)))
    (t
     (let* ((history (buffer-undo-history buffer))
            (here (history-current history))
            (group (node-value here))
            (merged (and group
                         (null (rest group))
                         (null (node-children here))
                         (not (eq here (buffer-saved-place buffer)))
                         (merged-change (first group) change))))
       (if merged
           (setf (node-value here) (list merged))
           (add-group buffer (list change)))
       (update-modified buffer)))))

(defun begin-change-group (buffer)
  "Start a group of changes of BUFFER that undo takes back as one."
  (incf (buffer-group-depth buffer))
  buffer)

(defun end-change-group (buffer)
  "End the group that BEGIN-CHANGE-GROUP started."
  (when (and (plusp (buffer-group-depth buffer))
             (zerop (decf (buffer-group-depth buffer))))
    (when (buffer-open-group buffer)
      (add-group buffer (reverse (buffer-open-group buffer)))
      (setf (buffer-open-group buffer) '())))
  buffer)

(defmacro with-change-group ((buffer) &body body)
  "Do BODY, with the changes it makes to the text of BUFFER one group,
which undo takes back as one."
  (let ((object (gensym "BUFFER")))
    `(let ((,object ,buffer))
       (begin-change-group ,object)
       (unwind-protect (progn ,@body)
         (end-change-group ,object)))))

(defun buffer-replace (buffer start end string
                       &key (origin :program) (record t))
  "Put STRING in place of the text of BUFFER from START up to END. This
moves the markers, keeps the change for undo unless RECORD is false,
and calls the change hooks with ORIGIN. Return the end of what was put in."
  (let* ((store (buffer-store buffer))
         (size (store-length store)))
    (unless (<= 0 start end size)
      (error "The range ~D to ~D is not in the text of ~A, which has ~D."
             start end (buffer-name buffer) size))
    (let ((deleted (store-string store start end))
          (inserted (coerce string 'simple-string)))
      (unless (and (= start end) (zerop (length inserted)))
        (store-replace store start end inserted)
        (shift-markers buffer start (- end start) (length inserted))
        (note-change buffer start (- end start) (length inserted))
        (when record
          (record-change buffer (make-change start deleted inserted)))
        (call-change-hooks buffer start deleted inserted origin))
      (+ start (length inserted)))))

(defun buffer-insert (buffer position string &key (origin :program))
  "Put STRING in the text of BUFFER at POSITION. Return the end of it."
  (buffer-replace buffer position position string :origin origin))

(defun buffer-delete (buffer start end &key (origin :program))
  "Take the text of BUFFER from START up to END away."
  (buffer-replace buffer start end "" :origin origin)
  start)

(defun buffer-edits (buffer edits &key (origin :program))
  "Do EDITS, each (OFFSET DELETE INSERT), in the text of BUFFER as one
change: the last first so that none moves the next, and the ones at one
offset in the order they are in."
  (with-change-group (buffer)
    (dolist (edit (stable-sort (reverse edits) #'> :key #'first))
      (destructuring-bind (offset delete insert) edit
        (buffer-replace buffer offset (+ offset delete) insert
                        :origin origin))))
  nil)

(defun take-back (buffer group)
  "Undo the changes of GROUP in the text of BUFFER, the last first.
Return the place of the earliest of them."
  (let ((place nil))
    (dolist (change (reverse group))
      (let ((start (change-start change)))
        (buffer-replace buffer start
                        (+ start (length (change-inserted change)))
                        (change-deleted change)
                        :origin :undo :record nil)
        (setf place (+ start (length (change-deleted change))))))
    place))

(defun make-again (buffer group)
  "Do the changes of GROUP again in the text of BUFFER, the first first.
Return the end of the last of them."
  (let ((place nil))
    (dolist (change group)
      (let ((start (change-start change)))
        (buffer-replace buffer start
                        (+ start (length (change-deleted change)))
                        (change-inserted change)
                        :origin :undo :record nil)
        (setf place (+ start (length (change-inserted change))))))
    place))

(defun buffer-undo (buffer)
  "Take back the changes of the place of the undo tree of BUFFER that the
text is at, and go to the place before it. Return the place in the text
the earliest of them was at, or NIL when there is nothing to take back."
  (let* ((history (buffer-undo-history buffer))
         (here (history-current history)))
    (when (node-parent here)
      (let ((place (take-back buffer (node-value here))))
        (step-back history)
        (update-modified buffer)
        place))))

(defun buffer-redo (buffer)
  "Make again the changes that were taken back last, those of the place
that going forward from the current one leads to: the newest branch,
unless another was gone to. Return the place in the text the last of them
ends at, or NIL when there is nothing to make again."
  (let* ((history (buffer-undo-history buffer))
         (next (node-active (history-current history))))
    (when next
      (let ((place (make-again buffer (node-value next))))
        (step-forward history)
        (update-modified buffer)
        place))))

(defun mark-buffer-saved (buffer)
  "Say that the text of BUFFER was written to its file, so that it is
not modified, and is again when it is changed from here."
  (incf (buffer-saves buffer))
  (setf (buffer-saved-place buffer)
        (history-current (buffer-undo-history buffer))
        (buffer-modified-p buffer) nil))

(defun forget-undo (buffer)
  "Leave nothing to undo or redo in BUFFER, whose text is then as it was
read, so it is not modified."
  (let ((history (make-history nil :test #'eq)))
    (setf (buffer-undo-history buffer) history
          (buffer-saved-place buffer) (history-root history)
          (buffer-modified-p buffer) nil)))

(defun swap-store (buffer new)
  "Make the text of BUFFER what the store NEW holds, as when its file was
changed, by changing only what differs, so that the markers stay where
they are, and nothing is left to undo. The text is not modified after it.
The hooks are told of the change, which has the origin :RELOAD."
  (let* ((old (buffer-store buffer))
         (old-length (store-length old))
         (new-length (store-length new))
         (head (store-common-prefix old new))
         (tail (store-common-suffix
                old new (min (- old-length head) (- new-length head))))
         (deleted (store-string old head (- old-length tail)))
         (inserted (store-string new head (- new-length tail))))
    (setf (buffer-%store buffer) new)
    (shift-markers buffer head (length deleted) (length inserted))
    (note-change buffer head (length deleted) (length inserted))
    (forget-undo buffer)
    (unless (and (zerop (length deleted)) (zerop (length inserted)))
      (call-change-hooks buffer head deleted inserted :reload))
    buffer))

(defun buffer-reload (buffer text)
  "Make the text of BUFFER TEXT, a string, as SWAP-STORE does."
  (swap-store buffer (make-rope-store text)))

(defun buffer-reload-file (buffer path)
  "Make the text of BUFFER what the file at PATH holds now, as SWAP-STORE
does. The file is not read in whole when it is large."
  (swap-store buffer (load-text-store path)))

(defun save-buffer-text (buffer path)
  "Write the text of BUFFER to the file at PATH, which takes the place of
what was there only when it is written. A text that reads from a file
reads from this one after, since the other may not be what it was. Say
that the text is saved."
  (let* ((store (buffer-store buffer))
         (pieces (call-with-replacement-file
                  path (lambda (stream) (store-write store stream)))))
    (store-rebase store pieces path)
    (mark-buffer-saved buffer)))


;;; Editors

(defclass editor ()
  ((buffer :initarg :buffer :reader editor-buffer
           :documentation "The buffer the editor shows.")
   (point :reader editor-point-marker
          :documentation "The marker of the cursor, which goes after
what is put in at it.")
   (mark :initform nil :accessor editor-mark-marker
         :documentation "The marker of the mark, or NIL when none is
set.")
   (mark-kind :initform nil :reader editor-mark-kind
              :documentation "NIL when no mark is set, :REGION when
moving extends the region, and :RECTANGLE when the region is a
rectangle.")
   (cleanups :initform '() :accessor editor-cleanups))
  (:documentation "What shows a buffer, with a cursor and a mark of its
own, so that a buffer can be shown in any number of places. They are
markers of the buffer, which moves them as it changes, whoever changes
it."))

(defun open-editor (buffer)
  "Return an editor of BUFFER, with its cursor at the start."
  (let ((editor (make-instance 'editor :buffer buffer)))
    (setf (slot-value editor 'point)
          (make-marker buffer 0 :gravity :right))
    editor))

(defun editor-on-close (editor function)
  "Have FUNCTION called, with no arguments, when EDITOR is closed."
  (push function (editor-cleanups editor)))

(defun close-editor (editor)
  "Let go of EDITOR: its markers stop moving, and what it was to do when
closed is done."
  (dolist (function (editor-cleanups editor))
    (funcall function))
  (setf (editor-cleanups editor) '())
  (clear-mark editor)
  (delete-marker (editor-point-marker editor))
  nil)

(defun editor-point (editor)
  "Return the offset of the cursor of EDITOR."
  (marker-position (editor-point-marker editor)))

(defun (setf editor-point) (position editor)
  "Move the cursor of EDITOR to POSITION."
  (set-marker (editor-point-marker editor) position))

(defun editor-mark (editor)
  "Return the offset of the mark of EDITOR, or NIL when none is set."
  (and (editor-mark-marker editor)
       (marker-position (editor-mark-marker editor))))

(defun set-mark (editor &key (position (editor-point editor))
                          (kind :region))
  "Set the mark of EDITOR at POSITION, which is its cursor unless given.
KIND is :REGION or :RECTANGLE."
  (if (editor-mark-marker editor)
      (set-marker (editor-mark-marker editor) position)
      (setf (editor-mark-marker editor)
            (make-marker (editor-buffer editor) position :gravity :left)))
  (setf (slot-value editor 'mark-kind) kind)
  position)

(defun clear-mark (editor)
  "Give up the mark of EDITOR."
  (when (editor-mark-marker editor)
    (delete-marker (editor-mark-marker editor))
    (setf (editor-mark-marker editor) nil))
  (setf (slot-value editor 'mark-kind) nil))


(defgeneric buffer-kind (buffer)
  (:documentation "Return the kind of BUFFER: :DIRECTORY, :TEXT,
:MESSAGES, :SEARCH, :SCRIBE, :SPLASH, :PREVIEW or :SPECIAL."))

(defgeneric buffer-label (buffer)
  (:documentation "Return the words that say what BUFFER holds, for a
list of buffers: the place of a directory, the path of a file, with a
* after it when it was changed, or the name.")
  (:method ((buffer buffer))
    (buffer-name buffer)))

(defclass text-buffer (buffer)
  ((path :initarg :path :accessor text-buffer-path
         :documentation "The file the text is read from and saved to."))
  (:documentation "The text of a file, which is edited."))

(defmethod initial-store ((buffer text-buffer))
  (let ((path (text-buffer-path buffer)))
    (if (and path (probe-file path))
        (load-text-store path)
        (make-rope-store ""))))

(defmethod buffer-kind ((buffer text-buffer))
  :text)

(defmethod buffer-label ((buffer text-buffer))
  (format nil "~A~:[~;*~]"
          (or (text-buffer-path buffer) (buffer-name buffer))
          (text-buffer-modified-p buffer)))

(defparameter *scratch-text*
  (format nil ";; This buffer is for notes you do not want to save, and for~%~
;; Lisp you want to try out. It is not saved.~%~%")
  "What the scratch buffer holds when it is made.")

(defclass scratch-buffer (text-buffer) ()
  (:default-initargs :path nil)
  (:documentation "A text that is in no file and cannot be saved, as the
scratch buffer of Emacs is for notes that are let go. It is edited as
any text is."))

(defparameter *lisp-types* '("lisp" "asd" "cl" "lsp" "ros")
  "The types of the files that are Lisp.")

(defmethod initial-store ((buffer scratch-buffer))
  (if (text-buffer-path buffer)
      (call-next-method)
      (make-rope-store *scratch-text*)))

(defmethod buffer-label ((buffer scratch-buffer))
  (if (text-buffer-path buffer)
      (call-next-method)
      "Lisp Notes"))

(defun special-buffer-p (buffer)
  "True when BUFFER is one of yogi and not a file or a folder: the
messages, a search, the scribe, a difference, a preview, the splash and
the scratch."
  (or (typep buffer 'scratch-buffer)
      (and (member (buffer-kind buffer)
                   '(:messages :search :scribe :splash :preview :diff
                     :result))
           t)))

(defun buffer-display-name (buffer)
  "Return the name of BUFFER as it is shown. The name of a special buffer
is set apart by stars; shown, it has none and begins with a capital. A
directory is called by the last part of where it is, so that the ones
there are are told apart by what they show, not by a number."
  (let ((name (buffer-name buffer)))
    (if (eq (buffer-kind buffer) :directory)
        (let* ((label (string-right-trim "/" (buffer-label buffer)))
               (slash (position #\/ label :from-end t)))
          (cond ((zerop (length label)) "/")
                (slash (subseq label (1+ slash)))
                (t label)))
    (if (special-buffer-p buffer)
        (let ((bare (string-trim "*" name)))
          (if (plusp (length bare))
              (concatenate 'string (string-upcase (subseq bare 0 1))
                           (subseq bare 1))
              name))
        name))))

(defclass messages-buffer (buffer)
  ((lines :initform '() :accessor %messages-lines)
   (limit :initarg :limit :initform 1000 :reader messages-limit)
   (watchers :initform '() :accessor messages-watchers))
  (:documentation "What yogi has said, a line at a time, the last first.
Only the last LIMIT lines are kept."))

(defmethod buffer-kind ((buffer messages-buffer))
  :messages)

(defmethod buffer-label ((buffer messages-buffer))
  "Yogi messages")

(defclass scribe-buffer (buffer) ()
  (:documentation "The page a pane starts on when it edits text, with
what to open."))

(defmethod buffer-kind ((buffer scribe-buffer))
  :scribe)

(defmethod buffer-label ((buffer scribe-buffer))
  "Start Page")

(defclass splash-buffer (buffer)
  ((title :initarg :title :initform "" :reader splash-buffer-title
          :documentation "What the page is called, over its text.")
   (text :initarg :text :initform "" :reader splash-buffer-text
         :documentation "A few words on what the view is for.")
   (icon :initarg :icon :initform "yogi-lambda-symbolic"
         :reader splash-buffer-icon
         :documentation "The name of the icon of the page.")
   (actions :initarg :actions :initform '() :reader splash-buffer-actions
            :documentation "What to offer, each as a list of an icon, a
title, the keys that do it too and the command that does it, as the
actions of the Scribe page are."))
  (:documentation "The page that a view of the rail lands on when it has
nothing of its own to show yet, as the empty editor of VS Code is: the
logo, what the view is for and the first things to do."))

(defmethod buffer-kind ((buffer splash-buffer))
  :splash)

(defmethod buffer-label ((buffer splash-buffer))
  (splash-buffer-title buffer))

(defclass dired-splash (splash-buffer) ()
  (:documentation "The page of Dired, laid out as the Scribe page is: the
ways to start and the places visited last and the bookmarks, in columns."))

(defclass preview-buffer (buffer)
  ((source :initarg :source :reader preview-buffer-source
           :documentation "The buffer that is shown as a page."))
  (:documentation "What a pane shows in the place of a text that it can
draw as a page, as Markdown is: the page, read only, which follows the
text of its SOURCE. It holds nothing of its own, and is not in the list of
open buffers; there is one for each source, made when it is first shown."))

(defmethod buffer-kind ((buffer preview-buffer))
  :preview)

(defmethod buffer-label ((buffer preview-buffer))
  (format nil "Preview of ~A" (buffer-name (preview-buffer-source buffer))))

(defvar *preview-buffers* (make-hash-table :test 'eq :weakness :key)
  "The preview buffers, by the buffer that each is the page of. A source
that is let go takes its preview with it.")

(defun find-preview-buffer (source)
  "Return the preview buffer of SOURCE, or NIL when it has none yet."
  (values (gethash source *preview-buffers*)))

(defun ensure-preview-buffer (source)
  "Return the preview buffer of SOURCE, making it when it has none."
  (or (find-preview-buffer source)
      (setf (gethash source *preview-buffers*)
            (make-instance 'preview-buffer
                           :name (format nil "Preview of ~A"
                                         (buffer-name source))
                           :source source))))

(defclass special-buffer (buffer) ()
  (:documentation "A buffer that no pane shows, as the places of the
sidebar are."))

(defmethod buffer-kind ((buffer special-buffer))
  :special)

(defgeneric buffer-keymap (buffer)
  (:documentation "Return the name of the keymap of the keys that work
while BUFFER has the keys, a keyword, or NIL when it has none of its
own. A special buffer has :SPECIAL, and its subclasses have keymaps that
inherit from it.")
  (:method ((buffer buffer))
    nil)
  (:method ((buffer special-buffer))
    :special))

(defparameter *hit-limit* 500
  "How many of the best hits a search buffer keeps.")

(defclass search-buffer (buffer)
  ((root :initarg :root :accessor search-buffer-root
         :documentation "The directory the search looks through.")
   (query :initform "" :accessor search-buffer-query
          :documentation "What is looked for.")
   (hits :initform '() :accessor search-buffer-hits
         :documentation "What was found so far, the best first.")
   (looked :initform 0 :accessor search-buffer-looked
           :documentation "How many entries have been looked at.")
   (show-hidden-p :initarg :show-hidden-p :initform nil
                  :accessor search-buffer-show-hidden-p
                  :documentation "True when hidden entries are looked
at as well.")
   (hit-limit :initarg :hit-limit :initform *hit-limit*
              :reader search-buffer-hit-limit
              :documentation "How many hits are kept.")
   (watchers :initform '() :accessor search-watchers))
  (:documentation "What a search for files found, which grows while the
search goes on, in the background."))

(defmethod buffer-kind ((buffer search-buffer))
  :search)

(defmethod buffer-label ((buffer search-buffer))
  (format nil "~A~:[~;: ~:*~A~]" (search-buffer-root buffer)
          (let ((query (search-buffer-query buffer)))
            (and (plusp (length query)) query))))

(defun watch-search (buffer function)
  "Have FUNCTION, with no arguments, called whenever the hits of the
search BUFFER, or what is looked for, change."
  (push function (search-watchers buffer)))

(defun notify-search (buffer)
  "Tell those who watch the search BUFFER that it changed."
  (dolist (watcher (reverse (search-watchers buffer)))
    (funcall watcher)))

(defun make-search-buffer (root &key (name "*search*") show-hidden-p)
  "Return a search buffer called NAME that looks through ROOT."
  (make-instance 'search-buffer :name name :root root
                                :show-hidden-p show-hidden-p))

(defun start-search (buffer query)
  "Look for QUERY in the background, for the search BUFFER, which drops
what it had found, and what it found for a query before. The hits come
in as the search goes on. Return the job."
  (setf (search-buffer-query buffer) query
        (search-buffer-hits buffer) '()
        (search-buffer-looked buffer) 0)
  (notify-search buffer)
  (let ((root (search-buffer-root buffer))
        (show-hidden (search-buffer-show-hidden-p buffer))
        (limit (search-buffer-hit-limit buffer)))
    (run-buffer-job
     buffer
     (lambda (job)
       (search-files root query
                     :show-hidden show-hidden
                     :cancelled-p (lambda () (job-cancelled-p job))
                     :on-batch (lambda (hits) (job-post job hits))))
     :name "search"
     :on-result (lambda (hits)
                  (setf (search-buffer-hits buffer)
                        (merge-hits (search-buffer-hits buffer) hits
                                    limit))
                  (notify-search buffer))
     :on-done (lambda (looked)
                (setf (search-buffer-looked buffer) looked)
                (notify-search buffer))
     :on-error (lambda (condition)
                 (declare (ignore condition))
                 (notify-search buffer)))))

(defmethod print-object ((buffer buffer) stream)
  (print-unreadable-object (buffer stream :type t)
    (format stream "~A" (if (slot-boundp buffer 'name)
                            (buffer-name buffer)
                            "unnamed"))))


;;; Buffers that are open

(defvar *buffers* '()
  "The open buffers, in the order they were opened.")

(defvar *buffer-watchers* '()
  "The functions that are called when the open buffers change.")

(defun watch-buffers (function)
  "Have FUNCTION, with no arguments, called whenever a buffer is opened
or closed, or changes in a way a list of buffers shows."
  (push function *buffer-watchers*))

(defun notify-buffers ()
  "Tell those who watch the buffers that they changed."
  (dolist (watcher (reverse *buffer-watchers*))
    (funcall watcher)))

(defvar *view-clock* 0
  "How many times a buffer was noted as viewed, which is the count of the
buffer that was viewed last.")

(defun note-buffer-viewed (buffer)
  "Note that a pane shows BUFFER to be looked at, now. Tell those who
watch the buffers when that changes the order they are in by when each was
viewed last, which it does not when BUFFER was the last already."
  (unless (and (plusp *view-clock*)
               (= (buffer-viewed buffer) *view-clock*))
    (setf (buffer-viewed buffer) (incf *view-clock*))
    (notify-buffers)))

(defun note-buffer-entry (buffer name)
  "Note that the view NAME of the rail showed BUFFER, which then is in the
stack of that view. Tell those who watch the buffers when it was not."
  (unless (member name (buffer-entries buffer) :test #'equal)
    (setf (buffer-entries buffer)
          (append (buffer-entries buffer) (list name)))
    (notify-buffers)))

(defun recent-buffers (buffers)
  "Return a list of BUFFERS, the one viewed last first. Those that were
never viewed come after, in the order they are in."
  (stable-sort (copy-list buffers) #'> :key #'buffer-viewed))

(defun find-buffer (name)
  "Return the open buffer called NAME, or NIL."
  (find name *buffers* :key #'buffer-name :test #'string=))

(defun unique-name (name)
  "Return NAME, or NAME<2>, NAME<3> and so on, whichever no open buffer
has."
  (loop :for count :from 1
        :for candidate := name
          :then (format nil "~A<~D>" name count)
        :unless (find-buffer candidate)
          :return candidate))

(defun register-buffer (buffer)
  "Add BUFFER to *BUFFERS*, giving it a name no other has. Return it."
  (setf (buffer-name buffer) (unique-name (buffer-name buffer))
        *buffers* (append *buffers* (list buffer)))
  (notify-buffers)
  buffer)

(defun neighbor-buffer (buffers current step)
  "Return the buffer STEP places after CURRENT in BUFFERS, going round
at the ends, which is the one before it when STEP is -1. When CURRENT is
not in BUFFERS, the first comes for a step forwards and the last for a
step back. NIL when there are none."
  (when buffers
    (let ((place (position current buffers)))
      (cond (place (nth (mod (+ place step) (length buffers)) buffers))
            ((plusp step) (first buffers))
            (t (car (last buffers)))))))

(defun unregister-buffer (buffer)
  "Take BUFFER off *BUFFERS*. Return it."
  (setf *buffers* (remove buffer *buffers*))
  (notify-buffers)
  buffer)

(defun find-text-buffer (path)
  "Return the open text buffer for the file at PATH, or NIL."
  (find-if (lambda (buffer)
             (and (eq (buffer-kind buffer) :text)
                  (text-buffer-path buffer)
                  (string= (text-buffer-path buffer) path)))
           *buffers*))

(defun moved-path (path old new)
  "Return where PATH is after OLD, a file or a directory, was moved to NEW,
or NIL when PATH is not OLD or in it."
  (cond ((string= path old) new)
        ((and (> (length path) (length old))
              (string= old path :end2 (length old))
              (char= #\/ (char path (length old))))
         (concatenate 'string new (subseq path (length old))))))

(defun file-namestring-of (path)
  "Return the last part of PATH, a native name string."
  (let ((slash (position #\/ path :from-end t)))
    (if slash
        (subseq path (1+ slash))
        path)))

(defun rename-buffer-paths (old new)
  "Make the open text buffers of the file OLD, or of the files in it when
it is a directory, those of NEW, as it was renamed or moved there. A
buffer that was called by the name of its file, or by that and a number,
is called by the new one.
Return the buffers that changed."
  (let ((changed '()))
    (dolist (buffer *buffers*)
      (let* ((was (and (eq (buffer-kind buffer) :text)
                       (text-buffer-path buffer)))
             (now (and was (moved-path was old new))))
        (when now
          (let* ((file (file-namestring-of was))
                 (name (buffer-name buffer))
                 (named (and (<= (length file) (length name))
                             (string= file name :end2 (length file))
                             (or (= (length file) (length name))
                                 (char= #\< (char name (length file)))))))
            (setf (text-buffer-path buffer) now)
            (when named
              (setf (buffer-name buffer)
                    (let ((*buffers* (remove buffer *buffers*)))
                      (unique-name (file-namestring-of now)))))
            (push buffer changed)))))
    (when changed
      (notify-buffers))
    (nreverse changed)))

(defun make-text-buffer (path &optional
                                (name (file-namestring-of path)))
  "Return a text buffer for the file at PATH, called NAME, which is the
name of the file unless given."
  (make-instance 'text-buffer :name name :path path))

(defun make-messages-buffer (&optional (name "*messages*") (limit 1000))
  "Return a messages buffer called NAME that keeps LIMIT lines."
  (make-instance 'messages-buffer :name name :limit limit))

(defun the-messages-buffer ()
  "Return the messages buffer of yogi, which is opened the first time."
  (or (find-buffer "*messages*")
      (register-buffer (make-messages-buffer))))

(defun make-scribe-buffer (&optional (name "*scribe*"))
  "Return a Scribe buffer called NAME."
  (make-instance 'scribe-buffer :name name))

(defun the-scribe-buffer ()
  "Return the Scribe buffer of yogi, which is opened the first time."
  (or (find-buffer "*scribe*")
      (register-buffer (make-scribe-buffer))))

(defun the-yogit-buffer ()
  "Return the page that the Yogit view lands on, which is opened the
first time."
  (or (find-buffer "*yogit*")
      (register-buffer
       (make-instance
        'splash-buffer
        :name "*yogit*" :title "Source Control"
        :icon "yogi-branch-symbolic"
        :text (concatenate 'string
                           "The changes and the history of a Git "
                           "repository, powered by git.")
        :actions '(("yogi-branch-symbolic" "Initialize Repository" ""
                    :initialize-repository)
                   ("yogi-folder-symbolic" "Clone Git Repository" ""
                    :clone-repository))))))

(defun the-dired-buffer ()
  "Return the page that the Dired view shows of itself, which is opened
the first time."
  (or (find-buffer "*dired*")
      (register-buffer
       (make-instance
        'dired-splash
        :name "*dired*" :title "Dired" :icon "yogi-folder-symbolic"
        :text "Browse and manage files and directories."
        :actions '(("yogi-folder-symbolic" "New Dired Buffer" "C-x x d"
                    :new-dired)
                   ("yogi-folder-symbolic" "Home" "" :open-home)
                   ("yogi-file-symbolic" "New File" "C-x x n" :new-file)
                   ("yogi-file-symbolic" "Open File" "C-x C-f"
                    :quick-open))))))

(defun the-buffers-buffer ()
  "Return the page that the Buffers view lands on, which is opened the
first time."
  (or (find-buffer "*buffers*")
      (register-buffer
       (make-instance
        'splash-buffer
        :name "*buffers*" :title "Buffers"
        :icon "yogi-buffers-symbolic"
        :text (concatenate 'string
                           "Everything that is open, by project and by "
                           "context. Choose a buffer to go to it, and "
                           "close the ones you are done with.")
        :actions '(("yogi-file-symbolic" "Open File" "C-x C-f"
                    :quick-open)
                   ("yogi-lambda-symbolic" "Scratch Buffer" "C-x x s"
                    :show-scratch)
                   ("yogi-buffers-symbolic" "Messages" "C-h e"
                    :show-messages)
                   ("go-next-symbolic" "Next Buffer" "C-x Right"
                    :next-buffer)
                   ("go-previous-symbolic" "Previous Buffer" "C-x Left"
                    :previous-buffer)
                   ("window-close-symbolic" "Close Buffer" "C-x k"
                    :close-buffer))))))

(defun the-search-buffer ()
  "Return the page that the Search view lands on, which is opened the
first time. It is not called *SEARCH*, which a search of files by name
is."
  (or (find-buffer "*search-page*")
      (register-buffer
       (make-instance
        'splash-buffer
        :name "*search-page*" :title "Search"
        :icon "yogi-search-symbolic"
        :text (concatenate 'string
                           "Look for text in the files of the project, "
                           "or for files by their name.")
        :actions '(("yogi-search-symbolic" "Search in Files" "M-s g"
                    :search-text)
                   ("yogi-folder-symbolic" "Search in This Directory"
                    "M-s d" :search-text-here)
                   ("yogi-file-symbolic" "Find File by Name" "M-s f"
                    :search-files))))))

(defun the-extensions-buffer ()
  "Return the page that the Extensions view lands on, which is opened the
first time."
  (or (find-buffer "*extensions*")
      (register-buffer
       (make-instance
        'splash-buffer
        :name "*extensions*" :title "Extensions"
        :icon "yogi-extensions-symbolic"
        :text (concatenate 'string
                           "What yogi does besides what it comes with: "
                           "switch extensions on and off, fetch new "
                           "ones and remove them.")
        :actions '(("folder-download-symbolic" "Install Extension" ""
                    :install-extension)
                   ("media-playback-start-symbolic" "Enable Extension" ""
                    :enable-extension)
                   ("media-playback-pause-symbolic" "Disable Extension" ""
                    :disable-extension)
                   ("yogi-extensions-symbolic" "List Extensions" ""
                    :list-extensions))))))

(defun make-scratch-buffer (&optional (name "*scratch*"))
  "Return a scratch buffer called NAME."
  (make-instance 'scratch-buffer :name name))

(defun the-scratch-buffer ()
  "Return the scratch buffer of yogi, which is opened the first time."
  (or (find-buffer "*scratch*")
      (register-buffer (make-scratch-buffer))))

(defun make-special-buffer (name)
  "Return a special buffer called NAME."
  (make-instance 'special-buffer :name name))


;;; Messages

(defun messages-lines (buffer)
  "Return the lines of the messages BUFFER, the oldest first."
  (reverse (%messages-lines buffer)))

(defun watch-messages (buffer function)
  "Have FUNCTION, of a line, called with each line said from now on in
the messages BUFFER."
  (push function (messages-watchers buffer)))

(defvar *messages-lock* (bt2:make-recursive-lock :name "yogi messages")
  "Held while a line is said in a messages buffer, so that two threads do
not put theirs in at once.")

(defun log-message (buffer text)
  "Say TEXT in the messages BUFFER, a line for each line of TEXT, and
tell those who watch it. Return the lines. It may be called from any
thread."
  (bt2:with-recursive-lock-held (*messages-lock*)
    (say-lines buffer text)))

(defun say-lines (buffer text)
  "Do what LOG-MESSAGE says, with the lock held. The text of the buffer is
the lines, the last first, so a line is put in at the start."
  (let ((lines (loop :with start := 0
                     :for end := (position #\Newline text :start start)
                     :collect (subseq text start end)
                     :while end
                     :do (setf start (1+ end)))))
    (dolist (line lines)
      (buffer-insert buffer 0
                     (if (%messages-lines buffer)
                         (format nil "~A~%" line)
                         line))
      (push line (%messages-lines buffer))
      (dolist (watcher (reverse (messages-watchers buffer)))
        (funcall watcher line)))
    (when (> (length (%messages-lines buffer)) (messages-limit buffer))
      (setf (%messages-lines buffer)
            (subseq (%messages-lines buffer) 0 (messages-limit buffer)))
      (let ((kept (length (format nil "~{~A~^~%~}"
                                  (%messages-lines buffer)))))
        (buffer-delete buffer kept (buffer-size buffer))))
    lines))
