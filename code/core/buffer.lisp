(defpackage :yogi/core/buffer
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/dired
                #:browser-location)
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:job-running-p
                #:job-status
                #:start-job)
  (:import-from :yogi/core/files
                #:merge-hits
                #:search-files)
  (:export #:buffer
           #:buffer-name
           #:string-store
           #:make-string-store
           #:store-length
           #:store-string
           #:store-replace
           #:initial-text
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
           #:mark-buffer-saved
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
           #:directory-buffer
           #:make-directory-buffer
           #:directory-buffer-browser
           #:text-buffer
           #:make-text-buffer
           #:text-buffer-path
           #:text-buffer-modified-p
           #:scratch-buffer
           #:make-scratch-buffer
           #:the-scratch-buffer
           #:buffer-mode
           #:neighbor-buffer
           #:*lisp-types*
           #:*scratch-text*
           #:messages-buffer
           #:make-messages-buffer
           #:the-messages-buffer
           #:messages-lines
           #:log-message
           #:watch-messages
           #:welcome-buffer
           #:make-welcome-buffer
           #:the-welcome-buffer
           #:special-buffer
           #:make-special-buffer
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
           #:not-text-file
           #:not-text-file-path
           #:read-text-file
           #:write-text-file)
  (:documentation "What a pane shows, as plain data with no GTK in sight.

A buffer has a name and a kind. A DIRECTORY-BUFFER holds a browser, the
listing that yogi began with. A TEXT-BUFFER stands for a file that is
edited, and a MESSAGES-BUFFER keeps what yogi has said. A SPECIAL-BUFFER
is one that no pane shows, such as the places of the sidebar, which is
used as the minibuffer is in Emacs. A SEARCH-BUFFER holds what a search
for files found. A buffer can be shown in any number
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
   (undo-groups :initform '() :accessor buffer-undo-groups
                :documentation "The groups of changes that can be taken
back, the last first.")
   (saved-group :initform nil :accessor buffer-saved-group
                :documentation "The group of changes that was the last
when the text was read or saved.")
   (open-group :initform '() :accessor buffer-open-group
               :documentation "The changes of the group being made.")
   (group-depth :initform 0 :accessor buffer-group-depth
                :documentation "How many groups are begun and not ended.")
   (modified-p :initform nil :accessor buffer-modified-p
               :documentation "True when the text has changed since it
was read or saved."))
  (:documentation "What a pane shows. It holds a text, with the markers in
it, whatever the kind of the buffer, though only some kinds have one."))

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

(defgeneric store-length (store)
  (:documentation "Return the number of characters STORE holds."))

(defgeneric store-string (store start end)
  (:documentation "Return the characters of STORE from START up to END,
as a string."))

(defgeneric store-replace (store start end string)
  (:documentation "Put STRING in place of the characters of STORE from
START up to END. This is the one way the text of a store changes, so a
store of another kind needs only these three."))

(defclass string-store ()
  ((text :initarg :text :accessor store-text :type simple-string
         :documentation "All of the text, as one string."))
  (:default-initargs :text "")
  (:documentation "A store that holds its text as one string. Each
change copies it, so it is for texts that are not large, until a store
that is made for them takes its place."))

(defun make-string-store (&optional (text ""))
  "Return a string store that holds TEXT."
  (make-instance 'string-store :text (coerce text 'simple-string)))

(defmethod store-length ((store string-store))
  (length (store-text store)))

(defmethod store-string ((store string-store) start end)
  (subseq (store-text store) start end))

(defmethod store-replace ((store string-store) start end string)
  (let ((text (store-text store)))
    (setf (store-text store)
          (concatenate 'simple-string (subseq text 0 start) string
                       (subseq text end)))))

(defgeneric initial-text (buffer)
  (:documentation "Return the text BUFFER starts with, which is read the
first time the text is asked for.")
  (:method ((buffer buffer))
    ""))

(defun buffer-store (buffer)
  "Return the store of the text of BUFFER, reading the text the first
time."
  (or (buffer-%store buffer)
      (setf (buffer-%store buffer)
            (make-string-store (initial-text buffer)))))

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
        (not (eq (car (buffer-undo-groups buffer))
                 (buffer-saved-group buffer)))))

(defun record-change (buffer change)
  "Keep CHANGE of BUFFER for undo: in the group that is open, or as a
group of its own, which joins the one before it when they are one run of
typing or of deleting."
  (cond
    ((plusp (buffer-group-depth buffer))
     (push change (buffer-open-group buffer)))
    (t
     (let* ((top (car (buffer-undo-groups buffer)))
            (merged (and top (null (rest top))
                         (merged-change (first top) change))))
       (if merged
           (setf (car (buffer-undo-groups buffer)) (list merged))
           (push (list change) (buffer-undo-groups buffer))))
     (update-modified buffer))))

(defun begin-change-group (buffer)
  "Start a group of changes of BUFFER that undo takes back as one."
  (incf (buffer-group-depth buffer))
  buffer)

(defun end-change-group (buffer)
  "End the group that BEGIN-CHANGE-GROUP started."
  (when (and (plusp (buffer-group-depth buffer))
             (zerop (decf (buffer-group-depth buffer))))
    (when (buffer-open-group buffer)
      (push (buffer-open-group buffer) (buffer-undo-groups buffer))
      (setf (buffer-open-group buffer) '())
      (update-modified buffer)))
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
        (when record
          (record-change buffer (make-change start deleted inserted)))
        (dolist (hook (buffer-hooks buffer))
          (funcall hook buffer start deleted inserted origin)))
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

(defun buffer-undo (buffer)
  "Take back the last group of changes of BUFFER. Return the place the
text is changed at, or NIL when there is nothing to take back."
  (let ((group (pop (buffer-undo-groups buffer)))
        (place nil))
    (dolist (change group)
      (let ((start (change-start change)))
        (buffer-replace buffer start
                        (+ start (length (change-inserted change)))
                        (change-deleted change)
                        :origin :undo :record nil)
        (setf place (+ start (length (change-deleted change))))))
    (when group
      (update-modified buffer))
    place))

(defun mark-buffer-saved (buffer)
  "Say that the text of BUFFER was written to its file, so that it is
not modified, and is again when it is changed from here."
  (setf (buffer-saved-group buffer) (car (buffer-undo-groups buffer))
        (buffer-modified-p buffer) nil))

(defun buffer-reload (buffer text)
  "Make the text of BUFFER TEXT, as when its file was changed, by
changing only what differs, so that the markers stay where they are. The
changes are not kept for undo, and the text is not modified after it."
  (let* ((old (buffer-string buffer))
         (head (or (mismatch old text) (length old)))
         (room (min (- (length old) head) (- (length text) head)))
         (tail (loop :for i :from 0 :below room
                     :while (char= (char old (- (length old) i 1))
                                   (char text (- (length text) i 1)))
                     :finally (return i))))
    (buffer-replace buffer head (- (length old) tail)
                    (subseq text head (- (length text) tail))
                    :origin :reload :record nil)
    (setf (buffer-undo-groups buffer) '()
          (buffer-saved-group buffer) nil
          (buffer-modified-p buffer) nil)
    buffer))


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
:MESSAGES, :SEARCH, :WELCOME or :SPECIAL."))

(defgeneric buffer-label (buffer)
  (:documentation "Return the words that say what BUFFER holds, for a
list of buffers: the place of a directory, the path of a file, with a
* after it when it was changed, or the name.")
  (:method ((buffer buffer))
    (buffer-name buffer)))

(defclass directory-buffer (buffer)
  ((browser :initarg :browser :reader directory-buffer-browser
            :documentation "The browser that holds the place and the
history of the listing."))
  (:documentation "A listing of a directory, as it is moved about."))

(defmethod buffer-kind ((buffer directory-buffer))
  :directory)

(defmethod buffer-label ((buffer directory-buffer))
  (browser-location (directory-buffer-browser buffer)))

(defclass text-buffer (buffer)
  ((path :initarg :path :accessor text-buffer-path
         :documentation "The file the text is read from and saved to."))
  (:documentation "The text of a file, which is edited."))

(defmethod initial-text ((buffer text-buffer))
  (let ((path (text-buffer-path buffer)))
    (if (and path (probe-file path))
        (read-text-file path)
        "")))

(defmethod buffer-kind ((buffer text-buffer))
  :text)

(defmethod buffer-label ((buffer text-buffer))
  (format nil "~A~:[~;*~]" (text-buffer-path buffer)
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

(defun buffer-mode (buffer)
  "Return the name of the mode of the text BUFFER, as Emacs shows it:
Lisp Interaction for the scratch buffer while it is in no file, Lisp for
a file of Lisp, and Text for any other."
  (let ((path (text-buffer-path buffer)))
    (cond ((and (null path) (typep buffer 'scratch-buffer))
           "Lisp Interaction")
          ((and path (member (pathname-type path) *lisp-types*
                             :test #'equalp))
           "Lisp")
          (t "Text"))))

(defmethod initial-text ((buffer scratch-buffer))
  (if (text-buffer-path buffer)
      (call-next-method)
      *scratch-text*))

(defmethod buffer-label ((buffer scratch-buffer))
  (if (text-buffer-path buffer)
      (call-next-method)
      (format nil "Not in a file~:[~;*~]" (text-buffer-modified-p buffer))))

(defclass messages-buffer (buffer)
  ((lines :initform '() :accessor %messages-lines)
   (limit :initarg :limit :initform 1000 :reader messages-limit)
   (watchers :initform '() :accessor messages-watchers))
  (:documentation "What yogi has said, a line at a time, the last first.
Only the last LIMIT lines are kept."))

(defmethod buffer-kind ((buffer messages-buffer))
  :messages)

(defclass welcome-buffer (buffer) ()
  (:documentation "The page a pane starts on when it edits text, with
what to open."))

(defmethod buffer-kind ((buffer welcome-buffer))
  :welcome)

(defmethod buffer-label ((buffer welcome-buffer))
  "Open a file, a directory or a project")

(defclass special-buffer (buffer) ()
  (:documentation "A buffer that no pane shows, as the places of the
sidebar are."))

(defmethod buffer-kind ((buffer special-buffer))
  :special)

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

(defun make-directory-buffer (name browser)
  "Return a directory buffer called NAME that shows BROWSER."
  (make-instance 'directory-buffer :name name :browser browser))

(defun file-namestring-of (path)
  "Return the last part of PATH, a native name string."
  (let ((slash (position #\/ path :from-end t)))
    (if slash
        (subseq path (1+ slash))
        path)))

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

(defun make-welcome-buffer (&optional (name "*welcome*"))
  "Return a welcome buffer called NAME."
  (make-instance 'welcome-buffer :name name))

(defun the-welcome-buffer ()
  "Return the welcome buffer of yogi, which is opened the first time."
  (or (find-buffer "*welcome*")
      (register-buffer (make-welcome-buffer))))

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

(defun log-message (buffer text)
  "Say TEXT in the messages BUFFER, a line for each line of TEXT, and
tell those who watch it. Return the lines. The text of the buffer is the
lines, the last first, so a line is put in at the start."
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


;;; Files

(define-condition not-text-file (error)
  ((path :initarg :path :reader not-text-file-path))
  (:report (lambda (condition stream)
             (format stream "~A is not a text file"
                     (not-text-file-path condition))))
  (:documentation "Signaled when a file is not UTF-8 text."))

(defun read-text-file (path)
  "Return the text of the file at PATH, a native name string, as a
string. Signal NOT-TEXT-FILE when it is not UTF-8, or has a NUL."
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length in)
                                 :element-type '(unsigned-byte 8))))
          (read-sequence bytes in)
          (when (find 0 bytes)
            (error 'not-text-file :path path))
          (sb-ext:octets-to-string
           bytes :external-format '(:utf-8 :replacement nil))))
    (sb-int:character-decoding-error ()
      (error 'not-text-file :path path))))

(defun write-text-file (path text)
  "Write TEXT, a string, to the file at PATH as UTF-8. It goes to a
file beside it first, which then takes the place of the old one, so a
failure leaves what was there."
  (let ((temp (format nil "~A.yogi-~D" path (psx:getpid))))
    (unwind-protect
         (progn
           (with-open-file (out temp :direction :output
                                     :if-exists :supersede
                                     :external-format :utf-8)
             (write-string text out))
           (let ((mode (ignore-errors (psx:stat-mode (psx:stat path)))))
             (when mode
               (psx:chmod temp (logand mode #o7777))))
           (psx:rename temp path)
           (setf temp nil))
      (when (and temp (probe-file temp))
        (delete-file temp)))))
