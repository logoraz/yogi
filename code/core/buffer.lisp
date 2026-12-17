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
buffer, or the last that did, or NIL."))
  (:documentation "What a pane shows."))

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
         :documentation "The file the text is read from and saved to.")
   (modified-p :initform nil :accessor text-buffer-modified-p
               :documentation "True when the text has changed since it
was read or saved."))
  (:documentation "The text of a file, which is edited."))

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
tell those who watch it. Return the lines."
  (let ((lines (loop :with start := 0
                     :for end := (position #\Newline text :start start)
                     :collect (subseq text start end)
                     :while end
                     :do (setf start (1+ end)))))
    (dolist (line lines)
      (push line (%messages-lines buffer))
      (dolist (watcher (reverse (messages-watchers buffer)))
        (funcall watcher line)))
    (let ((extra (- (length (%messages-lines buffer))
                    (messages-limit buffer))))
      (when (plusp extra)
        (setf (%messages-lines buffer)
              (subseq (%messages-lines buffer) 0
                      (messages-limit buffer)))))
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
