(defpackage :yogi/base/buffer
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/browser
                #:browser-location)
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
           #:messages-buffer
           #:make-messages-buffer
           #:the-messages-buffer
           #:messages-lines
           #:log-message
           #:watch-messages
           #:special-buffer
           #:make-special-buffer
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
used as the minibuffer is in Emacs. A buffer can be shown in any number
of panes; the open ones are in *BUFFERS*, in the order they were opened.

Text is read and written as UTF-8. A file that is not text is not read,
so that saving cannot spoil it."))

(in-package :yogi/base/buffer)


;;; Code:

(defclass buffer ()
  ((name :initarg :name :accessor buffer-name :type string
         :documentation "The name the buffer goes by, which is unique."))
  (:documentation "What a pane shows."))

(defgeneric buffer-kind (buffer)
  (:documentation "Return the kind of BUFFER: :DIRECTORY, :TEXT,
:MESSAGES or :SPECIAL."))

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

(defclass messages-buffer (buffer)
  ((lines :initform '() :accessor %messages-lines)
   (limit :initarg :limit :initform 1000 :reader messages-limit)
   (watchers :initform '() :accessor messages-watchers))
  (:documentation "What yogi has said, a line at a time, the last first.
Only the last LIMIT lines are kept."))

(defmethod buffer-kind ((buffer messages-buffer))
  :messages)

(defclass special-buffer (buffer) ()
  (:documentation "A buffer that no pane shows, as the places of the
sidebar are."))

(defmethod buffer-kind ((buffer special-buffer))
  :special)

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

(defun unregister-buffer (buffer)
  "Take BUFFER off *BUFFERS*. Return it."
  (setf *buffers* (remove buffer *buffers*))
  (notify-buffers)
  buffer)

(defun find-text-buffer (path)
  "Return the open text buffer for the file at PATH, or NIL."
  (find-if (lambda (buffer)
             (and (eq (buffer-kind buffer) :text)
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
