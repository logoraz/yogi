(defpackage :yogi/view/buffer
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-size
                #:buffer-name
                #:cancel-buffer-job
                #:find-text-buffer
                #:make-search-buffer
                #:make-text-buffer
                #:neighbor-buffer
                #:notify-buffers
                #:register-buffer
                #:save-buffer-text
                #:scratch-buffer
                #:text-buffer-modified-p
                #:text-buffer-path
                #:the-messages-buffer
                #:the-scratch-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/dired
                #:directory-location
                #:open-entry)
  (:import-from :yogi/core/rail
                #:listed-buffers)
  (:import-from :yogi/view/pane
                #:*file-opened-functions*
                #:*saved-functions*
                #:act
                #:entry-at-point
                #:pane-buffer
                #:pane-directory
                #:refresh-echelon
                #:say-pane
                #:show-home)
  (:import-from :yogi/view/frame
                #:frame-active
                #:frame-views
                #:say
                #:select-view)
  (:import-from :yogi/view/minibuffer
                #:ask-path
                #:ask-yes-or-no)
  (:export #:show-buffer
           #:forget-editor
           #:go-to-buffer
           #:peek-buffer
           #:open-text-file
           #:save-text-buffer
           #:close-text-buffer)
  (:documentation "Buffers in panes, whatever draws them. A pane shows its
directory, or the text of a file, or the messages, which is the log of
what yogi said, or a search or the welcome page. The toolkit shows a
buffer, with methods of SHOW-BUFFER and FORGET-EDITOR.

A buffer may be shown in more than one pane. The text is the buffer's,
and each pane has an editor of its own on it.

C-x C-f opens a file, C-x C-s or C-x s saves it and C-x k closes the
buffer, which asks first when there is unsaved text. C-x d goes back to
the directory and C-h e shows the messages. e, in a directory, opens the
file at the point."))

(in-package :yogi/view/buffer)


;;; Code:

(defgeneric show-buffer (view buffer &key focus)
  (:documentation "Make the pane VIEW show BUFFER: its text or messages,
or, for a directory buffer, its listing, which becomes the directory the
pane browses. The focus goes to it unless FOCUS is false, which is for a
look at it."))

(defgeneric forget-editor (view buffer)
  (:documentation "Take what shows BUFFER out of the pane VIEW."))

(defmethod show-home ((view yogi/view/pane:pane))
  (show-buffer view (pane-directory view)))

(defun open-text-file (view path)
  "Show the file at PATH, as text, in the pane VIEW, opening a buffer
for it if there is none. When it cannot be read as text, say so and
leave the pane as it was. Return true when it was opened."
  (handler-case
      (let ((buffer (or (find-text-buffer path)
                        (let ((new (make-text-buffer path)))
                          (buffer-size new)
                          (register-buffer new)))))
        (show-buffer view buffer)
        (dolist (function *file-opened-functions*)
          (funcall function path))
        t)
    (error (condition)
      (say-pane view (princ-to-string condition))
      nil)))

(defun save-text-buffer (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW. The
scratch buffer is not saved: it says so. A buffer with no file yet asks
for where to put it."
  (cond
    ((typep buffer 'scratch-buffer)
     (say-pane view "The scratch buffer cannot be saved"))
    ((text-buffer-path buffer)
     (write-buffer-file view buffer))
    (t
     (ask-path view "Write file:"
               (format nil "~A/" (directory-location
                                  (pane-directory view)))
               (lambda (path)
                 (setf (text-buffer-path buffer) path)
                 (write-buffer-file view buffer)
                 (notify-buffers))))))

(defun write-buffer-file (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW."
  (handler-case
      (progn
        (save-buffer-text buffer (text-buffer-path buffer))
        (notify-buffers)
        (refresh-echelon view)
        (say-pane view (format nil "Wrote ~A" (text-buffer-path buffer)))
        (dolist (function *saved-functions*)
          (funcall function view buffer)))
    (error (condition)
      (say-pane view (princ-to-string condition)))))

(defun close-text-buffer (frame buffer)
  "Close the text BUFFER: every pane of FRAME that shows it goes back to
its directory, and the text is let go."
  (dolist (view (frame-views frame))
    (when (eq (pane-buffer view) buffer)
      (show-home view))
    (forget-editor view buffer))
  (cancel-buffer-job buffer)
  (unregister-buffer buffer))

(defun go-to-buffer (frame buffer)
  "Show BUFFER in FRAME: a directory buffer in the pane that browses it,
which becomes the active one, or else in the active pane; any other
buffer in the active pane."
  (let ((view (and (eq (buffer-kind buffer) :directory)
                   (find buffer (frame-views frame)
                         :key #'pane-directory))))
    (cond (view
           (select-view frame view)
           (show-home view))
          (t (show-buffer (frame-active frame) buffer)))))

(defun peek-buffer (frame buffer)
  "Show BUFFER in the active pane of FRAME to look at it: the focus stays
where it is. A directory is the one of its pane,
which is shown only when that pane is the active one."
  (let ((view (frame-active frame)))
    (when (or (not (eq (buffer-kind buffer) :directory))
              (eq buffer (pane-directory view)))
      (show-buffer view buffer :focus nil))))

(defun cycle-class (buffer)
  "Return what BUFFER is cycled among: a directory with the directories,
a search with the searches, and any text, the messages and the welcome
page with each other."
  (case (buffer-kind buffer)
    (:directory :directory)
    (:search :search)
    (t :text)))

(defun cycle-buffer (frame step)
  "Show the buffer STEP places on from the one in the active pane of
FRAME, among the open buffers of its kind, going round at the ends,
which is what C-x Right and C-x Left do."
  (let* ((current (pane-buffer (frame-active frame)))
         (class (cycle-class current))
         (buffers (remove-if-not
                   (lambda (buffer) (eq class (cycle-class buffer)))
                   (listed-buffers)))
         (target (neighbor-buffer buffers current step)))
    (cond ((null target) (say frame "No buffer of this kind"))
          ((eq target current) (say frame "Only buffer of this kind"))
          (t (go-to-buffer frame target)))))

;;; Commands

(define-command :edit-entry (view)
  "Edit the file at the point as text, or go into a directory."
  (let ((entry (entry-at-point view)))
    (cond ((null entry) :pass)
          ((entry-directory-p entry)
           (act view (lambda ()
                       (open-entry (pane-directory view) entry))))
          (t (open-text-file view (entry-path entry))))))

(define-command :find-file (frame)
  "Ask for a file, and edit it as text."
  (let ((view (frame-active frame)))
    (ask-path view "Find file:"
              (format nil "~A/" (directory-location
                                 (pane-directory view)))
              (lambda (path) (open-text-file view path)))))

(define-command :save-buffer (frame)
  "Save the text in the active pane to its file."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (if (eq (buffer-kind buffer) :text)
        (save-text-buffer view buffer)
        (say frame "Nothing to save"))))

(define-command :close-buffer (frame)
  "Close the buffer of the active pane, asking first when its text has
not been saved. A directory has nothing to close."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (cond ((eq (buffer-kind buffer) :directory)
           (say frame "Nothing to close"))
          ((member (buffer-kind buffer) '(:messages :welcome))
           (show-home view))
          ((and (eq (buffer-kind buffer) :text)
                (not (typep buffer 'scratch-buffer))
                (text-buffer-modified-p buffer))
           (ask-yes-or-no view
                          (format nil "~A has unsaved changes. Close it?"
                                  (buffer-name buffer))
                          (lambda () (close-text-buffer frame buffer))))
          (t (close-text-buffer frame buffer)))))

(define-command :search-files (frame)
  "Search for files by name under the directory of the active pane, and
show what is found, as it is found, in that pane."
  (let* ((view (frame-active frame))
         (root (directory-location (pane-directory view)))
         (buffer (register-buffer (make-search-buffer root))))
    (show-buffer view buffer)))

(define-command :next-buffer (frame)
  "Show the next buffer of the kind of the active pane."
  (cycle-buffer frame 1))

(define-command :previous-buffer (frame)
  "Show the previous buffer of the kind of the active pane."
  (cycle-buffer frame -1))

(define-command :show-scratch (frame)
  "Show the scratch buffer, in the active pane."
  (show-buffer (frame-active frame) (the-scratch-buffer)))

(define-command :show-messages (frame)
  "Show what yogi has said, in the active pane."
  (show-buffer (frame-active frame) (the-messages-buffer)))

(define-command :show-directory (frame)
  "Show the directory of the active pane again."
  (show-home (frame-active frame)))

(bind-key :frame "C-x C-f" :find-file)
(bind-key :frame "C-x C-s" :save-buffer)
(bind-key :frame "C-x s" :save-buffer)
(bind-key :frame "C-x k" :close-buffer)
(bind-key :frame "C-x d" :show-directory)
(bind-key :frame "C-h e" :show-messages)
(bind-key :frame "C-x x s" :show-scratch)
(bind-key :frame "C-x Right" :next-buffer)
(bind-key :frame "C-x Left" :previous-buffer)
(bind-key :frame "M-s f" :search-files)
(bind-key :dired "e" :edit-entry)
