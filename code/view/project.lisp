(defpackage :yogi/view/project
  (:use :cl)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/basket
                #:directory-p)
  (:import-from :yogi/core/files
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/buffer
                #:the-welcome-buffer)
  (:import-from :yogi/core/rail
                #:create-project-entry
                #:find-rail-basket
                #:project-root
                #:set-project-root)
  (:import-from :yogi/view/pane
                #:pane-directory)
  (:import-from :yogi/view/frame
                #:frame-active
                #:frame-rail
                #:rail-show
                #:say)
  (:import-from :yogi/view/buffer
                #:open-text-file
                #:show-buffer)
  (:import-from :yogi/view/minibuffer
                #:ask-path)
  (:export #:project-of
           #:create-entry)
  (:documentation "Opening a directory or a project, closing it, and
making files and directories in it, whatever shows the project. C-x p d
opens a directory, C-x p p a project, C-x p c closes it and C-x p w shows
the welcome page."))

(in-package :yogi/view/project)


;;; Code:

(defun project-of (frame)
  "Return the project basket of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "project"))

(defun create-entry (frame basket kind directory name)
  "Make the file or directory called NAME, as KIND says, in DIRECTORY of
the project BASKET. A new file is opened in the active pane of FRAME. Say
why when it cannot be done."
  (handler-case
      (let ((path (create-project-entry basket kind directory name)))
        (when (eq kind :file)
          (open-text-file (frame-active frame) path)))
    (error (condition)
      (say frame (princ-to-string condition)))))

(defun existing-directory (frame path)
  "Return PATH normalized when it names a directory, else say so in
FRAME and return NIL."
  (let ((path (normalize-path path)))
    (if (directory-p path)
        path
        (progn (say frame (format nil "~A is not a directory" path))
               nil))))

(defun start-text (frame)
  "Return where to start when asking for a directory in FRAME: the
location of the active pane, with a slash after it."
  (let ((location (directory-location
                   (pane-directory (frame-active frame)))))
    (if (string= location "/")
        location
        (concatenate 'string location "/"))))

(define-command :open-directory (frame)
  "Ask for a directory, and show its files as the project, whatever
it holds."
  (ask-path (frame-active frame) "Open directory:" (start-text frame)
            (lambda (path)
              (let ((directory (existing-directory frame path)))
                (when directory
                  (set-project-root (project-of frame) directory))))))

(define-command :open-project (frame)
  "Ask for a path, and show the files of the project it is in, which is
found by the markers above it, or those of the directory when there are
none."
  (ask-path (frame-active frame) "Open project:" (start-text frame)
            (lambda (path)
              (let ((directory (existing-directory
                                frame
                                (if (directory-p path)
                                    path
                                    (parent-directory path)))))
                (when directory
                  (set-project-root (project-of frame)
                                    (or (project-root directory)
                                        directory)))))))

(define-command :close-project (frame)
  "Close the project, and show the welcome page in the active pane."
  (set-project-root (project-of frame) nil)
  (show-buffer (frame-active frame) (the-welcome-buffer)))

(define-command :show-welcome (frame)
  "Show the welcome page in the active pane."
  (show-buffer (frame-active frame) (the-welcome-buffer)))

(define-command :show-project (frame)
  "Show the tree of the project in the sidebar, which is shown if it
was hidden."
  (rail-show frame "project"))

(bind-key :frame "C-x p d" :open-directory)

(bind-key :frame "C-x p p" :open-project)

(bind-key :frame "C-x p c" :close-project)

(bind-key :frame "C-x p w" :show-welcome)
