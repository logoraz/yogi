(defpackage :yogi/view/gtk/project-view
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:box-append
                #:connect
                #:editable-text
                #:image-pixel-size
                #:make-box
                #:make-entry
                #:make-event-controller-focus
                #:make-image
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-pending
                #:directory-p
                #:item-path
                #:project-root
                #:row-depth
                #:row-item)
  (:import-from :yogi/core/buffer
                #:the-welcome-buffer)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/rail
                #:create-project-entry
                #:find-rail-basket
                #:note-opened-file
                #:project-basket
                #:project-basket-root
                #:set-project-root)
  (:import-from :yogi/view/gtk/basket-view
                #:after-fill
                #:after-make-page
                #:page-list-box
                #:page-rows
                #:show-page)
  (:import-from :yogi/view/gtk/browser-view
                #:*shelf-typing*
                #:browser-view-directory)
  (:import-from :yogi/view/gtk/buffer-view
                #:*file-opened-functions*
                #:open-text-file
                #:show-buffer)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:frame-rail
                #:say)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:import-from :yogi/view/gtk/minibuffer
                #:ask-path)
  (:export #:project-of)
  (:documentation "The Project view of the sidebar, which the lambda in
the rail shows: the files under the root of the project as a tree whose
directories open and shut, as the explorer of VS Code is. A click on a
directory opens or shuts it, and a click on a file edits it in the
active pane. The basket draws it; this adds what is special to a project:
the row where the name of a new file is typed, and the commands.

The root is found from the first file that is opened, as the nearest
directory above it that has a marker of a project, or its own directory
when there is none, and it changes when a file outside of it is
opened. C-x p d opens a directory as the root, C-x p p a project, whose
root is found from the path that is given, and C-x p c closes it. With
no root, the view and the pane say how to begin. A section at the bottom
of the view, which can be shut, always has the ways to begin, the scratch
buffer first, so the project can be changed from it."))

(in-package :yogi/view/gtk/project-view)


;;; Code:

(defun project-of (frame)
  "Return the project basket of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "project"))


;;; Making files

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

(defun make-name-row (frame basket pending depth)
  "Return the row of the tree in which the name of the new entry that
PENDING says, of the project BASKET, is typed, DEPTH levels in: an icon
and a text entry, where Enter makes it, and Escape, or leaving the entry,
gives up."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (entry (make-entry))
         (focus (make-event-controller-focus))
         (icon (make-image
                :icon-name (if (eq (first pending) :directory)
                               "yogi-chevron-right-symbolic"
                               "yogi-file-symbolic"))))
    (flet ((give-up ()
             (when (eq (basket-pending basket) pending)
               (basket-act basket :give-up))))
      (setf (image-pixel-size icon) 14
            (widget-hexpand-p entry) t
            (widget-margin-start box) (+ 6 (* 12 depth))
            (widget-margin-end box) 8
            (widget-margin-top box) 2
            (widget-margin-bottom box) 2)
      (widget-add-css-class entry "tree-name")
      (box-append box icon)
      (box-append box entry)
      (connect entry "activate"
               (lambda (entry)
                 (let ((name (string-trim " " (editable-text entry))))
                   (when (eq (basket-pending basket) pending)
                     (if (string= name "")
                         (give-up)
                         (create-entry frame basket (first pending)
                                       (second pending) name))))))
      (connect-keys entry
                    (lambda (keyval state)
                      (declare (ignore state))
                      (when (= keyval 65307)
                        (give-up)
                        t)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (give-up)))
      (widget-add-controller entry focus))
    (values box entry)))

(defmethod after-fill ((basket project-basket) page)
  (let ((pending (basket-pending basket)))
    (setf *shelf-typing* (and pending t))
    (when pending
      (let* ((rows (page-rows page))
             (list-box (page-list-box page))
             (at (position (second pending) rows
                           :key (lambda (pair)
                                  (item-path (row-item (car pair))))
                           :test #'string=))
             (depth (if at
                        (1+ (row-depth (car (aref rows at))))
                        0))
             (index (if at (1+ at) 0)))
        (multiple-value-bind (box entry)
            (make-name-row (yogi/view/gtk/basket-view::page-frame page)
                           basket pending depth)
          (gir:invoke (list-box 'insert) box index)
          (widget-grab-focus entry))))))

(defmethod after-make-page ((basket project-basket) page)
  (declare (ignore page))
  (push (lambda (path) (note-opened-file basket path))
        *file-opened-functions*))


;;; Commands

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
                   (browser-view-directory (frame-active frame)))))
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
  (show-page frame "project"))

(bind-key :frame "C-x p d" :open-directory)
(bind-key :frame "C-x p p" :open-project)
(bind-key :frame "C-x p c" :close-project)
(bind-key :frame "C-x p w" :show-welcome)
