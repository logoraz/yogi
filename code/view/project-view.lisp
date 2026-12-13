(defpackage :yogi/view/project-view
  (:use :cl)
  (:import-from :gtk
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:button-child
                #:connect
                #:label-text
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-select-row
                #:list-box-selected-row
                #:list-box-remove-all
                #:list-box-row-index
                #:image-pixel-size
                #:make-box
                #:make-image
                #:make-button
                #:make-label
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:stack-add-named
                #:stack-visible-child-name
                #:make-stack
                #:widget-add-css-class
                #:widget-halign
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-visible-p
                #:widget-vexpand-p)
  (:import-from :yogi/base/buffer
                #:the-welcome-buffer)
  (:import-from :yogi/base/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/base/browser
                #:browser-location)
  (:import-from :yogi/base/paths
                #:parent-directory
                #:normalize-path)
  (:import-from :yogi/base/project
                #:directory-p
                #:path-under-p
                #:project-name
                #:project-root
                #:tree-row-depth
                #:tree-row-directory-p
                #:tree-row-expanded-p
                #:tree-row-name
                #:tree-row-path
                #:tree-rows)
  (:import-from :yogi/view/browser-view
                #:browser-view-browser
                #:browser-view-buffer
                #:browser-view-listing-p)
  (:import-from :yogi/view/buffer-view
                #:*file-opened-functions*
                #:open-text-file
                #:show-buffer
                #:show-group)
  (:import-from :yogi/view/frame
                #:frame-active
                #:frame-focusers
                #:frame-lists
                #:set-zone
                #:frame-shelf
                #:frame-toggle
                #:say)
  (:import-from :yogi/view/minibuffer
                #:ask-path)
  (:export #:*project-root*
           #:set-project-root
           #:enter-project-view
           #:make-project-page
           #:watch-project)
  (:documentation "The Project view of the sidebar, which the lambda in
the rail shows: the files under the root of the project as a tree whose
directories open and shut, as the explorer of VS Code is. A click on a
directory opens or shuts it, and a click on a file edits it in the
active pane.

The root is found from the first file that is opened, as the nearest
directory above it that has a marker of a project, or its own directory
when there is none, and it changes when a file outside of it is
opened. C-x p d opens a directory as the root, C-x p p a project, whose
root is found from the path that is given, and C-x p c closes it. With
no root, the view and the pane say how to begin, on a welcome page."))

(in-package :yogi/view/project-view)


;;; Code:

(defvar *project-root* nil
  "The directory the tree shows, or NIL when no project is open.")

(defvar *expanded* '()
  "The directories of the tree that are open, as paths.")

(defvar *project-watchers* '()
  "The functions called when the root or what is open changes.")

(defun watch-project (function)
  "Have FUNCTION, with no arguments, called whenever the project, or
what is open in its tree, changes."
  (push function *project-watchers*))

(defun notify-project ()
  "Tell those who watch the project that it changed."
  (dolist (watcher (reverse *project-watchers*))
    (funcall watcher)))

(defun set-project-root (root)
  "Make ROOT, a path, or NIL for none, the root of the project, with
every directory shut."
  (setf *project-root* (and root (normalize-path root))
        *expanded* '())
  (notify-project))

(defun toggle-directory (path)
  "Open the directory at PATH in the tree if it is shut, and shut it if
it is open."
  (setf *expanded* (if (member path *expanded* :test #'string=)
                       (remove path *expanded* :test #'string=)
                       (cons path *expanded*)))
  (notify-project))

(defun note-opened-file (path)
  "Called when the file at PATH has been opened: take its project, or
its directory when it has none, as the root, unless the tree already
holds it."
  (unless (and *project-root* (path-under-p path *project-root*))
    (set-project-root (or (project-root path) (parent-directory path)))))


;;; Page

(defun make-tree-row-widget (row)
  "Return what a line of the tree holds, as in the explorer of VS Code:
the arrow of a directory, which points down when it is open, or the icon
of a file, indented by how deep ROW is, and its name."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (directory-p (tree-row-directory-p row))
         (icon (make-image
                :icon-name (cond ((not directory-p) "yogi-file-symbolic")
                                 ((tree-row-expanded-p row)
                                  "yogi-chevron-down-symbolic")
                                 (t "yogi-chevron-right-symbolic"))))
         (name (make-label :str (tree-row-name row))))
    (setf (label-xalign name) 0.0
          (image-pixel-size icon) (if directory-p 12 14)
          (widget-margin-start box) (+ 6 (* 12 (tree-row-depth row)))
          (widget-margin-end box) 8
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2)
    (unless directory-p
      (incf (widget-margin-start box) 16))
    (widget-add-css-class icon "dim-label")
    (box-append box icon)
    (box-append box name)
    box))

(defun make-start-button (title command frame)
  "Return a flat button called TITLE that runs COMMAND on FRAME."
  (let ((button (make-button))
        (label (make-label :str title)))
    (setf (label-xalign label) 0.0
          (button-child button) label)
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (run-command command frame)))
    button))

(defun make-empty-page (frame)
  "Return the page of the tree for when no project is open: what to
do to open one."
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 4))
        (heading (make-label :str "No project open")))
    (setf (widget-margin-start heading) 12
          (widget-margin-top heading) 12
          (widget-margin-bottom heading) 8
          (widget-halign heading) +align-start+)
    (widget-add-css-class heading "dim-label")
    (box-append page heading)
    (box-append page (make-start-button "Scratch Buffer" :show-scratch
                                        frame))
    (box-append page (make-start-button "Open File" :find-file frame))
    (box-append page (make-start-button "Open Directory"
                                        :open-directory frame))
    (box-append page (make-start-button "Open Project"
                                        :open-project frame))
    page))

(defun make-project-page (frame)
  "Return the page of the Project view of the sidebar of FRAME: the tree
under the root of the project, made again whenever the project or what is
open in it changes, or the page that says how to open one. The row of a
directory that was opened or shut keeps the focus when the tree is made
again."
  (let ((stack (make-stack))
        (page (make-box :orientation +orientation-vertical+ :spacing 0))
        (heading (make-label :str ""))
        (list-box (make-list-box))
        (scroller (make-scrolled-window))
        (shown (vector))
        (keep nil))
    (setf (label-xalign heading) 0.0
          (widget-margin-start heading) 12
          (widget-margin-end heading) 12
          (widget-margin-top heading) 12
          (widget-margin-bottom heading) 4
          (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (widget-add-css-class heading "caption-heading")
    (widget-add-css-class heading "dim-label")
    (widget-add-css-class list-box "navigation-sidebar")
    (widget-add-css-class list-box "project-tree")
    (box-append page heading)
    (box-append page scroller)
    (stack-add-named stack (make-empty-page frame) "empty")
    (stack-add-named stack page "tree")
    (push (cons "project" list-box) (frame-lists frame))
    (push (cons "project"
                (lambda ()
                  (let ((row (and *project-root*
                                  (or (list-box-selected-row list-box)
                                      (list-box-get-row-at-index
                                       list-box 0)))))
                    (when row
                      (set-zone frame :shelf)
                      (widget-grab-focus row)
                      t))))
          (frame-focusers frame))
    (flet ((fill-tree ()
             (list-box-remove-all list-box)
             (cond (*project-root*
                    (setf shown (coerce (tree-rows *project-root*
                                                   *expanded*)
                                        'vector)
                          (label-text heading)
                          (string-upcase (project-name *project-root*))
                          (widget-tooltip-text heading) *project-root*
                          (stack-visible-child-name stack) "tree")
                    (loop :for row :across shown
                          :do (list-box-append
                               list-box (make-tree-row-widget row)))
                    (when keep
                      (let ((index (position keep shown
                                             :key #'tree-row-path
                                             :test #'string=)))
                        (setf keep nil)
                        (when index
                          (let ((row (list-box-get-row-at-index
                                      list-box index)))
                            (list-box-select-row list-box row)
                            (widget-grab-focus row))))))
                   (t (setf shown (vector)
                            (stack-visible-child-name stack) "empty")))))
      (fill-tree)
      (watch-project #'fill-tree))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let ((index (list-box-row-index row)))
                 (when (< -1 index (length shown))
                   (let ((row (aref shown index)))
                     (if (tree-row-directory-p row)
                         (progn
                           (setf keep (tree-row-path row))
                           (toggle-directory (tree-row-path row)))
                         (open-text-file (frame-active frame)
                                         (tree-row-path row))))))))
    stack))

(defun enter-project-view (frame)
  "Called when the Project view of the sidebar of FRAME is shown: the
panes show their texts, or the welcome page, as the group of the view
has it."
  (show-group frame "project"))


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
  (let ((location (browser-location
                   (browser-view-browser (frame-active frame)))))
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
                  (set-project-root directory))))))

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
                  (set-project-root (or (project-root directory)
                                        directory)))))))

(define-command :close-project (frame)
  "Close the project, and show the welcome page in the active pane."
  (set-project-root nil)
  (show-buffer (frame-active frame) (the-welcome-buffer)))

(define-command :show-welcome (frame)
  "Show the welcome page in the active pane."
  (show-buffer (frame-active frame) (the-welcome-buffer)))

(define-command :show-project (frame)
  "Show the tree of the project in the sidebar, which is shown if it
was hidden."
  (let ((sidebar (frame-shelf frame)))
    (when sidebar
      (setf (stack-visible-child-name sidebar) "project")
      (unless (widget-visible-p sidebar)
        (funcall (frame-toggle frame)))
      (enter-project-view frame))))

(pushnew #'note-opened-file *file-opened-functions*)

(bind-key :frame "C-x p d" :open-directory)
(bind-key :frame "C-x p p" :open-project)
(bind-key :frame "C-x p c" :close-project)
(bind-key :frame "C-x p w" :show-welcome)
