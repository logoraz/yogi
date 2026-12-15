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
                #:editable-text
                #:image-pixel-size
                #:make-entry
                #:make-event-controller-focus
                #:widget-add-controller
                #:make-box
                #:make-image
                #:make-button
                #:make-label
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:stack-visible-child-name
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
                #:join-path
                #:parent-directory
                #:normalize-path)
  (:import-from :yogi/view/icons #:file-icon-name)
  (:import-from :yogi/base/settings
                #:define-setting
                #:setting)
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
                #:browser-view-listing-p
                #:*shelf-typing*)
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
  (:import-from :yogi/view/location
                #:connect-keys)
  (:import-from :yogi/view/minibuffer
                #:ask-path)
  (:export #:*project-root*
           #:set-project-root
           #:restore-project-root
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
no root, the view and the pane say how to begin, on a welcome page.
A section at the top of the view, which can be shut, always has the ways
to begin, the scratch buffer first, so the project can be changed from
it."))

(in-package :yogi/view/project-view)


;;; Code:

(defvar *project-root* nil
  "The directory the tree shows, or NIL when no project is open.")

(define-setting :project-root nil
  :type '(or null string)
  :documentation "The directory of the project that was open when yogi
was left, which the tree shows again at the next start.")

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
        *expanded* '()
        (setting :project-root) *project-root*)
  (notify-project))

(defun restore-project-root ()
  "Open the project that was open when yogi was left, as the setting
:PROJECT-ROOT has it, if its directory is still there. Return the root,
or NIL."
  (let ((root (setting :project-root)))
    (when (and root (directory-p root))
      (set-project-root root)
      *project-root*)))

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


;;; Making files

(defvar *pending* nil
  "NIL, or a list of the kind, :FILE or :DIRECTORY, and the directory of
the new entry whose name is being typed in a row of the tree.")

(defun make-action-button (icon tooltip function)
  "Return a flat button of the icon named ICON, with TOOLTIP, that calls
FUNCTION when it is clicked."
  (let ((button (make-button))
        (image (make-image :icon-name icon)))
    (setf (image-pixel-size image) 14
          (button-child button) image
          (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "flat")
    (widget-add-css-class button "tree-action")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun ensure-directory (path)
  "Make the directory PATH and the ones above it that are missing."
  (ensure-directories-exist
   (sb-ext:parse-native-namestring (concatenate 'string path "/"))))

(defun create-entry (frame kind directory name)
  "Make the file or directory called NAME, as KIND says, in DIRECTORY,
with the directories above it that are missing, and show it in the tree.
A new file is opened in the active pane of FRAME. Say why when it cannot
be done."
  (let ((path (join-path directory name)))
    (handler-case
        (cond ((or (directory-p path)
                   (probe-file (sb-ext:parse-native-namestring path)))
               (say frame (format nil "~A exists already" path)))
              (t
               (if (eq kind :directory)
                   (ensure-directory path)
                   (progn
                     (ensure-directory (parent-directory path))
                     (with-open-file
                         (out (sb-ext:parse-native-namestring path)
                              :direction :output
                              :if-does-not-exist :create)
                       (declare (ignorable out)))))
               (pushnew directory *expanded* :test #'string=)
               (notify-project)
               (when (eq kind :file)
                 (open-text-file (frame-active frame) path))))
      (error (condition)
        (say frame (princ-to-string condition))))))

(defun make-name-row (frame pending depth)
  "Return the row of the tree in which the name of the new entry that
PENDING says is typed, DEPTH levels in: an icon and a text entry, where
Enter makes it, and Escape, or leaving the entry, gives up."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (entry (make-entry))
         (focus (make-event-controller-focus))
         (icon (make-image
                :icon-name (if (eq (first pending) :directory)
                               "yogi-chevron-right-symbolic"
                               "yogi-file-symbolic"))))
    (flet ((give-up ()
             (when (eq *pending* pending)
               (setf *pending* nil)
               (notify-project))))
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
                   (when (eq *pending* pending)
                     (setf *pending* nil)
                     (if (string= name "")
                         (notify-project)
                         (create-entry frame (first pending)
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


;;; Page

(defun make-tree-row-widget (row)
  "Return what a line of the tree holds, as in the explorer of VS Code:
the arrow of a directory, which points down when it is open, or the icon
of the kind of a file, in the same place, indented by how deep ROW is, and
its name. A file is level with the directories beside it."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (directory-p (tree-row-directory-p row))
         (icon (make-image
                :icon-name (cond ((not directory-p)
                                  (file-icon-name (tree-row-name row)))
                                 ((tree-row-expanded-p row)
                                  "yogi-chevron-down-symbolic")
                                 (t "yogi-chevron-right-symbolic"))))
         (name (make-label :str (tree-row-name row))))
    (setf (label-xalign name) 0.0
          (image-pixel-size icon) 14
          (widget-margin-start box) (+ 6 (* 12 (tree-row-depth row)))
          (widget-margin-end box) 8
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2)
    (when directory-p
      (widget-add-css-class icon "dim-label"))
    (box-append box icon)
    (box-append box name)
    box))

;;; Sections

(define-setting :basket-section-open nil
  :type 'boolean
  :documentation "True when the Basket section at the bottom of the Lambda
view is open while a project is.")

(defun make-section (title body open &key grow on-toggle actions)
  "Return a section of a view of the sidebar, as the explorer of VS Code
has them: a header that is TITLE, in capitals, with an arrow that points
down when the section is open and right when it is shut, over BODY, a
widget, which is shown while it is open. It starts open when OPEN is true,
and fills the room that is left while it is open when GROW is. ON-TOGGLE,
a function of whether it is open now, is called when the header is
clicked. ACTIONS, a list of buttons, are put at the end of the header,
always shown. The label of the header is the second value, and the function
that opens or shuts the section the third."
  (let* ((section (make-box :orientation +orientation-vertical+
                            :spacing 0))
         (header (make-button))
         (row (make-box :orientation +orientation-horizontal+ :spacing 6))
         (down (make-image :icon-name "yogi-chevron-down-symbolic"))
         (right (make-image :icon-name "yogi-chevron-right-symbolic"))
         (label (make-label :str title)))
    (flet ((show (open)
             (setf (widget-visible-p body) open
                   (widget-visible-p down) open
                   (widget-visible-p right) (not open)
                   (widget-vexpand-p section) (and open grow))))
      (setf (image-pixel-size down) 12
            (image-pixel-size right) 12
            (label-xalign label) 0.0
            (widget-margin-start row) 6
            (button-child header) row)
      (widget-add-css-class header "flat")
      (widget-add-css-class header "section-header")
      (widget-add-css-class label "caption-heading")
      (box-append row down)
      (box-append row right)
      (box-append row label)
      (setf (widget-hexpand-p header) t)
      (if actions
          (let ((top (make-box :orientation +orientation-horizontal+
                               :spacing 0)))
            (box-append top header)
            (dolist (action actions)
              (box-append top action))
            (box-append section top))
          (box-append section header))
      (box-append section body)
      (show open)
      (connect header "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (let ((open (not (widget-visible-p body))))
                   (show open)
                   (when on-toggle (funcall on-toggle open)))))
      (values section label #'show))))

(defun make-start-button (title command frame)
  "Return a flat button called TITLE that runs COMMAND on FRAME."
  (let ((button (make-button))
        (label (make-label :str title)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 12
          (button-child button) label)
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (run-command command frame)))
    button))

(defun make-basket-section (frame)
  "Return the Basket section of the Lambda view: the scratch buffer first,
then the ways to open a file, a directory or a project, and to close the
one that is open. The first button is the second value, and the function
that opens or shuts the section the third."
  (let ((body (make-box :orientation +orientation-vertical+ :spacing 0))
        (first nil))
    (dolist (item '(("Scratch Buffer" :show-scratch)
                    ("Open File" :find-file)
                    ("Open Directory" :open-directory)
                    ("Open Project" :open-project)
                    ("Close Project" :close-project)))
      (let ((button (make-start-button (first item) (second item) frame)))
        (unless first (setf first button))
        (box-append body button)))
    (multiple-value-bind (section label show)
        (make-section "BASKET" body (setting :basket-section-open)
                      :on-toggle (lambda (open)
                                   (when *project-root*
                                     (setf (setting :basket-section-open)
                                           open))))
      (declare (ignore label))
      (values section first show))))

(defun target-directory (shown list-box)
  "Return the directory a new entry goes in: the selected row of the
tree when it is a directory, the directory of the selected file, or the
root when no row is selected."
  (let* ((row (list-box-selected-row list-box))
         (index (and row (list-box-row-index row)))
         (entry (and index (< -1 index (length shown))
                     (aref shown index))))
    (cond ((null entry) *project-root*)
          ((tree-row-directory-p entry) (tree-row-path entry))
          (t (parent-directory (tree-row-path entry))))))

(defun start-entry (kind shown list-box)
  "Begin typing the name of a new file or directory, as KIND says, in
the directory the selection says, which is opened to show it."
  (when *project-root*
    (let ((directory (target-directory shown list-box)))
      (unless (string= directory *project-root*)
        (pushnew directory *expanded* :test #'string=))
      (setf *pending* (list kind directory))
      (notify-project))))

(defun show-name-row (frame list-box shown)
  "Put the row where the name of the new entry is typed in LIST-BOX, as
the first in its directory, and give it the focus. SHOWN is the vector of
the rows of the tree."
  (let* ((directory (second *pending*))
         (at (position directory shown :key #'tree-row-path
                                       :test #'string=))
         (depth (if at (1+ (tree-row-depth (aref shown at))) 0))
         (index (if at (1+ at) 0)))
    (multiple-value-bind (box entry)
        (make-name-row frame *pending* depth)
      (gir:invoke (list-box 'insert) box index)
      (widget-grab-focus entry))))

(defun tree-actions (shown-function list-box frame)
  "Return the buttons at the end of the header of the tree, as the
explorer of VS Code has them: a new file, a new directory, read the
tree again, and shut every directory. SHOWN-FUNCTION returns the rows."
  (declare (ignorable frame))
  (list (make-action-button
         "yogi-new-file-symbolic" "New File..."
         (lambda () (start-entry :file (funcall shown-function) list-box)))
        (make-action-button
         "yogi-new-folder-symbolic" "New Folder..."
         (lambda ()
           (start-entry :directory (funcall shown-function) list-box)))
        (make-action-button
         "yogi-refresh-symbolic" "Refresh Explorer"
         #'notify-project)
        (make-action-button
         "yogi-collapse-symbolic" "Collapse Folders in Explorer"
         (lambda ()
           (setf *expanded* '())
           (notify-project)))))

(defun make-project-page (frame)
  "Return the page of the Project view of the sidebar of FRAME, as the
explorer of VS Code has it: the tree under the root of the project at
the top, made again whenever the project or what is open in it changes,
and the Basket section below it, thin and shut until it is opened. With no
project the tree is gone and the Basket fills the view, open, so that the
way to begin is the first thing there. The row of a directory that was
opened or shut keeps the focus when the tree is made again."
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 0))
        (list-box (make-list-box))
        (scroller (make-scrolled-window))
        (shown (vector))
        (keep nil))
    (setf (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (widget-add-css-class list-box "navigation-sidebar")
    (widget-add-css-class list-box "project-tree")
    (multiple-value-bind (basket first show-basket) (make-basket-section
                                                     frame)
      (multiple-value-bind (tree heading)
          (make-section "" scroller t :grow t
                        :actions (tree-actions
                                  (lambda () shown) list-box frame))
        (box-append page tree)
        (box-append page basket)
        (push (cons "project" list-box) (frame-lists frame))
        (push (cons "project"
                    (lambda ()
                      (let ((row (and *project-root*
                                      (or (list-box-selected-row list-box)
                                          (list-box-get-row-at-index
                                           list-box 0)))))
                        (cond (row
                               (set-zone frame :shelf)
                               (widget-grab-focus row)
                               t)
                              ((widget-visible-p first)
                               (set-zone frame :shelf)
                               (widget-grab-focus first)
                               t)))))
              (frame-focusers frame))
        (flet ((fill-tree ()
                 (list-box-remove-all list-box)
                 (setf *shelf-typing* (and *pending* t))
                 (setf (widget-visible-p tree) (and *project-root* t)
                       (widget-vexpand-p basket) (null *project-root*))
                 (cond (*project-root*
                        (funcall show-basket (setting :basket-section-open))
                        (setf shown (coerce (tree-rows *project-root*
                                                       *expanded*)
                                            'vector)
                              (label-text heading)
                              (string-upcase (project-name *project-root*))
                              (widget-tooltip-text heading) *project-root*)
                        (loop :for row :across shown
                              :do (list-box-append
                                   list-box (make-tree-row-widget row)))
                        (when *pending*
                          (show-name-row frame list-box shown))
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
                       (t (setf shown (vector))
                          (funcall show-basket t)
                          (setf (widget-vexpand-p basket) t)))))
          (fill-tree)
          (watch-project #'fill-tree))))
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
    page))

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
