(defpackage :yogi/workbench/menu
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-order
                #:directory-show-hidden-p
                #:entry-marked-p
                #:mark-entry
                #:marked-entries
                #:unmark-entry)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path
                #:in-trash-p)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keys
                #:run-command)
  (:import-from :yogi/core/process
                #:doas-active-p)
  (:import-from :yogi/workbench/pane
                #:act-open
                #:pane-directory
                #:pane-mode
                #:refresh-marks
                #:show-status
                #:sort-listing-by
                #:toggle-hidden-listing
                #:toggle-view-mode)
  (:import-from :yogi/workbench/basket
                #:context-add-items
                #:keep-items)
  (:import-from :yogi/workbench/dired
                #:ask-delete
                #:ask-empty-trash
                #:ask-make-directory
                #:ask-make-file
                #:ask-rename
                #:ask-transfer
                #:ask-trash
                #:toggle-doas)
  (:import-from :yogi/workbench/frame
                #:say
                #:frame-active
                #:frame-reset)
  (:export #:context-targets
           #:menu-items
           #:background-items
           #:rail-user-items
           #:rail-settings-items
           #:settings-items
           #:*menu-bar*
           #:menu-bar-menus
           #:command-item
           #:*scribe-actions*)
  (:documentation "What the menus offer and what the Scribe page offers,
as lists of a label and a function, whatever draws them. The menu over a
row has what can be done to the file, the ones that the keys of the
window do, on the marked files when the one clicked is marked, else on
the one clicked alone. The menus of the rail and the settings menu have
the user, doas, the config, the layout and the sidebar. The menu bar of
the window has File, Edit, View and Help, each a list of what the
commands of yogi do, with the keys that do it too."))

(in-package :yogi/workbench/menu)


;;; Code:

(define-setting :sidebar-visible t
  :type 'boolean
  :documentation "True when the sidebar is shown.")

(define-setting :sidebar-width 280
  :type '(integer 100 1000)
  :documentation "The width, in pixels, of the sidebar when it is shown.")

(define-setting :address-bar-width 520
  :type '(integer 200 2000)
  :documentation "The width, in pixels, of the minibuffer in the header,
which leaves room at its sides to take the window by.")

(defparameter *scribe-actions*
  '(("yogi-folder-symbolic" "Dired" "" :open-home)
    ("yogi-file-symbolic" "New File" "C-x x n" :new-file)
    ("yogi-file-symbolic" "Open File" "C-x C-f" :quick-open)
    ("yogi-folder-symbolic" "Open Directory" "C-x p d" :open-directory)
    ("yogi-folder-symbolic" "Clone Git Repository" ""
     :clone-repository))
  "What the Scribe page offers, each as an icon, a title, the keys that
do it too, and the command that does it.")

(defun context-targets (browser entry)
  "Return the entries that the context menu of ENTRY is for: all the
marked ones when ENTRY is one of them, else ENTRY alone."
  (if (entry-marked-p browser entry)
      (marked-entries browser)
      (list entry)))

(defun background-items (view &optional (contexts t))
  "Return what the context menu of the empty part of the listing of VIEW
offers, as a list of (LABEL . FUNCTION), the most general first: a new
file or directory in the directory shown, then, with CONTEXTS true, to put
it in a context, then a line, then what is only for the place it is, which
is to empty the trash when it is the trash."
  (append
   (list (cons "New File..."
               (lambda () (ask-make-file view)))
         (cons "New Folder..."
               (lambda () (ask-make-directory view))))
   (when contexts
     (let* ((here (directory-location (pane-directory view)))
            (items (append (keep-items view here)
                           (context-add-items view here))))
       (when items
         (cons (cons nil nil) items))))
   (when (in-trash-p (directory-location (pane-directory view)))
     (list (cons nil nil)
           (cons "Empty Trash..."
                 (lambda () (ask-empty-trash view)))))))

(defun menu-items (view entry)
  "Return what the context menu of ENTRY in VIEW offers, as a list of
(LABEL . FUNCTION), a function with no arguments, in order: first what
the menu of the empty part of the listing offers, then a line, then what
can be done to ENTRY. A label of NIL is a line between two groups."
  (let* ((browser (pane-directory view))
         (targets (context-targets browser entry))
         (marked (entry-marked-p browser entry)))
    (flet ((mark ()
             (if marked
                 (unmark-entry browser entry)
                 (mark-entry browser entry))
             (refresh-marks view)
             (show-status view)))
      (append
       (background-items view nil)
       (list (cons nil nil)
             (cons "Open"
                   (lambda ()
                     (act-open view entry)))
             (cons (if marked "Unmark" "Mark") #'mark)
             (cons nil nil)
             (cons "Rename..."
                   (lambda () (ask-rename view targets)))
             (cons "Copy to..."
                   (lambda () (ask-transfer view :copy "Copy" targets)))
             (cons "Move to..."
                   (lambda () (ask-transfer view :move "Move" targets)))
             (cons nil nil))
       (let ((items (append (keep-items view (entry-path entry))
                            (when (entry-directory-p entry)
                              (context-add-items view
                                                 (entry-path entry))))))
         (when items
           (append items (list (cons nil nil)))))
       (unless (in-trash-p (directory-location browser))
         (list (cons "Move to Trash"
                     (lambda () (ask-trash view targets)))))
       (list (cons "Delete..."
                   (lambda () (ask-delete view targets))))))))

(defun rail-user-items (frame)
  "Return the items of the menu of the user button of the rail: the user
the window runs as, and doas, which turns the file operations of dired
into ones done as root, and back. FRAME says so."
  (let ((user (or (uiop:getenv "USER") "user")))
    (list (cons (format nil "~A (current)" user)
                (lambda () (say frame (format nil "Running as ~A" user))))
          (cons (if (doas-active-p) "Stop doas" "doas")
                (lambda ()
                  (let ((view (frame-active frame)))
                    (toggle-doas view)))))))

(defun rail-settings-items (frame)
  "Return the items of the menu of the settings button of the rail, which
has an item for the window of FRAME that reloads the config, one that
puts the layout of the window back to the default, all of it, and one
that says what yogi is and runs on."
  (list (cons "Reload config"
              (lambda () (run-command :reload-config frame)))
        (cons "Reset layout"
              (lambda ()
                (when (frame-reset frame)
                  (funcall (frame-reset frame)))))
        (cons nil nil)
        (cons "About Yogi"
              (lambda () (run-command :show-about frame)))))

(defparameter *sort-labels*
  '((:name . "Sort by name")
    (:name-reverse . "Sort by name, reversed")
    (:marked . "Sort by marks")
    (:flagged . "Sort by deletion flags")
    (:arrived . "Sort by moved or copied"))
  "The label of each order a directory is listed in.")

(defun sort-items (view)
  "Return the items that list the directory of VIEW in each order, in the
form of the context menu, the one it is in marked as current, and a line
after them."
  (let ((now (directory-order (pane-directory view))))
    (append
     (mapcar (lambda (entry)
               (cons (if (eq (car entry) now)
                         (format nil "~A (current)" (cdr entry))
                         (cdr entry))
                     (lambda () (sort-listing-by view (car entry)))))
             *sort-labels*)
     (list (cons nil nil)))))

(defun settings-items (frame toggle reset)
  "Return the items of the settings menu of FRAME, in the form of the
context menu. TOGGLE and RESET are the functions that show or hide the
sidebar and that put the layout back to its default, or NIL when the
window has no sidebar."
  (let* ((view (frame-active frame))
         (browser (pane-directory view)))
    (append
     (list (cons (if (eq (pane-mode view) :grid)
                     "Show as list"
                     "Show as grid")
                 (lambda () (toggle-view-mode view)))
           (cons (if (directory-show-hidden-p browser)
                     "Hide hidden files"
                     "Show hidden files")
                 (lambda ()
                   (toggle-hidden-listing view)))
           (cons nil nil))
     (sort-items view)
     (when toggle
       (list (cons (if (setting :sidebar-visible)
                       "Hide sidebar"
                       "Show sidebar")
                   toggle)
             (cons nil nil)
             (cons "Reset layout" reset))))))


;;; The Menu Bar

(defparameter *menu-bar*
  '(("File"
     ("Open File..." :quick-open)
     ("Open Path..." :open-path)
     ("Open Directory..." :open-directory)
     ("Open Project..." :open-project)
     ("Close Project" :close-project)
     nil
     ("Scratch Buffer" :show-scratch)
     ("Save" :save-buffer)
     ("Close Buffer" :close-buffer)
     nil
     ("Rename..." :rename)
     ("Copy to..." :copy)
     ("Move to..." :move)
     ("Move to Trash" :trash)
     ("Delete..." :delete)
     nil
     ("Quit" :quit))
    ("Edit"
     ("Undo" :editor-undo)
     ("Redo" :editor-redo)
     nil
     ("Cut" :editor-kill-region)
     ("Copy" :editor-copy-region)
     ("Paste" :editor-yank)
     nil
     ("Mark" :mark)
     ("Unmark" :unmark)
     ("Invert Marks" :invert-marks)
     nil
     ("Find..." :find-forward)
     ("Replace..." :find-replace)
     nil
     ("Search in Text..." :search-text)
     ("Search Files..." :search-files))
    ("View"
     ("Split Panes" :split-pane)
     ("Other Pane" :other-pane)
     ("Close Pane" :close-pane)
     nil
     ("Sidebar" :toggle-sidebar)
     ("Panel" :toggle-dock)
     ("List or Grid" :toggle-view-mode)
     ("Hidden Files" :toggle-hidden)
     ("Line Numbers" :toggle-line-numbers)
     ("Word Wrap" :toggle-word-wrap)
     ("Fonts" :show-fonts)
     ("Set Fonts..." :set-fonts)
     nil
     ("History" :show-history)
     ("Favorites" :show-favorites)
     ("Messages" :show-messages)
     nil
     ("Command Palette..." :command-palette)
     ("Reset Layout" :reset-layout))
    ("Help"
     ("Keys and Commands" nil)
     ("About Yogi" :show-about)))
  "The menus of the menu bar, each its title and its items: the label of
an item and the command it runs, or NIL for a line between two groups.
An item with no command is not built yet, and says so when it is chosen.")

(defun command-item (frame label command)
  "Return the item of a menu for the command COMMAND of FRAME, as
(LABEL FUNCTION . KEYS): the function runs it for what it is for, the
window or the active pane, and KEYS are the keys that do it too, or NIL.
A command that is nil is not there yet."
  (list* label
         (if command
             (lambda ()
               (run-command command
                            (if (eq (command-context command) :frame)
                                frame
                                (frame-active frame))))
             (lambda ()
               (say frame (format nil "~A is not built yet" label))))
         (and command (command-keys command))))

(defun menu-bar-menus (frame)
  "Return the menus of the menu bar of FRAME, as a list of the title of
each and a function with no arguments that returns its items, in the form
of the context menu, with the keys of an item after its function."
  (loop :for (title . items) :in *menu-bar*
        :collect (cons title
                       (let ((items items))
                         (lambda ()
                           (loop :for item :in items
                                 :collect (if item
                                              (command-item frame
                                                            (first item)
                                                            (second item))
                                              (cons nil nil))))))))
