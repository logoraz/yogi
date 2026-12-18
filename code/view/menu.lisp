(defpackage :yogi/view/menu
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-show-hidden-p
                #:entry-marked-p
                #:mark-entry
                #:marked-entries
                #:unmark-entry)
  (:import-from :yogi/core/files
                #:in-trash-p)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/core/process
                #:doas-active-p)
  (:import-from :yogi/view/pane
                #:act-open
                #:pane-directory
                #:pane-mode
                #:refresh-marks
                #:show-status
                #:toggle-hidden-listing
                #:toggle-view-mode)
  (:import-from :yogi/view/frame
                #:frame-active
                #:frame-reset
                #:say)
  (:import-from :yogi/view/dired
                #:ask-delete
                #:ask-rename
                #:ask-transfer
                #:ask-trash
                #:toggle-doas)
  (:export #:context-targets
           #:menu-items
           #:rail-user-items
           #:rail-settings-items
           #:settings-items
           #:*welcome-actions*)
  (:documentation "What the menus offer and what the welcome page offers,
as lists of a label and a function, whatever draws them. The menu over a
row has what can be done to the file, the ones that the keys of the
window do, on the marked files when the one clicked is marked, else on
the one clicked alone. The menus of the rail and the settings menu have
the user, doas, the config, the layout and the sidebar."))

(in-package :yogi/view/menu)


;;; Code:

(define-setting :sidebar-visible t
  :type 'boolean
  :documentation "True when the sidebar is shown.")

(define-setting :sidebar-width 220
  :type '(integer 100 1000)
  :documentation "The width, in pixels, of the sidebar when it is shown.")

(defparameter *welcome-actions*
  '(("yogi-file-symbolic" "Scratch Buffer" "C-x x s" :show-scratch)
    ("yogi-folder-symbolic" "Open File" "C-x C-f" :find-file)
    ("yogi-folder-symbolic" "Open Directory" "C-x p d" :open-directory)
    ("yogi-folder-symbolic" "Open Project" "C-x p p" :open-project))
  "What the welcome page offers, each as an icon, a title, the keys that
do it too, and the command that does it.")

(defun context-targets (browser entry)
  "Return the entries that the context menu of ENTRY is for: all the
marked ones when ENTRY is one of them, else ENTRY alone."
  (if (entry-marked-p browser entry)
      (marked-entries browser)
      (list entry)))

(defun menu-items (view entry)
  "Return what the context menu of ENTRY in VIEW offers, as a list of
(LABEL . FUNCTION), a function with no arguments, in order. A label of
NIL is a line between two groups."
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
       (list (cons "Open"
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
                   (toggle-hidden-listing view))))
     (when toggle
       (list (cons (if (setting :sidebar-visible)
                       "Hide sidebar"
                       "Show sidebar")
                   toggle)
             (cons nil nil)
             (cons "Reset layout" reset))))))
