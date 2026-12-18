(defpackage :yogi/view/gtk/welcome-view
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:button-child
                #:connect
                #:label-xalign
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:stack-add-named
                #:widget-add-css-class
                #:widget-halign
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-valign
                #:widget-vexpand-p)
  (:import-from :yogi/core/about
                #:yogi-version)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/view/pane
                #:pane-frame)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-entry-stack)
  (:export #:make-welcome-page
           #:*welcome-actions*)
  (:documentation "The page a pane starts on when it is made to edit
text, as the first screen of VS Code is: the name of yogi and a button
for each way to begin, which is to open a file, a directory or a
project. Each button runs a command, so the keys and the palette reach
the same things."))

(in-package :yogi/view/gtk/welcome-view)


;;; Code:

(defparameter *welcome-actions*
  '(("yogi-file-symbolic" "Scratch Buffer" "C-x x s" :show-scratch)
    ("yogi-folder-symbolic" "Open File" "C-x C-f" :find-file)
    ("yogi-folder-symbolic" "Open Directory" "C-x p d" :open-directory)
    ("yogi-folder-symbolic" "Open Project" "C-x p p" :open-project))
  "What the welcome page offers, each as an icon, a title, the keys that
do it too, and the command that does it.")

(defun make-action-button (view action)
  "Return a flat button for ACTION, one of the *WELCOME-ACTIONS*, which
runs its command on the frame of the pane VIEW."
  (destructuring-bind (icon title keys command) action
    (let ((button (make-button))
          (box (make-box :orientation +orientation-horizontal+
                         :spacing 12))
          (name (make-label :str title))
          (hint (make-label :str keys)))
      (setf (label-xalign name) 0.0
            (widget-hexpand-p name) t
            (widget-margin-start box) 8
            (widget-margin-end box) 8)
      (widget-add-css-class hint "dim-label")
      (widget-add-css-class button "flat")
      (box-append box (make-image :icon-name icon))
      (box-append box name)
      (box-append box hint)
      (setf (button-child button) box)
      (connect button "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (run-command command (pane-frame view))))
      button)))

(defun make-welcome-page (view buffer name)
  "Make the page of the welcome BUFFER for the pane VIEW, add it to the
stack of VIEW as NAME, and return the first button, which is what takes
the focus."
  (declare (ignore buffer))
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 8))
        (title (make-label :str "Yogi"))
        (subtitle (make-label :str "A file manager in Common Lisp"))
        (version (make-label
                  :str (format nil "Version ~A" (yogi-version))))
        (first-button nil))
    (setf (widget-halign page) +align-center+
          (widget-valign page) +align-center+
          (widget-hexpand-p page) t
          (widget-vexpand-p page) t
          (widget-margin-bottom version) 16)
    (widget-add-css-class title "title-1")
    (widget-add-css-class subtitle "dim-label")
    (widget-add-css-class version "dim-label")
    (widget-add-css-class version "caption")
    (box-append page title)
    (box-append page subtitle)
    (box-append page version)
    (dolist (action *welcome-actions*)
      (let ((button (make-action-button view action)))
        (unless first-button
          (setf first-button button))
        (box-append page button)))
    (stack-add-named (browser-view-entry-stack view) page name)
    first-button))
