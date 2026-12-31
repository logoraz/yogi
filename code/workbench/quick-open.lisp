(defpackage :yogi/workbench/quick-open
  (:use :cl)
  (:import-from :yogi/core/basket
                #:project-root)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:text-buffer-path)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/quick-open
                #:list-project-files
                #:note-recent-file
                #:quick-open-candidates)
  (:import-from :yogi/workbench/basket
                #:scribe-of)
  (:import-from :yogi/workbench/buffer
                #:open-text-file)
  (:import-from :yogi/workbench/pane
                #:*file-opened-functions*
                #:pane-buffer
                #:pane-directory
                #:pane-frame)
  (:import-from :yogi/workbench/frame
                #:frame-active)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket-root)
  (:export #:open-quick-open
           #:quick-open-root
           #:quick-open-list
           #:quick-open-choose)
  (:documentation "Quick Open: C-x C-f lists, under the minibuffer, the
files opened last and, as a name is typed, the files of the project that
it matches, and Return opens the one that is chosen, as a text. A row
makes a new file of what is typed, from the project root, which is saved
when its text is: it is the first row when what is typed looks like a
new file name, else the last, and C-Return makes the file whatever the
list shows. A > in
front of what is typed makes it the list of commands, as everywhere in the
minibuffer. What is typed as a path, with a /, a ~, ./ or ../ at its
start, lists the entries of that directory instead, folders first, hidden
ones once a dot is typed. Tab completes the path, as far as the names agree
or into the folder that is chosen, and Return goes into a folder or opens a
file, in the project or out of it. What a toolkit does is the generic
OPEN-QUICK-OPEN."))

(in-package :yogi/workbench/quick-open)

;;; Code:

(defgeneric open-quick-open (view)
  (:documentation "Have the minibuffer of VIEW take what is typed, empty,
and list the candidates of QUICK-OPEN-LIST under it, as they match what
is typed."))

(defun quick-open-root (view)
  "Return the directory that Quick Open looks in for VIEW: the root of
the project of its window, else the project the file it shows is in, else
the directory of the pane."
  (let* ((frame (pane-frame view))
         (basket (and frame (scribe-of frame)))
         (root (and basket (scribe-basket-root basket)))
         (buffer (pane-buffer view))
         (path (if (eq (buffer-kind buffer) :text)
                   (text-buffer-path buffer)
                   (directory-location (pane-directory view)))))
    (or root
        (and path (project-root path))
        (directory-location (pane-directory view)))))

(defun quick-open-list (view)
  "Return the candidates of Quick Open for VIEW, the files opened last
first, and then the files under its root."
  (let ((root (quick-open-root view)))
    (quick-open-candidates root (list-project-files root))))

(defun quick-open-choose (view path)
  "Open the file at PATH, that was chosen in the list of Quick Open, as a
text in VIEW. Return true when it was opened."
  (open-text-file view path))

(define-command :quick-open (frame)
  "Open a file by typing a part of its name: the files opened last and
the files of the project are listed under the minibuffer."
  (open-quick-open (frame-active frame))
  t)

(bind-key :frame "C-x C-f" :quick-open)

(defun note-opened (path)
  "Note that the file at PATH was opened, for the list of Quick Open."
  (note-recent-file path))

(pushnew 'note-opened *file-opened-functions*)
