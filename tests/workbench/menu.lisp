(defpackage :yogi/tests/workbench/menu
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keys)
  (:import-from :yogi/workbench/menu
                #:*menu-bar*
                #:command-item
                #:context-targets
                #:menu-bar-menus
                #:menu-items
                #:background-items)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:make-directory-buffer
                #:mark-entry)
  (:import-from :yogi/core/files
                #:entry-name)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane-said
                #:make-fake-pane)
  (:import-from :yogi/workbench/window
                #:pane-directory
                #:pane-prompt)
  (:import-from :yogi/workbench/dired
                #:ask-empty-trash)
  (:documentation "Tests for YOGI/WORKBENCH/MENU, the parts that need no
display, and for its menu bar."))

(in-package :yogi/tests/workbench/menu)


(in-suite workbench-suite)

(test the-menu-bar-has-four-menus
  "The menus are File, Edit, View and Help."
  (is (equal '("File" "Edit" "View" "Help")
             (mapcar #'car *menu-bar*)))
  (is (equal '("File" "Edit" "View" "Help")
             (mapcar #'car (menu-bar-menus nil)))))

(test every-item-is-a-line-or-a-label-and-a-command
  "An item is NIL for a line, or a label and the command it runs, which is
NIL for what is not built yet."
  (dolist (menu *menu-bar*)
    (dolist (item (rest menu))
      (when item
        (is (stringp (first item)))
        (is (typep (second item) '(or null keyword)))))))

(test the-commands-of-the-menus-are-there
  "A command that a menu runs exists, as far as this system has it. The
window defines a few more."
  (let ((missing '()))
    (dolist (menu *menu-bar*)
      (dolist (item (rest menu))
        (when (and item (second item)
                   (not (command-context (second item))))
          (push (second item) missing))))
    (is (subsetp missing '(:toggle-sidebar :show-history :show-favorites
                           :command-palette :show-about)))))

(test an-item-has-the-keys-of-its-command
  "The item of a command carries the keys that do the same, and a function
to call."
  (let ((item (command-item nil "Save" :save-buffer)))
    (is (string= "Save" (first item)))
    (is (functionp (second item)))
    (is (equal (command-keys :save-buffer) (cddr item)))
    (is (stringp (cddr item))))
  (let ((item (command-item nil "Keys" nil)))
    (is (null (cddr item)))))

(test the-items-of-a-menu-are-made-when-it-opens
  "A menu gives its items when asked, a line as (NIL . NIL)."
  (let* ((file (assoc "File" (menu-bar-menus nil) :test #'string=))
         (items (funcall (cdr file))))
    (is (equal "Open File..." (car (first items))))
    (is (find-if (lambda (item) (and (null (car item)) (null (cdr item))))
                 items))))


;;; Menu

(defun labels-of (view entry)
  "Return the labels of the context menu of ENTRY in VIEW, a line as NIL."
  (mapcar #'car (menu-items view entry)))

(test context-targets
  "A marked entry stands for all that are marked, an unmarked one for
itself."
  (with-temp-tree (root '(("a.txt" . "a") ("b.txt" . "b") ("c.txt" . "c")))
    (let* ((browser (make-directory-buffer :location root))
           (entries (directory-entries browser)))
      (mark-entry browser (first entries))
      (mark-entry browser (second entries))
      (is (equal '("a.txt" "b.txt")
                 (mapcar #'entry-name
                         (context-targets browser (second entries)))))
      (is (equal '("c.txt")
                 (mapcar #'entry-name
                         (context-targets browser (third entries))))))))

(test background-items
  "The empty part of the listing offers a new file or directory, and in the
trash, after a line, to empty it."
  (with-temp-tree (root '(("a.txt" . "a")
                          ("data" ("Trash" ("files" ("b.txt" . "b"))))))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((view (make-fake-pane :location root)))
        (is (equal '("New File..." "New Folder...")
                   (mapcar #'car (background-items view)))))
      (let ((view (make-fake-pane
                   :location (tree-path root "data/Trash/files"))))
        (is (equal '("New File..." "New Folder..." nil "Empty Trash...")
                   (mapcar #'car (background-items view))))))))

(test emptying-the-trash-asks-first
  "An empty trash is said to be empty, and one with files in it asks
before it deletes them."
  (with-temp-tree (root '(("data" ("Trash" ("files") ("info")))))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((view (make-fake-pane
                   :location (tree-path root "data/Trash/files"))))
        (ask-empty-trash view)
        (is (string= "The trash is empty" (first (fake-pane-said view))))
        (is (null (pane-prompt view))))))
  (with-temp-tree (root '(("data" ("Trash" ("files" ("b.txt" . "b"))
                                   ("info")))))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((view (make-fake-pane
                   :location (tree-path root "data/Trash/files"))))
        (ask-empty-trash view)
        (is (not (null (pane-prompt view))))
        (is (probe-file (tree-path root "data/Trash/files/b.txt")))))))

(test menu-items
  "The menu has what the empty part has, a line, then what is done to the
entry: mark or unmark, and trash except in the trash."
  (with-temp-tree (root '(("a.txt" . "a")
                          ("data" ("Trash" ("files" ("b.txt" . "b"))))))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let* ((view (make-fake-pane :location root))
             (browser (pane-directory view))
             (entry (find "a.txt" (directory-entries browser)
                          :key #'entry-name :test #'string=)))
        (is (equal '("New File..." "New Folder..." nil
                     "Open" "Mark" nil "Rename..." "Copy to..."
                     "Move to..." nil "Move to Trash" "Delete...")
                   (labels-of view entry)))
        (mark-entry browser entry)
        (is (equal "Unmark" (fifth (labels-of view entry)))))
      (let* ((view (make-fake-pane
                    :location (tree-path root "data/Trash/files")))
             (browser (pane-directory view))
             (entry (first (directory-entries browser))))
        (is (equal '("New File..." "New Folder..." nil "Empty Trash..." nil
                     "Open" "Mark" nil "Rename..." "Copy to..."
                     "Move to..." nil "Delete...")
                   (labels-of view entry)))))))
