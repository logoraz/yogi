(defpackage :yogi/tests/view/menu
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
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
                #:make-fake-pane)
  (:import-from :yogi/view/pane
                #:pane-directory)
  (:import-from :yogi/view/menu
                #:context-targets
                #:menu-items)
  (:documentation "Tests for YOGI/VIEW/MENU, the parts that need
no display."))

(in-package :yogi/tests/view/menu)

(in-suite view-suite)


;;; Code:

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

(test menu-items
  "The menu offers to mark or unmark, and to trash except in the trash."
  (with-temp-tree (root '(("a.txt" . "a")
                          ("data" ("Trash" ("files" ("b.txt" . "b"))))))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let* ((view (make-fake-pane :location root))
             (browser (pane-directory view))
             (entry (find "a.txt" (directory-entries browser)
                          :key #'entry-name :test #'string=)))
        (is (equal '("Open" "Mark" nil "Rename..." "Copy to..."
                     "Move to..." nil "Move to Trash" "Delete...")
                   (labels-of view entry)))
        (mark-entry browser entry)
        (is (equal "Unmark" (second (labels-of view entry)))))
      (let* ((view (make-fake-pane
                    :location (tree-path root "data/Trash/files")))
             (browser (pane-directory view))
             (entry (first (directory-entries browser))))
        (is (equal '("Open" "Mark" nil "Rename..." "Copy to..."
                     "Move to..." nil "Delete...")
                   (labels-of view entry)))))))
