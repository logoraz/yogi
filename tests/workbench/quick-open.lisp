(defpackage :yogi/tests/workbench/quick-open
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:make-text-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keys)
  (:import-from :yogi/core/quick-open
                #:candidate-path
                #:candidate-recent-p)
  (:import-from :yogi/workbench/quick-open
                #:note-opened
                #:quick-open-list
                #:quick-open-root)
  (:import-from :yogi/workbench/window
                #:*file-opened-functions*
                #:pane-buffer)
  (:documentation "Tests for YOGI/WORKBENCH/QUICK-OPEN."))

(in-package :yogi/tests/workbench/quick-open)

;;; Code:

(in-suite workbench-suite)

(defparameter *spec*
  '(("proj" . ((".git" . (("config" . "")))
               ("a.lisp" . "")
               ("src" . (("b.lisp" . "")))))
    ("loose" . (("c.txt" . ""))))
  "A project, and a directory that is not one.")

(defun pane-on (path)
  "Return a pane that shows the text at PATH, in its directory."
  (let* ((directory (make-directory-buffer
                     :location (subseq path 0 (position #\/ path
                                                        :from-end t))))
         (view (make-instance 'fake-pane :directory directory
                                         :buffer directory)))
    (setf (pane-buffer view) (make-text-buffer path))
    view))

(test root-is-the-project-of-the-file
  "A file in a project looks in the project, from any directory of it."
  (with-temp-tree (root *spec*)
    (is (string= (tree-path root "proj")
                 (quick-open-root
                  (pane-on (tree-path root "proj" "src" "b.lisp")))))))

(test list-has-the-project-files
  "The list is the files of the project, none of them recent at first."
  (with-temp-tree (root *spec*)
    (let ((saved (setting :recent-files)))
      (setf (setting :recent-files) '())
      (unwind-protect
           (let ((list (quick-open-list
                        (pane-on (tree-path root "proj" "a.lisp")))))
             (is (equal (list (tree-path root "proj" "a.lisp")
                              (tree-path root "proj" "src" "b.lisp"))
                        (mapcar #'candidate-path list)))
             (is (notany #'candidate-recent-p list)))
        (setf (setting :recent-files) saved)))))

(test opened-files-become-recent
  "The hook of opened files puts a file on the list of recent ones."
  (is (member 'note-opened *file-opened-functions*))
  (let ((saved (setting :recent-files)))
    (unwind-protect
         (progn (note-opened "/tmp/locutus.txt")
                (is (equal "/tmp/locutus.txt"
                           (first (setting :recent-files)))))
      (setf (setting :recent-files) saved))))

(test keys-are-bound-to-the-commands
  "C-x C-f is Quick Open and C-x C-d asks for a path."
  (is (search "C-x C-f" (command-keys :quick-open)))
  (is (search "C-x C-d" (command-keys :open-path)))
  (is (eq :frame (command-context :quick-open))))
