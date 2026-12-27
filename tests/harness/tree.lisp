(defpackage :yogi-tests/harness/tree
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:export #:with-temp-tree
           #:tree-path)
  (:documentation "Builds a small directory tree on disk for a test, and
removes it afterwards."))

(in-package :yogi-tests/harness/tree)


;;; Code:

(defvar *tree-counter* 0
  "Counts the trees made, so each one gets a name of its own.")

(defun tree-path (root &rest names)
  "Return the name of NAMES, one inside the next, under the tree ROOT."
  (format nil "~A~{/~A~}" root names))

(defun write-text (path text)
  "Write TEXT to the file PATH, replacing what was there."
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(defun make-tree (root spec)
  "Make the directory ROOT and what SPEC says it holds. SPEC is a list
whose members are a string, for a file with no content, a (name . text)
pair, for a file with content, or (name . spec) with a list for spec,
for a directory."
  (psx:mkdir root #o755)
  (dolist (item spec)
    (let* ((name (if (consp item) (car item) item))
           (path (tree-path root name)))
      (cond ((stringp item) (write-text path ""))
            ((stringp (cdr item)) (write-text path (cdr item)))
            (t (make-tree path (cdr item)))))))

(defun remove-tree (path)
  "Remove the directory PATH and everything in it."
  (uiop:delete-directory-tree
   (uiop:ensure-directory-pathname path)
   :validate t
   :if-does-not-exist :ignore))

(defmacro with-temp-tree ((root spec) &body body)
  "Run BODY with ROOT bound to the name of a new directory that holds
what SPEC says (see MAKE-TREE), and remove it when BODY is done."
  `(let ((,root (format nil "~A/yogi-test-~D-~D"
                        (string-right-trim
                         "/" (namestring (uiop:temporary-directory)))
                        (psx:getpid)
                        (incf *tree-counter*))))
     (make-tree ,root ,spec)
     (unwind-protect (progn ,@body)
       (remove-tree ,root))))
