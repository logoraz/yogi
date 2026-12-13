(defpackage :yogi/tests/base/project
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/project
                #:*root-markers*
                #:path-under-p
                #:project-name
                #:project-root
                #:tree-row-depth
                #:tree-row-directory-p
                #:tree-row-expanded-p
                #:tree-row-name
                #:tree-rows)
  (:documentation "Tests for YOGI/BASE/PROJECT."))

(in-package :yogi/tests/base/project)

(in-suite base-suite)


;;; Code:

(defparameter *tree*
  '(("app" . ((".git" . ("HEAD"))
                ("src" . ("main.lisp" "util.lisp"))
                "README"))
    ("lib" . ("lib.asd" ("code" . ("lib.lisp"))))
    ("plain" . ("note.txt")))
  "Two projects and a directory that is none.")

(test project-root-from-a-file
  "The root is the nearest directory that has a marker."
  (with-temp-tree (root *tree*)
    (is (string= (tree-path root "app")
                 (project-root (tree-path root "app" "src" "main.lisp"))))
    (is (string= (tree-path root "lib")
                 (project-root (tree-path root "lib" "code"
                                          "lib.lisp"))))))

(test project-root-from-a-directory
  "A directory with a marker is its own root."
  (with-temp-tree (root *tree*)
    (is (string= (tree-path root "app")
                 (project-root (tree-path root "app"))))
    (is (string= (tree-path root "app")
                 (project-root (tree-path root "app" "src"))))))

(test project-root-none
  "There is no root where no marker is above. The temporary directory
may have markers of its own, so only one that is not there is looked for."
  (with-temp-tree (root *tree*)
    (let ((*root-markers* '(".no-such-marker")))
      (is (null (project-root (tree-path root "plain" "note.txt")))))))

(test project-name-is-the-last-part
  "The name of a project is the last part of its root."
  (is (string= "yogi" (project-name "/home/locutus/yogi")))
  (is (string= "yogi" (project-name "/home/locutus/yogi/")))
  (is (string= "/" (project-name "/"))))

(test path-under
  "A path is under a root when it is the root or is inside it."
  (is (path-under-p "/a/b" "/a/b"))
  (is (path-under-p "/a/b/c" "/a/b"))
  (is (path-under-p "/a/b/c" "/a/b/"))
  (is (not (path-under-p "/a/bc" "/a/b")))
  (is (not (path-under-p "/a" "/a/b"))))

(test tree-rows-shut
  "With nothing open, only what is in the root is listed, directories
first."
  (with-temp-tree (root *tree*)
    (let ((rows (tree-rows (tree-path root "app") '())))
      (is (equal '("src" "README") (mapcar #'tree-row-name rows)))
      (is (equal '(t nil) (mapcar #'tree-row-directory-p rows)))
      (is (equal '(0 0) (mapcar #'tree-row-depth rows))))))

(test tree-rows-open
  "An open directory is followed by what is in it, one level deeper."
  (with-temp-tree (root *tree*)
    (let* ((app (tree-path root "app"))
           (rows (tree-rows app (list (tree-path root "app" "src")))))
      (is (equal '("src" "main.lisp" "util.lisp" "README")
                 (mapcar #'tree-row-name rows)))
      (is (equal '(0 1 1 0) (mapcar #'tree-row-depth rows)))
      (is (tree-row-expanded-p (first rows))))))

(test tree-rows-hidden
  "Hidden entries are left out unless asked for."
  (with-temp-tree (root *tree*)
    (let ((app (tree-path root "app")))
      (is (not (member ".git" (tree-rows app '())
                       :key #'tree-row-name :test #'string=)))
      (is (member ".git" (tree-rows app '() :show-hidden t)
                  :key #'tree-row-name :test #'string=)))))
