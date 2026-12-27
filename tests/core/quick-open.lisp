(defpackage :yogi-tests/core/quick-open
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/quick-open
                #:*project-file-limit*
                #:*recent-limit*
                #:candidate-path
                #:candidate-text
                #:create-first-p
                #:display-path
                #:existing-file-path
                #:list-project-files
                #:new-file-path
                #:note-recent-file
                #:quick-open-candidates
                #:quick-open-matches
                #:recent-files)
  (:documentation "Tests for YOGI/CORE/QUICK-OPEN."))

(in-package :yogi-tests/core/quick-open)

;;; Code:

(in-suite core-suite)

(defparameter *spec*
  '(("main.lisp" . "x")
    ("notes.txt" . "y")
    (".hidden" . "z")
    (".git" . (("config" . "c")))
    ("code" . (("view.lisp" . "v")
               ("deep" . (("window.lisp" . "w")))))
    ("node_modules" . (("lib.js" . "j"))))
  "A small project to list.")

(defmacro with-recent ((&rest paths) &body body)
  "Run BODY with the files opened last being PATHS, newest first, and
put back what was there."
  `(let ((saved (setting :recent-files)))
     (setf (setting :recent-files) (list ,@paths))
     (unwind-protect (progn ,@body)
       (setf (setting :recent-files) saved))))

(defun texts (candidates)
  "Return the texts shown for CANDIDATES."
  (mapcar #'candidate-text candidates))

(test project-files-leave-out-hidden-and-skipped
  "Hidden files and the directories that are skipped are not listed."
  (with-temp-tree (root *spec*)
    (is (equal '("main.lisp" "notes.txt" "code/view.lisp"
                 "code/deep/window.lisp")
               (mapcar (lambda (path) (display-path path root))
                       (list-project-files root))))))

(test project-listing-has-a-limit
  "The listing stops at the limit."
  (with-temp-tree (root *spec*)
    (let ((*project-file-limit* 2))
      (is (= 2 (length (list-project-files root)))))))

(test recent-files-are-kept-newest-first-once
  "A file opened again goes first, and the list has a limit."
  (with-recent ()
    (note-recent-file "/a")
    (note-recent-file "/b")
    (note-recent-file "/a")
    (is (equal '("/a" "/b") (recent-files)))
    (let ((*recent-limit* 2))
      (note-recent-file "/c"))
    (is (equal '("/c" "/a") (recent-files)))))

(test display-path-is-short
  "A path is shown from the root, or from the home directory."
  (is (string= "code/view.lisp" (display-path "/p/code/view.lisp" "/p")))
  (is (string= "/etc/hosts" (display-path "/etc/hosts" "/p"))))

(test no-query-lists-recent-files-first
  "With nothing typed, the files opened last come first, then the rest."
  (with-temp-tree (root *spec*)
    (with-recent ((tree-path root "notes.txt"))
      (is (equal '("notes.txt" "main.lisp" "code/view.lisp"
                   "code/deep/window.lisp")
                 (texts (quick-open-matches
                         "" (quick-open-candidates
                             root (list-project-files root)))))))))

(test query-matches-fuzzily-and-prefers-names
  "A query finds files whose letters it has in order, and a match in the
name is better than one in the directories."
  (with-temp-tree (root *spec*)
    (with-recent ()
      (let ((found (quick-open-matches
                    "win" (quick-open-candidates
                           root (list-project-files root)))))
        (is (equal '("code/deep/window.lisp") (texts found)))
        (is (equal '(10 11 12)
                   (yogi/core/quick-open:candidate-places (first found)))))
      (is (equal '("code/view.lisp")
                 (texts (quick-open-matches
                         "vw" (quick-open-candidates
                               root (list-project-files root)))))))))

(test recent-file-wins-a-tie
  "A file opened last comes before one that matches as well."
  (with-temp-tree (root '(("a.txt" . "") ("b" . (("a.txt" . "")))))
    (with-recent ((tree-path root "b" "a.txt"))
      (let ((found (quick-open-matches
                    "a.txt" (quick-open-candidates
                             root (list-project-files root)))))
        (is (string= (tree-path root "b" "a.txt")
                     (candidate-path (first found))))))))

(test recent-file-outside-the-project-is-listed
  "A file opened last that is not under the root is offered too."
  (with-temp-tree (root *spec*)
    (with-recent ("/etc/hosts")
      (is (string= "/etc/hosts"
                   (candidate-text
                    (first (quick-open-matches
                            "" (quick-open-candidates
                                root (list-project-files root))))))))))

(test new-file-path-is-for-a-file-that-can-be-made
  "A new name is a path from the root, in a directory that is there."
  (with-temp-tree (root *spec*)
    (is (string= (tree-path root "fresh.txt")
                 (new-file-path root "fresh.txt")))
    (is (string= (tree-path root "code" "new.lisp")
                 (new-file-path root " code/new.lisp ")))
    (is (string= "/tmp/locutus-new.txt"
                 (new-file-path root "/tmp/locutus-new.txt")))
    (is (null (new-file-path root "")))
    (is (null (new-file-path root "code/")))
    (is (null (new-file-path root "main.lisp")))
    (is (null (new-file-path root "code")))
    (is (null (new-file-path root "nowhere/new.lisp")))))

(test create-goes-first-for-a-new-file-name
  "A name with an extension that no file has is made before the
matches, and any other query is not."
  (with-temp-tree (root *spec*)
    (with-recent ()
      (let ((candidates (quick-open-candidates
                         root (list-project-files root))))
        (is (create-first-p "test.lisp" candidates))
        (is (create-first-p "code/new.lisp" candidates))
        (is (not (create-first-p "tes" candidates)))
        (is (not (create-first-p "view.lisp" candidates)))
        (is (not (create-first-p "code/view.lisp" candidates)))
        (is (not (create-first-p ".lisp" candidates)))
        (is (not (create-first-p "test." candidates)))))))

(test existing-file-path-is-for-a-file-that-is-there
  "A name is a file when it is one, and not a directory or nothing."
  (with-temp-tree (root *spec*)
    (is (string= (tree-path root "code" "view.lisp")
                 (existing-file-path root "code/view.lisp")))
    (is (null (existing-file-path root "code")))
    (is (null (existing-file-path root "nothing.txt")))
    (is (null (existing-file-path root "")))))
