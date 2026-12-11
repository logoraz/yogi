(defpackage :yogi/tests/base/files
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/files
                #:complete-path
                #:entry-directory-p
                #:entry-hidden-p
                #:entry-kind
                #:entry-link-p
                #:entry-name
                #:entry-path
                #:entry-size
                #:list-directory
                #:unreadable-directory
                #:unreadable-directory-path)
  (:documentation "Tests for YOGI/BASE/FILES."))

(in-package :yogi/tests/base/files)

(in-suite base-suite)


;;; Code:

(defparameter *spec*
  '("b.txt" ("A.txt" . "four") ".hidden" ("zdir" "inner.txt")
    ("Adir") "c.txt")
  "A directory with two directories, three files and a hidden file.")

(defun names (entries)
  "Return the names of ENTRIES."
  (mapcar #'entry-name entries))

(test list-directory-order
  "Directories come first, then names without regard to case."
  (with-temp-tree (root *spec*)
    (is (equal '("Adir" "zdir" "A.txt" "b.txt" "c.txt")
               (names (list-directory root))))))

(test list-directory-hidden
  "Names that start with a dot show only on request."
  (with-temp-tree (root *spec*)
    (is (not (member ".hidden" (names (list-directory root))
                     :test #'string=)))
    (let ((all (list-directory root :show-hidden t)))
      (is (member ".hidden" (names all) :test #'string=))
      (is (entry-hidden-p (find ".hidden" all :key #'entry-name
                                              :test #'string=))))))

(test entry-fields
  "An entry knows its path, kind and size."
  (with-temp-tree (root *spec*)
    (let ((file (find "A.txt" (list-directory root) :key #'entry-name
                                                    :test #'string=))
          (dir (find "zdir" (list-directory root) :key #'entry-name
                                                  :test #'string=)))
      (is (string= (tree-path root "A.txt") (entry-path file)))
      (is (eq :file (entry-kind file)))
      (is (= 4 (entry-size file)))
      (is (not (entry-link-p file)))
      (is (entry-directory-p dir)))))

(test links
  "A link to a directory is a directory; a broken link is :other."
  (with-temp-tree (root *spec*)
    (sb-posix:symlink (tree-path root "zdir") (tree-path root "to-zdir"))
    (sb-posix:symlink (tree-path root "nowhere") (tree-path root "broken"))
    (let* ((entries (list-directory root))
           (link (find "to-zdir" entries :key #'entry-name
                                         :test #'string=))
           (broken (find "broken" entries :key #'entry-name
                                          :test #'string=)))
      (is (entry-directory-p link))
      (is (entry-link-p link))
      (is (eq :other (entry-kind broken))))))

(test unreadable
  "A missing directory, or a file, signals UNREADABLE-DIRECTORY."
  (with-temp-tree (root *spec*)
    (let ((missing (tree-path root "missing")))
      (signals unreadable-directory (list-directory missing))
      (handler-case (list-directory missing)
        (unreadable-directory (condition)
          (is (string= missing (unreadable-directory-path condition))))))
    (signals unreadable-directory
      (list-directory (tree-path root "b.txt")))))

(defparameter *completion-spec*
  '("alfile" ("alpha") ("alpine") ("beta" ("gamma")) (".hid"))
  "Three directories and a file, one directory in one of them, and a
hidden directory.")

(test complete-path
  "Tab grows the text to what the matching directories share."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (text matches) (complete-path "al" root)
      (is (string= "alp" text))
      (is (equal '("alpha" "alpine") matches)))
    (is (string= "beta/" (complete-path "b" root)))
    (is (string= "beta/gamma/" (complete-path "beta/" root)))
    (is (string= "beta/gamma/" (complete-path "beta/g" root)))))

(test complete-path-no-change
  "Nothing is added when nothing matches, or when files only match."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (text matches) (complete-path "x" root)
      (is (string= "x" text))
      (is (null matches)))
    (is (string= "alfile" (complete-path "alfile" root)))
    (is (string= "" (complete-path "" root)))
    (is (string= "/no/such/dir/x" (complete-path "/no/such/dir/x" root)))))

(test complete-path-absolute-and-hidden
  "An absolute text ignores the base, and dot names need a dot."
  (with-temp-tree (root *completion-spec*)
    (is (string= (format nil "~A/beta/" root)
                 (complete-path (format nil "~A/be" root) "/")))
    (is (string= ".hid/" (complete-path "." root)))
    (is (not (search ".hid" (complete-path "" root))))))
