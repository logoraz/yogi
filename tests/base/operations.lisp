(defpackage :yogi/tests/base/operations
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/operations
                #:eject-command
                #:in-trash-p
                #:perform
                #:trash-directory)
  (:documentation "Tests for YOGI/BASE/OPERATIONS."))

(in-package :yogi/tests/base/operations)

(in-suite base-suite)


;;; Code:

(defparameter *spec*
  '(("src" ("a.txt" . "alpha") ("b.txt" . "beta")
     ("dir" ("deep.txt" . "deep")))
    ("dst" ("b.txt" . "old"))
    ("data"))
  "A directory of things to work on, one to put them in that already holds
a b.txt, and one for the trash.")

(defun text (path)
  "Return the text of the file PATH."
  (with-open-file (in path)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun exists-p (path)
  "True when something is at PATH."
  (and (probe-file path) t))

(test copy
  "Copying keeps the source, takes directories whole and writes over
nothing."
  (with-temp-tree (root *spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (b (tree-path root "src" "b.txt"))
          (dir (tree-path root "src" "dir"))
          (dst (tree-path root "dst")))
      (multiple-value-bind (done failed) (perform :copy (list a b dir) dst)
        (is (equal (list a dir) done))
        (is (equal (list (cons b "Already exists in the destination"))
                   failed)))
      (is (exists-p a))
      (is (string= "alpha" (text (tree-path dst "a.txt"))))
      (is (string= "old" (text (tree-path dst "b.txt"))))
      (is (string= "deep" (text (tree-path dst "dir" "deep.txt")))))))

(test rename
  "Renaming gives a file a new name and writes over nothing."
  (with-temp-tree (root *spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (b (tree-path root "src" "b.txt"))
          (c (tree-path root "src" "c.txt")))
      (multiple-value-bind (done failed) (perform :rename (list a) c)
        (is (equal (list a) done))
        (is (null failed)))
      (is (not (exists-p a)))
      (is (string= "alpha" (text c)))
      (multiple-value-bind (done failed) (perform :rename (list c) b)
        (is (null done))
        (is (equal (list (cons c "Already exists in the destination"))
                   failed)))
      (is (string= "beta" (text b))))))

(test move
  "Moving takes the source away."
  (with-temp-tree (root *spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (dir (tree-path root "src" "dir"))
          (dst (tree-path root "dst")))
      (multiple-value-bind (done failed) (perform :move (list a dir) dst)
        (is (equal (list a dir) done))
        (is (null failed)))
      (is (not (exists-p a)))
      (is (not (exists-p dir)))
      (is (string= "alpha" (text (tree-path dst "a.txt"))))
      (is (string= "deep" (text (tree-path dst "dir" "deep.txt")))))))

(test transfer-problems
  "A missing file and a directory into itself are reported, not done."
  (with-temp-tree (root *spec*)
    (let ((src (tree-path root "src"))
          (dir (tree-path root "src" "dir"))
          (missing (tree-path root "src" "missing")))
      (multiple-value-bind (done failed)
          (perform :copy (list missing src) dir)
        (is (null done))
        (is (equal (list (cons missing "No such file or directory")
                         (cons src "Cannot be put inside itself"))
                   failed)))
      (is (not (exists-p (tree-path dir "src")))))))

(test unknown-operation
  "An operation nobody defined fails for each file and does nothing."
  (with-temp-tree (root *spec*)
    (let ((a (tree-path root "src" "a.txt")))
      (multiple-value-bind (done failed)
          (perform :frobnicate (list a) (tree-path root "dst"))
        (is (null done))
        (is (equal (list a) (mapcar #'car failed)))))))

(test trash
  "A file in the trash is kept with a note of where it came from, under a
new name if that one is taken."
  (with-temp-tree (root *spec*)
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((a (tree-path root "src" "a.txt"))
            (b (tree-path root "src" "b.txt"))
            (other (tree-path root "dst" "b.txt"))
            (dir (tree-path root "src" "dir"))
            (trash (trash-directory)))
        (is (string= (tree-path root "data" "Trash") trash))
        (multiple-value-bind (done failed)
            (perform :trash (list a b other dir (tree-path root "nope")))
          (is (equal (list a b other dir) done))
          (is (equal (list (tree-path root "nope")) (mapcar #'car failed))))
        (is (not (exists-p a)))
        (is (string= "alpha" (text (tree-path trash "files" "a.txt"))))
        (is (string= "beta" (text (tree-path trash "files" "b.txt"))))
        (is (string= "old" (text (tree-path trash "files" "b.txt 2"))))
        (is (string= "deep"
                     (text (tree-path trash "files" "dir" "deep.txt"))))
        (let ((note (text (tree-path trash "info" "a.txt.trashinfo"))))
          (is (eql 0 (search "[Trash Info]" note)))
          (is (search (format nil "Path=~A~%" a) note))
          (is (search "DeletionDate=20" note)))))))

(test delete
  "Delete takes files and directories for good, and from the trash the
note too."
  (with-temp-tree (root *spec*)
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((a (tree-path root "src" "a.txt"))
            (dir (tree-path root "src" "dir"))
            (nope (tree-path root "nope"))
            (trash (trash-directory)))
        (multiple-value-bind (done failed) (perform :delete (list dir nope))
          (is (equal (list dir) done))
          (is (equal (list nope) (mapcar #'car failed))))
        (is (not (exists-p dir)))
        (is (exists-p a))
        (perform :trash (list a))
        (is (exists-p (tree-path trash "info" "a.txt.trashinfo")))
        (is (equal (list (tree-path trash "files" "a.txt"))
                   (perform :delete
                            (list (tree-path trash "files" "a.txt")))))
        (is (not (exists-p (tree-path trash "files" "a.txt"))))
        (is (not (exists-p (tree-path trash "info" "a.txt.trashinfo"))))))))

(test eject-command
  "Ejecting a drive is udiskie unmounting its mount point."
  (is (equal '("udiskie-umount" "/run/media/locutus/My Disk")
             (eject-command "/run/media/locutus/My Disk"))))

(test in-trash
  "The trash is told from other places, and from its look-alikes."
  (with-environment ("XDG_DATA_HOME" "/x/data")
    (is (in-trash-p "/x/data/Trash/files"))
    (is (in-trash-p "/x/data/Trash/files/dir/deep"))
    (is (not (in-trash-p "/x/data/Trash/info")))
    (is (not (in-trash-p "/x/data/Trash/files2")))))

(test trash-note-encoding
  "The note writes odd characters in the path as %XX."
  (with-temp-tree (root '(("data") ("a b" . "x")))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (perform :trash (list (tree-path root "a b")))
      (let ((note (text (tree-path (trash-directory)
                                   "info" "a b.trashinfo"))))
        (is (search (format nil "Path=~A/a%20b~%" root) note))))))
