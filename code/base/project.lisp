(defpackage :yogi/base/project
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/paths
                #:join-path
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/base/files
                #:entry-directory-p
                #:entry-name
                #:entry-path
                #:list-directory
                #:unreadable-directory)
  (:export #:*root-markers*
           #:directory-p
           #:project-root
           #:project-name
           #:path-under-p
           #:tree-row
           #:tree-row-path
           #:tree-row-name
           #:tree-row-depth
           #:tree-row-directory-p
           #:tree-row-expanded-p
           #:tree-rows)
  (:documentation "What a project is, as far as the editor goes: the
directory that holds a marker of one, a .git directory or an ASDF system
file, say, found by looking at the directory of a file and then at those
above it. TREE-ROWS lays out the files under a root, as a tree whose
directories open and shut, as a list of rows that a view draws."))

(in-package :yogi/base/project)


;;; Code:

(defparameter *root-markers*
  '(".git" ".hg" "*.asd" "guix.scm" "Cargo.toml" "package.json"
    "pyproject.toml" "Makefile")
  "What marks a directory as the root of a project: names of files in
it, a name with a * standing for any run of characters. The first marker
that is found for a directory, going up, makes it the root.")

(defun marker-found-p (directory marker)
  "True when DIRECTORY holds something called MARKER, which may be a
pattern with a * in it."
  (if (find #\* marker)
      (let ((suffix (subseq marker (1+ (position #\* marker)))))
        (handler-case
            (some (lambda (entry)
                    (let ((name (entry-name entry)))
                      (and (>= (length name) (length suffix))
                           (string= suffix name
                                    :start2 (- (length name)
                                               (length suffix))))))
                  (list-directory directory :show-hidden t))
          (unreadable-directory () nil)))
      (and (probe-file (sb-ext:parse-native-namestring
                        (join-path directory marker)))
           t)))

(defun directory-p (path)
  "True when PATH names a directory, or a link to one."
  (let ((stat (ignore-errors (psx:stat path))))
    (and stat (psx:s-isdir (psx:stat-mode stat)) t)))

(defun project-root (path)
  "Return the root of the project that PATH, a file or a directory, is
in: the nearest directory, PATH included when it is one, that holds one
of the *ROOT-MARKERS*. Return NIL when there is none."
  (loop :for directory := (let ((path (normalize-path path)))
                            (if (directory-p path)
                                path
                                (parent-directory path)))
          :then (parent-directory directory)
        :while (and directory (string/= directory "/"))
        :when (some (lambda (marker) (marker-found-p directory marker))
                    *root-markers*)
          :return directory))

(defun project-name (root)
  "Return the name to show for the project at ROOT: its last part."
  (let* ((trimmed (string-right-trim "/" root))
         (slash (position #\/ trimmed :from-end t)))
    (cond ((zerop (length trimmed)) "/")
          (slash (subseq trimmed (1+ slash)))
          (t trimmed))))

(defun path-under-p (path root)
  "True when PATH is ROOT or is somewhere inside it."
  (let ((root (string-right-trim "/" root)))
    (or (string= path root)
        (and (> (length path) (length root))
             (string= root path :end2 (length root))
             (char= #\/ (char path (length root)))))))


;;; Tree

(defstruct (tree-row (:copier nil))
  "One line of a tree: the PATH it stands for, its NAME, how deep it is,
DEPTH, with the files of the root at 0, whether it is a directory, and
whether that directory is open."
  (path "" :type string :read-only t)
  (name "" :type string :read-only t)
  (depth 0 :type (integer 0) :read-only t)
  (directory-p nil :read-only t)
  (expanded-p nil :read-only t))

(defun tree-rows (root expanded &key show-hidden)
  "Return the rows of the tree under ROOT, in the order they are drawn:
what is in a directory comes right after it, one level deeper, when its
path is a member of EXPANDED, a list of paths, ROOT's own entries always
being shown. A directory that cannot be read has nothing under it."
  (let ((rows '()))
    (labels ((walk (directory depth)
               (dolist (entry (handler-case
                                  (list-directory directory
                                                  :show-hidden show-hidden)
                                (unreadable-directory () '())))
                 (let* ((path (entry-path entry))
                        (directory-p (entry-directory-p entry))
                        (open-p (and directory-p
                                     (member path expanded
                                             :test #'string=)
                                     t)))
                   (push (make-tree-row :path path
                                        :name (entry-name entry)
                                        :depth depth
                                        :directory-p directory-p
                                        :expanded-p open-p)
                         rows)
                   (when open-p
                     (walk path (1+ depth)))))))
      (walk root 0))
    (nreverse rows)))
