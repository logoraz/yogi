(defpackage :yogi/tests/core/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-editable-p
                #:basket-ejectable-p
                #:basket-items
                #:basket-title
                #:drives
                #:favorites
                #:item-icon
                #:item-name
                #:item-path
                #:load-shelf
                #:parse-mountinfo
                #:parse-user-dirs
                #:shelf
                #:shelf-add
                #:shelf-member-p
                #:shelf-remove
                #:*root-markers*
                #:path-under-p
                #:project-name
                #:project-root
                #:tree-row-depth
                #:tree-row-directory-p
                #:tree-row-expanded-p
                #:tree-row-name
                #:tree-rows)
  (:documentation "Tests for baskets and projects.

Tests for YOGI/CORE/BASKET.

Tests for YOGI/CORE/BASKET."))

(in-package :yogi/tests/core/basket)

;;; Basket

(in-suite core-suite)


;;; Code:

(defun summary (basket)
  "Return the items of BASKET as a list of (NAME . PATH) pairs."
  (mapcar (lambda (item) (cons (item-name item) (item-path item)))
          (basket-items basket)))

(test parse-user-dirs
  "Settings are read, with $HOME filled in, and comments are skipped."
  (is (equal '(("XDG_DOWNLOAD_DIR" . "/home/locutus/dl")
               ("XDG_MUSIC_DIR" . "/srv/music"))
             (parse-user-dirs
              (format nil "# a comment~%XDG_DOWNLOAD_DIR=\"$HOME/dl\"~
                           ~%~%  XDG_MUSIC_DIR=\"/srv/music\"~%")
              "/home/locutus"))))

(test favorites
  "Favorites are home and the folders that exist, where the desktop put
them."
  (with-temp-tree (root '(("Documents") ("Pictures") ("dl") ("Videos" . "")
                          ("config"
                           ("user-dirs.dirs"
                            . "XDG_DOWNLOAD_DIR=\"$HOME/dl\"
XDG_MUSIC_DIR=\"$HOME/Music\"
XDG_VIDEOS_DIR=\"$HOME/Videos\"
"))))
    (with-environment ("HOME" root)
     (with-environment ("XDG_DATA_HOME" (tree-path root "nodata"))
      (with-environment ("XDG_CONFIG_HOME" (tree-path root "config"))
        (let ((basket (make-instance 'favorites)))
          (is (string= "Favorites" (basket-title basket)))
          (is (not (basket-editable-p basket)))
          (is (equal (list (cons "Home" root)
                           (cons "Documents" (tree-path root "Documents"))
                           (cons "dl" (tree-path root "dl"))
                           (cons "Pictures" (tree-path root "Pictures")))
                     (summary basket)))
          (is (equal '("user-home-symbolic" "folder-documents-symbolic"
                       "folder-download-symbolic"
                       "folder-pictures-symbolic")
                     (mapcar #'item-icon (basket-items basket))))))))))

(test favorites-show-trash
  "The trash is listed last once it exists, and not before."
  (with-temp-tree (root '(("data")))
    (with-environment ("HOME" root)
      (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
        (is (equal (list (cons "Home" root))
                   (summary (make-instance 'favorites))))
        (ensure-directories-exist (tree-path root "data/Trash/files/"))
        (let ((items (basket-items (make-instance 'favorites))))
          (is (equal (cons "Trash" (tree-path root "data/Trash/files"))
                     (cons (item-name (car (last items)))
                           (item-path (car (last items))))))
          (is (string= "user-trash-symbolic"
                       (item-icon (car (last items))))))))))

(test favorites-without-settings
  "With no settings file, the usual names under home are used."
  (with-temp-tree (root '(("Music") ("Downloads")))
    (with-environment ("HOME" root)
     (with-environment ("XDG_DATA_HOME" (tree-path root "nodata"))
      (with-environment ("XDG_CONFIG_HOME" (tree-path root "none"))
        (is (equal (list (cons "Home" root)
                         (cons "Downloads" (tree-path root "Downloads"))
                         (cons "Music" (tree-path root "Music")))
                   (summary (make-instance 'favorites)))))))))

(defparameter *mountinfo*
  (format nil "~{~A~%~}"
          '("22 28 0:21 / /sys rw,nosuid shared:7 - sysfs sysfs rw"
            "40 28 8:17 / /run/media/locutus/My\\040Disk rw - vfat /dev/sdb1"
            "41 28 8:18 / /mnt/data rw - ext4 /dev/sdb2 rw"
            "42 28 8:19 / /media rw - ext4 /dev/sdb3 rw"
            "43 28 8:17 / /run/media/locutus/My\\040Disk rw - vfat /dev/sdb1"
            "44 28 8:20 / /run/user/1000 rw - tmpfs tmpfs rw"))
  "Lines as the kernel writes them: a disk with a space in its name, one
listed twice, and mounts that are not drives.")

(test parse-mountinfo
  "Only mounts where drives go are kept, with escapes undone, once each."
  (is (equal '("/run/media/locutus/My Disk" "/mnt/data")
             (parse-mountinfo *mountinfo*)))
  (is (null (parse-mountinfo ""))))

(test drives
  "Drives are the mounts that the file lists."
  (with-temp-tree (root (list (cons "mounts" *mountinfo*)))
    (let ((basket (make-instance 'drives
                                 :source (tree-path root "mounts"))))
      (is (string= "Drives" (basket-title basket)))
      (is (basket-ejectable-p basket))
      (is (not (basket-ejectable-p (make-instance 'favorites))))
      (is (equal '(("My Disk" . "/run/media/locutus/My Disk")
                   ("data" . "/mnt/data"))
                 (summary basket)))))
  (is (null (basket-items
             (make-instance 'drives :source "/no/such/file")))))

(test shelf-add-remove
  "Adding twice adds once, and a trailing slash does not matter."
  (let ((shelf (make-instance 'shelf)))
    (is (string= "Bookmarks" (basket-title shelf)))
    (is (basket-editable-p shelf))
    (is (null (basket-items shelf)))
    (shelf-add shelf "/home/locutus/Work")
    (shelf-add shelf "/srv/data/" "Data")
    (shelf-add shelf "/home/locutus/Work/")
    (is (equal '(("Work" . "/home/locutus/Work") ("Data" . "/srv/data"))
               (summary shelf)))
    (is (shelf-member-p shelf "/srv/data/"))
    (shelf-remove shelf "/srv/data")
    (shelf-remove shelf "/not/there")
    (is (not (shelf-member-p shelf "/srv/data")))
    (is (equal '(("Work" . "/home/locutus/Work")) (summary shelf)))))

(defparameter *odd-names*
  (list "with \"quotes\"" "back\\slash"
        (format nil "caf~C ~C" (code-char #xe9) (code-char #x4e2d)))
  "Names that need care when written out and read back.")

(test shelf-save-and-load
  "A saved shelf comes back whole, and every change is saved."
  (with-temp-tree (root '())
    (let ((file (tree-path root "new" "shelf.sexp")))
      (let ((shelf (load-shelf file)))
        (is (null (basket-items shelf)))
        (shelf-add shelf "/a/one")
        (loop :for name :in *odd-names*
              :for n :from 1
              :do (shelf-add shelf (format nil "/a/n~D" n) name))
        (shelf-add shelf "/a/gone")
        (shelf-remove shelf "/a/gone")
        (is (equal (summary shelf) (summary (load-shelf file)))))
      (is (= 4 (length (basket-items (load-shelf file)))))
      (is (equal *odd-names*
                 (mapcar #'item-name
                         (rest (basket-items (load-shelf file)))))))))

(test shelf-bad-file
  "A missing file, or one that holds no shelf, gives an empty shelf."
  (with-temp-tree (root '(("junk" . "(((")
                          ("other" . "(:something-else :version 1)")
                          ("name" . "(:yogi-shelf :version 1
                                      :items ((:name 5 :path \"/a\")))")))
    (dolist (name '("missing" "junk" "other" "name"))
      (is (null (basket-items (load-shelf (tree-path root name))))))))

;;; Project

(in-suite core-suite)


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
