(defpackage :yogi-tests/core/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-actions
                #:basket-editable-p
                #:basket-ejectable-p
                #:basket-editing-p
                #:basket-movable-p
                #:basket-items
                #:basket-note
                #:basket-title
                #:make-subsection
                #:drives
                #:basket-badge
                #:basket-remove
                #:favorites
                #:favorites-add
                #:favorites-member-p
                #:favorites-remove
                #:item-badge-active-p
                #:item-buttons
                #:item-icon
                #:item-name
                #:item-path
                #:load-bookmarks
                #:parse-mountinfo
                #:parse-user-dirs
                #:bookmarks
                #:bookmarks-add
                #:bookmarks-member-p
                #:bookmarks-remove
                #:watch-basket
                #:*root-markers*
                #:path-under-p
                #:project-name
                #:project-root
                #:basket
                #:basket-close-all
                #:basket-item-open-p
                #:basket-rows
                #:basket-set-open
                #:derived-basket
                #:filter-basket
                #:item-action
                #:item-branch-p
                #:item-children
                #:make-basket-item
                #:make-command-item
                #:make-file-item
                #:make-item
                #:map-basket
                #:nested-basket
                #:notify-basket
                #:row-depth
                #:row-item
                #:row-open-p
                #:union-basket
                #:watch-basket)
  (:documentation "Tests for baskets and projects.

Tests for YOGI/CORE/BASKET.

Tests for YOGI/CORE/BASKET."))

(in-package :yogi-tests/core/basket)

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
  (with-temp-tree (root '(("Desktop") ("Documents") ("Pictures") ("dl")
                          ("Videos" . "")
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
          (is (basket-editable-p basket))
          (is (equal (list (cons "Home" root)
                           (cons "Desktop" (tree-path root "Desktop"))
                           (cons "Documents" (tree-path root "Documents"))
                           (cons "dl" (tree-path root "dl"))
                           (cons "Pictures" (tree-path root "Pictures")))
                     (summary basket)))
          (is (equal '("user-home-symbolic" "user-desktop-symbolic"
                       "folder-documents-symbolic"
                       "folder-download-symbolic"
                       "folder-pictures-symbolic")
                     (mapcar #'item-icon (basket-items basket))))))))))

(test places-baskets-have-a-refresh-button-and-a-menu
  "Favorites, bookmarks and drives each have a button in the header to list
them again, which notifies those who watch, and one for a menu to move the
items about."
  (dolist (basket (list (make-instance 'favorites)
                        (make-instance 'bookmarks)
                        (make-instance 'drives)))
    (is (equal '("yogi-refresh-symbolic" "yogi-more-symbolic")
               (mapcar #'first (basket-actions basket))))
    (is (basket-movable-p basket))
    (let ((noticed 0))
      (watch-basket basket (lambda () (incf noticed)))
      (basket-act basket :refresh)
      (is (= 1 noticed))
      (basket-act basket :edit)
      (is (basket-editing-p basket))
      (basket-act basket :done)
      (is (not (basket-editing-p basket)))
      (is (= 3 noticed)))))

(test items-are-moved-about
  "Favorites move up and down and keep their order, and the layout puts
them back; bookmarks move and are saved."
  (with-temp-tree (root '(("Documents") ("Pictures") ("dl") ("config")))
    (with-environment ("HOME" root)
     (with-environment ("XDG_DATA_HOME" (tree-path root "nodata"))
      (with-environment ("XDG_CONFIG_HOME" (tree-path root "config"))
        (let ((old (setting :favorites-order))
              (basket (make-instance 'favorites)))
          (unwind-protect
               (flet ((names ()
                        (mapcar #'item-name (basket-items basket))))
                 (setf (setting :favorites-order) '())
                 (is (equal '("Home" "Documents" "Pictures") (names)))
                 (basket-act basket :move-up
                             (third (basket-items basket)))
                 (is (equal '("Home" "Pictures" "Documents") (names)))
                 (basket-act basket :move-down
                             (first (basket-items basket)))
                 (is (equal '("Pictures" "Home" "Documents") (names)))
                 (basket-act basket :move-up
                             (first (basket-items basket)))
                 (is (equal '("Pictures" "Home" "Documents") (names)))
                 (basket-act basket :reset)
                 (is (equal '("Home" "Documents" "Pictures") (names))))
            (setf (setting :favorites-order) old)))
        (let ((bookmarks (make-instance 'bookmarks :file nil)))
          (bookmarks-add bookmarks (tree-path root "Documents"))
          (bookmarks-add bookmarks (tree-path root "Pictures"))
          (basket-act bookmarks :move-up (second (basket-items bookmarks)))
          (is (equal '("Pictures" "Documents")
                     (mapcar #'item-name (basket-items bookmarks))))))))))

(defun blue-p (basket)
  "True when the count of BASKET is shown as active, which is its second
value."
  (and (nth-value 1 (basket-badge basket)) t))

(test favorites-can-be-removed-added-and-reset
  "A default favorite can be removed, a directory can be added, and the
reset puts the default layout back. The count is blue only while a
directory that is not a default is there."
  (with-temp-tree (root '(("Documents") ("Pictures") ("locutus")
                          ("nodata") ("config")))
    (with-environment ("HOME" root)
     (with-environment ("XDG_DATA_HOME" (tree-path root "nodata"))
      (with-environment ("XDG_CONFIG_HOME" (tree-path root "config"))
        (let ((order (setting :favorites-order))
              (added (setting :favorites-added))
              (hidden (setting :favorites-hidden))
              (basket (make-instance 'favorites))
              (extra (tree-path root "locutus")))
          (unwind-protect
               (flet ((names ()
                        (mapcar #'item-name (basket-items basket))))
                 (setf (setting :favorites-order) '()
                       (setting :favorites-added) '()
                       (setting :favorites-hidden) '())
                 (is (equal '("Home" "Documents" "Pictures") (names)))
                 (is (not (blue-p basket)))
                 (basket-remove basket (tree-path root "Documents"))
                 (is (equal '("Home" "Pictures") (names)))
                 (is (not (blue-p basket)))
                 (is (not (favorites-member-p basket
                                              (tree-path root "Documents"))))
                 (favorites-add basket extra)
                 (is (equal '("Home" "Pictures" "locutus") (names)))
                 (is (blue-p basket))
                 (is (= 3 (basket-badge basket)))
                 (is (favorites-member-p basket extra))
                 (favorites-add basket (tree-path root "nothing"))
                 (is (= 3 (length (names))))
                 (favorites-remove basket extra)
                 (is (not (blue-p basket)))
                 (favorites-add basket extra)
                 (basket-act basket :reset)
                 (is (equal '("Home" "Documents" "Pictures") (names)))
                 (is (not (blue-p basket))))
            (setf (setting :favorites-order) order
                  (setting :favorites-added) added
                  (setting :favorites-hidden) hidden))))))))

(test bookmarks-can-hold-files
  "A bookmark may be a file as well as a directory, and is opened."
  (with-temp-tree (root '(("Documents") ("locutus.txt" . "")))
    (with-environment ("HOME" root)
      (let ((bookmarks (make-instance 'bookmarks :file nil))
            (file (tree-path root "locutus.txt")))
        (bookmarks-add bookmarks file)
        (bookmarks-add bookmarks (tree-path root "Documents"))
        (is (bookmarks-member-p bookmarks file))
        (is (equal '("locutus.txt" "Documents")
                   (mapcar #'item-name (basket-items bookmarks))))
        (is (equal (list :open file)
                   (item-action (first (basket-items bookmarks)))))
        (basket-remove bookmarks file)
        (is (not (bookmarks-member-p bookmarks file)))))))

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
                       (item-icon (car (last items)))))
          (is (equal '(("user-trash-symbolic" "Empty Trash"
                        (:command :empty-trash)))
                     (item-buttons (car (last items)))))
          (is (null (item-buttons (first items))))
          (with-open-file (out (tree-path root "data/Trash/files/a.txt")
                               :direction :output)
            (write-string "a" out))
          (is (equal '(("user-trash-full-symbolic" "Empty Trash"
                        (:command :empty-trash)))
                     (item-buttons
                      (car (last (basket-items
                                  (make-instance 'favorites))))))))))))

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

(test bookmarks-add-remove
  "Adding twice adds once, and a trailing slash does not matter."
  (let ((bookmarks (make-instance 'bookmarks)))
    (is (string= "Bookmarks" (basket-title bookmarks)))
    (is (basket-editable-p bookmarks))
    (is (null (basket-items bookmarks)))
    (bookmarks-add bookmarks "/home/locutus/Work")
    (bookmarks-add bookmarks "/srv/data/" "Data")
    (bookmarks-add bookmarks "/home/locutus/Work/")
    (is (equal '(("Work" . "/home/locutus/Work") ("Data" . "/srv/data"))
               (summary bookmarks)))
    (is (bookmarks-member-p bookmarks "/srv/data/"))
    (bookmarks-remove bookmarks "/srv/data")
    (bookmarks-remove bookmarks "/not/there")
    (is (not (bookmarks-member-p bookmarks "/srv/data")))
    (is (equal '(("Work" . "/home/locutus/Work")) (summary bookmarks)))))

(defparameter *odd-names*
  (list "with \"quotes\"" "back\\slash"
        (format nil "caf~C ~C" (code-char #xe9) (code-char #x4e2d)))
  "Names that need care when written out and read back.")

(test bookmarks-save-and-load
  "A saved bookmarks comes back whole, and every change is saved."
  (with-temp-tree (root '())
    (let ((file (tree-path root "new" "bookmarks.sexp")))
      (let ((bookmarks (load-bookmarks file)))
        (is (null (basket-items bookmarks)))
        (bookmarks-add bookmarks "/a/one")
        (loop :for name :in *odd-names*
              :for n :from 1
              :do (bookmarks-add bookmarks (format nil "/a/n~D" n) name))
        (bookmarks-add bookmarks "/a/gone")
        (bookmarks-remove bookmarks "/a/gone")
        (is (equal (summary bookmarks) (summary (load-bookmarks file)))))
      (is (= 4 (length (basket-items (load-bookmarks file)))))
      (is (equal *odd-names*
                 (mapcar #'item-name
                         (rest (basket-items (load-bookmarks file)))))))))

(test bookmarks-bad-file
  "A missing file, or one that holds no bookmarks, gives an empty basket."
  (with-temp-tree (root '(("junk" . "(((")
                          ("other" . "(:something-else :version 1)")
                          ("name" . "(:yogi-bookmarks :version 1
                                      :items ((:name 5 :path \"/a\")))")))
    (dolist (name '("missing" "junk" "other" "name"))
      (is (null (basket-items (load-bookmarks (tree-path root name))))))))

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

(defclass sample (basket)
  ((items :initarg :items :accessor sample-items))
  (:default-initargs :title "Sample" :items '())
  (:documentation "A basket of a list of items, for the tests."))

(defmethod basket-items ((basket sample))
  (sample-items basket))

(defun place (name &optional (path (format nil "/~A" name)))
  "Return a place called NAME, at PATH."
  (make-item :name name :path path))

(defun names (items)
  "Return the names of ITEMS."
  (mapcar #'item-name items))

(test item-actions
  "A place is gone to, a file is opened, a directory is toggled, and a
command is run."
  (with-temp-tree (root *tree*)
    (let ((app (tree-path root "app")))
      (is (equal (list :visit "/a") (item-action (place "a"))))
      (is (equal (list :toggle)
                 (item-action (make-file-item app :directory-p t))))
      (is (equal (list :open "/x/y")
                 (item-action (make-file-item "/x/y"))))
      (is (equal (list :command :find-file)
                 (item-action (make-command-item "Open" :find-file)))))))

(test file-item-children
  "A directory has the entries in it as children, directories first, and
a file has none."
  (with-temp-tree (root *tree*)
    (let* ((app (make-file-item (tree-path root "app") :directory-p t))
           (children (item-children app)))
      (is (item-branch-p app))
      (is (equal '("src" "README") (names children)))
      (is (equal '(t nil) (mapcar #'item-branch-p children)))
      (is (null (item-children (second children))))
      (is (null (item-children (make-file-item "/nowhere" :directory-p t)))))))

(test file-item-hidden
  "Hidden entries are children only when asked for."
  (with-temp-tree (root *tree*)
    (flet ((children (hidden)
             (names (item-children
                     (make-file-item (tree-path root "app")
                                     :directory-p t
                                     :show-hidden hidden)))))
      (is (not (member ".git" (children nil) :test #'string=)))
      (is (member ".git" (children t) :test #'string=)))))

(test basket-rows-shut
  "With nothing open, only the items of the basket are rows, at depth 0."
  (with-temp-tree (root *tree*)
    (let* ((app (make-file-item (tree-path root "app") :directory-p t))
           (basket (make-instance 'sample :items (list app)))
           (rows (basket-rows basket)))
      (is (= 1 (length rows)))
      (is (= 0 (row-depth (first rows))))
      (is (not (row-open-p (first rows)))))))

(test basket-rows-open
  "An open item is followed by its children, one level deeper, and the
children are only asked for then."
  (with-temp-tree (root *tree*)
    (let* ((app (make-file-item (tree-path root "app") :directory-p t))
           (src (make-file-item (tree-path root "app" "src")
                                :directory-p t))
           (basket (make-instance 'sample :items (list app))))
      (setf (basket-item-open-p basket app) t
            (basket-item-open-p basket src) t)
      (let ((rows (basket-rows basket)))
        (is (equal '("app" "src" "main.lisp" "util.lisp" "README")
                   (names (mapcar #'row-item rows))))
        (is (equal '(0 1 2 2 1) (mapcar #'row-depth rows)))
        (is (equal '(t t nil nil nil) (mapcar #'row-open-p rows)))))))

(test basket-open-state-survives
  "What the user opened stays open when the items are made again, as it
is by the key of an item, and shutting everything puts it back."
  (with-temp-tree (root *tree*)
    (let* ((path (tree-path root "app"))
           (basket (make-instance 'sample
                                  :items (list (make-file-item
                                                path :directory-p t)))))
      (basket-set-open basket path t)
      (setf (sample-items basket)
            (list (make-file-item path :directory-p t)))
      (is (basket-item-open-p basket (first (basket-items basket))))
      (basket-close-all basket)
      (is (not (basket-item-open-p basket (first (basket-items basket))))))))

(test basket-watchers
  "Those who watch a basket are called in the order they began, when it
changes, and a change of the open state is one."
  (let ((basket (make-instance 'sample :items (list (place "a"))))
        (calls '()))
    (watch-basket basket (lambda () (push 1 calls)))
    (watch-basket basket (lambda () (push 2 calls)))
    (notify-basket basket)
    (is (equal '(2 1) calls))
    (basket-set-open basket "a" t)
    (is (= 4 (length calls)))))

(test nested-basket
  "A nested basket has its members as headings over their items, and
tells those who watch it when a member changes."
  (let* ((one (make-instance 'sample :title "One"
                                     :items (list (place "a") (place "b"))))
         (two (make-instance 'sample :title "Two"
                                     :items (list (place "c"))))
         (nest (make-instance 'nested-basket :title "Nest"
                                             :members (list one two)))
         (calls 0))
    (watch-basket nest (lambda () (incf calls)))
    (is (equal '("One" "Two") (names (basket-items nest))))
    (is (every #'item-branch-p (basket-items nest)))
    (is (equal '("a" "b") (names (item-children
                                  (first (basket-items nest))))))
    (notify-basket two)
    (is (= 1 calls))
    (let ((rows (basket-rows nest)))
      (is (equal '("One" "a" "b" "Two" "c")
                 (names (mapcar #'row-item rows))))
      (is (equal '(0 1 1 0 1) (mapcar #'row-depth rows))))))

(test filter-basket
  "A filter keeps the items of its source that a test accepts, and
follows the source."
  (let* ((source (make-instance 'sample
                                :items (list (place "a") (place "bb")
                                             (place "cc"))))
         (filter (filter-basket "Long" source
                                (lambda (item)
                                  (> (length (item-name item)) 1))))
         (calls 0))
    (watch-basket filter (lambda () (incf calls)))
    (is (equal '("bb" "cc") (names (basket-items filter))))
    (setf (sample-items source) (list (place "ddd")))
    (notify-basket source)
    (is (= 1 calls))
    (is (equal '("ddd") (names (basket-items filter))))))

(test union-basket
  "A union has the items of its sources one after the other, and a place
that is in two of them once."
  (let* ((one (make-instance 'sample :items (list (place "a") (place "b"))))
         (two (make-instance 'sample
                             :items (list (place "b") (place "c"))))
         (union (union-basket "Both" one two)))
    (is (equal '("a" "b" "c") (names (basket-items union))))))

(test map-basket
  "A map has one item for each of its source, made by a function."
  (let* ((source (make-instance 'sample :items (list (place "a")
                                                     (place "b"))))
         (map (map-basket "Upper" source
                          (lambda (item)
                            (place (string-upcase (item-name item)))))))
    (is (equal '("A" "B") (names (basket-items map))))))

(test basket-item-is-a-heading
  "A basket made an item is a heading, open, over its items."
  (let* ((basket (make-instance 'sample :title "Sample"
                                        :items (list (place "a"))))
         (item (make-basket-item basket)))
    (is (equal "Sample" (item-name item)))
    (is (item-branch-p item))
    (is (equal '("a") (names (item-children item))))))

(test empty-baskets-say-so
  "The baskets of the places each say what to show when they are empty."
  (is (string= "No favorites added"
               (basket-note (make-instance 'favorites))))
  (is (string= "Bookmarks" (basket-note (make-instance 'bookmarks))))
  (is (string= "Drives"
               (basket-note (make-instance 'drives)))))

(test a-subsection-marks-its-count-only-when-asked
  "The count of a subsection is marked when it is made so, and not
otherwise."
  (is (item-badge-active-p
       (make-subsection "Locutus" '() :badge-active t)))
  (is (not (item-badge-active-p (make-subsection "Locutus" '())))))
