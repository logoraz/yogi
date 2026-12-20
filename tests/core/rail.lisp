(defpackage :yogi/tests/core/rail
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:*root-markers*
                #:basket-actions
                #:basket-act
                #:basket-collapsible-p
                #:basket-footers
                #:basket-item-open-p
                #:basket-items
                #:basket-note
                #:basket-open-p
                #:basket-pending
                #:basket-rows
                #:basket-shape
                #:basket-title
                #:basket-toggled
                #:item-action
                #:item-detail
                #:item-name
                #:item-path
                #:item-peek
                #:notify-basket
                #:row-item
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:make-text-buffer
                #:register-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/rail
                #:buffer-item-buffer
                #:buffers-basket
                #:create-project-entry
                #:extensions-basket
                #:find-rail-basket
                #:make-rail-entries
                #:note-opened-file
                #:project-basket
                #:project-basket-root
                #:project-basket-start
                #:rename-project-entry
                #:rail-entry-basket
                #:rail-entry-name
                #:set-project-root)
  (:documentation "Tests for YOGI/CORE/RAIL."))

(in-package :yogi/tests/core/rail)

(in-suite core-suite)


;;; Code:

(defparameter *tree*
  '(("app" . ((".git" . ("HEAD"))
              ("src" . ("main.lisp" "util.lisp"))
              "README"
              "app.asd"))
    ("plain" . ("note.txt")))
  "A project and a directory that is none.")

(defmacro with-project ((basket) &body body)
  "Run BODY with BASKET a project basket with no root, and leave the
setting that keeps the root as it was."
  `(let ((old (setting :project-root)))
     (setf (setting :project-root) nil)
     (unwind-protect (let ((,basket (make-instance 'project-basket)))
                       ,@body)
       (setf (setting :project-root) old))))

(defun names (basket)
  "Return the names of the items of BASKET."
  (mapcar #'item-name (basket-items basket)))

(test project-without-root
  "With no root a project has no items, and the ways to begin are a
section under it that is open."
  (with-project (basket)
    (is (null (project-basket-root basket)))
    (is (equal "PROJECT" (basket-title basket)))
    (is (null (basket-items basket)))
    (is (null (basket-actions basket)))
    (let ((start (first (basket-footers basket))))
      (is (eq start (project-basket-start basket)))
      (is (basket-collapsible-p start))
      (is (basket-open-p start))
      (is (equal '("Scratch Buffer" "Open File" "Open Directory"
                   "Open Project" "Close Project")
                 (names start)))
      (is (equal (list :command :show-scratch)
                 (item-action (first (basket-items start))))))))

(test project-with-root
  "A project lists the files under its root, as a tree, titled by the
name of the root in capitals, and has buttons for the tree."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (is (eq :tree (basket-shape basket)))
      (is (equal "APP" (basket-title basket)))
      (is (equal '("src" "app.asd" "README") (names basket)))
      (is (= 4 (length (basket-actions basket))))
      (is (not (basket-open-p (project-basket-start basket)))))))

(test project-keeps-its-root
  "The root is kept in a setting, and a new project basket starts from
it."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (is (equal (tree-path root "app") (setting :project-root)))
      (let ((again (make-instance 'project-basket)))
        (is (equal (tree-path root "app") (project-basket-root again))))
      (set-project-root basket nil)
      (is (null (setting :project-root))))))

(test project-section-toggle
  "Shutting or opening the section of the ways to begin is kept while a
project is open, and not when there is none."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (let ((start (project-basket-start basket))
            (old (setting :basket-section-open)))
        (basket-toggled start nil)
        (is (eq old (setting :basket-section-open)))
        (set-project-root basket (tree-path root "app"))
        (basket-toggled start t)
        (is (setting :basket-section-open))
        (is (basket-open-p start))
        (basket-toggled start old)))))

(test project-root-from-opened-file
  "The root is found from a file that is opened, and kept while files
under it are opened."
  (with-temp-tree (root *tree*)
    (with-project (basket)
     (let ((*root-markers* '(".git")))
      (note-opened-file basket (tree-path root "app" "src" "main.lisp"))
      (is (equal (tree-path root "app") (project-basket-root basket)))
      (note-opened-file basket (tree-path root "app" "README"))
      (is (equal (tree-path root "app") (project-basket-root basket)))
      (note-opened-file basket (tree-path root "plain" "note.txt"))
      (is (equal (tree-path root "plain")
                 (project-basket-root basket)))))))

(test project-toggles-directories
  "A directory opens and shuts as an item, and the rows follow."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let ((src (first (basket-items basket))))
        (is (equal (list :toggle) (item-action src)))
        (setf (basket-item-open-p basket src) t)
        (is (equal '("src" "main.lisp" "util.lisp" "app.asd" "README")
                   (mapcar (lambda (row) (item-name (row-item row)))
                           (basket-rows basket))))
        (basket-act basket :collapse)
        (is (= 3 (length (basket-rows basket))))))))

(test project-new-entry
  "Asking for a new file waits for its name in the directory of the
chosen row, which is opened, and making it clears the wait."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let ((src (first (basket-items basket)))
            (calls 0))
        (watch-basket basket (lambda () (incf calls)))
        (basket-act basket :new-file src)
        (is (equal (list :file (tree-path root "app" "src"))
                   (basket-pending basket)))
        (is (basket-item-open-p basket src))
        (is (plusp calls))
        (let ((path (create-project-entry
                     basket :file (tree-path root "app" "src") "new.lisp")))
          (is (equal (tree-path root "app" "src" "new.lisp") path))
          (is (probe-file path))
          (is (null (basket-pending basket))))
        (basket-act basket :new-folder nil)
        (is (equal (list :directory (tree-path root "app"))
                   (basket-pending basket)))
        (basket-act basket :give-up)
        (is (null (basket-pending basket)))))))

(test project-new-entry-exists
  "A name that is taken is an error, and nothing is made."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (signals error
        (create-project-entry basket :file (tree-path root "app")
                              "README")))))

(test project-new-directory-nested
  "A new directory may have directories above it that are missing."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (create-project-entry basket :directory (tree-path root "app")
                            "docs/notes")
      (is (probe-file (format nil "~A/" (tree-path root "app" "docs"
                                                   "notes")))))))

(test project-rename-entry
  "Asking to rename waits for the name of the chosen row, and giving it
renames the file, in its directory, and clears the wait. A name that is
taken is an error, and nothing is renamed."
  (with-temp-tree (root *tree*)
    (with-project (basket)
      (set-project-root basket (tree-path root "app"))
      (let* ((readme (tree-path root "app" "README"))
             (item (find readme (basket-items basket)
                         :key #'item-path :test #'string=)))
        (basket-act basket :rename item)
        (is (equal (list :rename readme) (basket-pending basket)))
        (signals error (rename-project-entry basket readme "app.asd"))
        (is (probe-file readme))
        (is (equal (tree-path root "app" "NOTES")
                   (rename-project-entry basket readme "NOTES")))
        (is (null (basket-pending basket)))
        (is (probe-file (tree-path root "app" "NOTES")))
        (is (not (probe-file readme)))))))

(test buffers-basket-lists-buffers
  "The buffers basket has an item for each buffer that is open, which
shows it, and looks at it when it is passed over, and follows them."
  (let ((basket (make-instance 'buffers-basket))
        (calls 0)
        (buffer nil))
    (watch-basket basket (lambda () (incf calls)))
    (unwind-protect
         (progn
           (setf buffer (register-buffer
                    (make-text-buffer "/tmp/yogi-test-locutus.txt")))
           (is (plusp calls))
           (let ((item (find (yogi/core/buffer:buffer-name buffer)
                             (basket-items basket)
                             :key #'item-name :test #'string=)))
             (is (not (null item)))
             (is (eq buffer (buffer-item-buffer item)))
             (is (equal (list :buffer buffer) (item-action item)))
             (is (equal (list :peek buffer) (item-peek item)))
             (is (stringp (item-detail item)))))
      (when buffer
        (unregister-buffer buffer)))
    (is (not (find buffer (basket-items basket)
                   :key #'buffer-item-buffer)))))

(test extensions-basket-says-so
  "The extensions have nothing yet, and say what they will hold."
  (let ((basket (make-instance 'extensions-basket)))
    (is (null (basket-items basket)))
    (is (stringp (basket-note basket)))))

(test rail-entries
  "The rail has the places, a search, the buffers, the project and the
extensions, in that order, each with a basket."
  (let ((entries (make-rail-entries '() :directory-function
                                    (lambda () "/"))))
    (is (equal '("places" "search" "buffers" "project" "extensions")
               (mapcar #'rail-entry-name entries)))
    (is (typep (find-rail-basket entries "project") 'project-basket))
    (is (null (find-rail-basket entries "nothing")))))
