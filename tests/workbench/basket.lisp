(defpackage :yogi-tests/workbench/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-items
                #:basket-rows
                #:bookmarks
                #:drives
                #:favorites
                #:item-name
                #:make-file-item
                #:make-item
                #:row-depth
                #:row-item)
  (:import-from :yogi/core/context
                #:contexts)
  (:import-from :yogi/core/dired-basket
                #:dired-basket
                #:quick-access
                #:quick-access-members)
  (:import-from :yogi/core/files
                #:join-path
                #:trash-directory)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi/workbench/basket
                #:heading-rows
                #:place-item-menu
                #:project-item-menu)
  (:documentation "Tests for YOGI/WORKBENCH/BASKET."))

(in-package :yogi-tests/workbench/basket)

;;; Code:

(in-suite workbench-suite)

(test project-item-menu-offers-trash-and-delete
  "A file of the project tree can be put in the trash or deleted, and
what is not there offers nothing."
  (with-temp-tree (root '(("locutus.txt" . "x") ("dir" . ())))
    (let ((view (make-instance 'fake-pane)))
      (is (equal '("Move to Trash" "Delete...")
                 (mapcar #'car (project-item-menu
                                view (make-file-item
                                      (tree-path root "locutus.txt"))))))
      (is (equal '("Move to Trash" "Delete...")
                 (mapcar #'car (project-item-menu
                                view (make-file-item
                                      (tree-path root "dir")
                                      :directory-p t)))))
      (is (null (project-item-menu
                 view (make-file-item (tree-path root "nothing"))))))))

(test place-item-menu-empties-the-trash
  "The trash among the favorites offers to be emptied, and another place
offers nothing."
  (with-temp-tree (root '(("data" ("Trash" ("files") ("info"))) ("docs")))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((view (make-instance 'fake-pane)))
        (is (equal '("Empty Trash...")
                   (mapcar #'car
                           (place-item-menu
                            view (make-item
                                  :name "Trash"
                                  :path (join-path (trash-directory)
                                                   "files"))))))
        (is (null (place-item-menu
                   view (make-item :name "docs"
                                   :path (tree-path root "docs")))))))))

(test rows-under-a-section-are-for-its-basket
  "The rows under the heading of a subsection that is a basket are for
that basket, keeping their depth, and the rows under one that is not are
for none."
  (let* ((places (list (make-instance 'favorites)
                       (make-instance 'bookmarks)
                       (make-instance 'drives)))
         (quick (make-instance 'quick-access
                               :owners (quick-access-members places)))
         (pairs (heading-rows (basket-rows quick))))
    (is (equal '("Favorites" "Bookmarks" "Drives")
               (loop :for (row . nil) :in pairs
                     :when (zerop (row-depth row))
                       :collect (item-name (row-item row)))))
    (is (every (lambda (pair)
                 (if (zerop (row-depth (car pair)))
                     (null (cdr pair))
                     (member (cdr pair) places)))
               pairs))
    (is (eq (first places)
            (cdr (find-if (lambda (pair) (plusp (row-depth (car pair))))
                          pairs)))))
  (let* ((contexts (make-instance 'contexts))
         (basket (make-instance 'dired-basket :owners (list contexts)
                                              :contexts contexts)))
    (yogi/core/context:add-context contexts "one")
    (let ((pairs (heading-rows (basket-rows basket))))
      (is (every (lambda (pair)
                   (or (zerop (row-depth (car pair)))
                       (eq contexts (cdr pair))
                       (null (cdr pair))))
                 pairs))
      (is (some (lambda (pair) (eq contexts (cdr pair))) pairs)))))
