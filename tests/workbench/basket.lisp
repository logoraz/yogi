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
                #:make-file-item
                #:make-item)
  (:import-from :yogi/core/files
                #:join-path
                #:trash-directory)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi/workbench/basket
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
