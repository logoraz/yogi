(defpackage :yogi/tests/workbench/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:make-file-item)
  (:import-from :yogi/workbench/basket
                #:project-item-menu)
  (:documentation "Tests for YOGI/WORKBENCH/BASKET."))

(in-package :yogi/tests/workbench/basket)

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
