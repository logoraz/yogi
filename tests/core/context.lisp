(defpackage :yogi/tests/core/context
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-items
                #:basket-note
                #:item-active-p
                #:item-buttons
                #:item-count
                #:item-name
                #:item-open-p
                #:item-path
                #:subsection-item-members
                #:watch-basket)
  (:import-from :yogi/core/context
                #:activate-context
                #:active-context
                #:add-context
                #:context-add-root
                #:context-item-context
                #:context-kind
                #:context-name
                #:context-roots
                #:contexts
                #:contexts-active
                #:contexts-list
                #:delete-context
                #:find-context
                #:load-contexts
                #:rename-context
                #:step-context)
  (:documentation "Tests for YOGI/CORE/CONTEXT."))

(in-package :yogi/tests/core/context)

(in-suite core-suite)

(test contexts-are-made-once-and-listed
  "A context is made with a name, once; its directories are put in
without repeats, and the sidebar lists each with its directories."
  (let ((basket (make-instance 'contexts))
        (calls 0))
    (watch-basket basket (lambda () (incf calls)))
    (is (string= "No contexts added" (basket-note basket)))
    (let ((one (add-context basket "locutus")))
      (is (eq one (add-context basket "locutus")))
      (is (= 1 (length (contexts-list basket))))
      (is (eq :dired (context-kind one)))
      (is (context-add-root basket one "/tmp/a/"))
      (is (not (context-add-root basket one "/tmp/a")))
      (context-add-root basket one "/tmp/b")
      (is (equal '("/tmp/a" "/tmp/b") (context-roots one)))
      (let ((item (first (basket-items basket))))
        (is (string= "locutus" (item-name item)))
        (is (= 2 (item-count item)))
        (is (equal '("/tmp/a" "/tmp/b")
                   (mapcar #'item-path (subsection-item-members item))))))
    (is (plusp calls))))

(test the-active-context-is-marked
  "Only the active context is open and marked, and it has no button to
switch to it, while another has."
  (let ((basket (make-instance 'contexts)))
    (let ((one (add-context basket "one"))
          (two (add-context basket "two")))
      (activate-context basket two)
      (let ((items (basket-items basket)))
        (is (not (item-active-p (first items))))
        (is (item-active-p (second items)))
        (is (not (item-open-p (first items))))
        (is (item-open-p (second items)))
        (is (null (item-buttons (second items))))
        (is (equal `(:switch-context ,one)
                   (third (first (item-buttons (first items))))))
        (is (eq one (context-item-context (first items))))))))

(test contexts-go-round-in-a-ring
  "Stepping goes on from the active context and comes round again."
  (let ((basket (make-instance 'contexts)))
    (is (null (step-context basket 1)))
    (let ((one (add-context basket "one"))
          (two (add-context basket "two"))
          (three (add-context basket "three")))
      (is (eq one (step-context basket 1)))
      (is (eq three (step-context basket -1)))
      (activate-context basket one)
      (is (eq two (step-context basket 1)))
      (is (eq three (step-context basket -1)))
      (activate-context basket three)
      (is (eq one (step-context basket 1))))))

(test deleting-and-renaming-contexts
  "Deleting the active context leaves none active; a name that is taken
is refused, and the active one keeps being active when renamed."
  (let ((basket (make-instance 'contexts)))
    (let ((one (add-context basket "one"))
          (two (add-context basket "two")))
      (activate-context basket one)
      (is (not (rename-context basket one "two")))
      (is (rename-context basket one "uno"))
      (is (equal "uno" (contexts-active basket)))
      (is (eq one (active-context basket)))
      (delete-context basket one)
      (is (null (contexts-active basket)))
      (is (equal (list two) (contexts-list basket))))))

(test removing-a-root-from-the-sidebar
  "The button of a directory takes it out of its context."
  (let* ((basket (make-instance 'contexts))
         (one (add-context basket "one" :roots '("/tmp/a" "/tmp/b")))
         (item (first (subsection-item-members
                       (first (basket-items basket))))))
    (basket-act basket :remove-root item)
    (is (equal '("/tmp/b") (context-roots one)))))

(test project-contexts-keep-their-root
  "A context of a project has the one root, and takes no other."
  (let* ((basket (make-instance 'contexts))
         (one (add-context basket "locutus" :kind :project
                                            :roots '("/tmp/a"))))
    (is (not (context-add-root basket one "/tmp/b")))
    (is (equal '("/tmp/a") (context-roots one)))))

(test contexts-are-kept-in-a-file
  "What is made is read again from the file, with the active one, and a
bad file gives none."
  (with-temp-tree (root '())
    (let* ((file (tree-path root "data" "contexts.sexp"))
           (basket (make-instance 'contexts :file file))
           (one (add-context basket "one" :roots '("/tmp/a")))
           (two (add-context basket "two" :kind :project
                                          :roots '("/tmp/b"))))
      (declare (ignore one))
      (activate-context basket two)
      (let ((again (load-contexts file)))
        (is (equal '("one" "two")
                   (mapcar #'context-name (contexts-list again))))
        (is (equal "two" (contexts-active again)))
        (is (eq :project (context-kind (find-context again "two"))))
        (is (equal '("/tmp/a")
                   (context-roots (find-context again "one")))))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string "(not contexts" out))
      (is (null (contexts-list (load-contexts file))))
      (is (null (contexts-list
                 (load-contexts (tree-path root "missing.sexp"))))))))
