(defpackage :yogi-tests/core/context
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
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
                #:context-owns-p
                #:context-scope
                #:contexts-default
                #:current-context
                #:default-context-item
                #:default-context-p
                #:dired-context-items
                #:context-roots
                #:context-state
                #:contexts
                #:contexts-active
                #:contexts-list
                #:delete-context
                #:find-context
                #:keep-context-state
                #:load-contexts
                #:rename-context
                #:step-context
                #:valid-state)
  (:documentation "Tests for YOGI/CORE/CONTEXT."))

(in-package :yogi-tests/core/context)

(in-suite core-suite)

(test contexts-are-made-once-and-listed
  "A context is made with a name, once; its directories are put in
without repeats, and the sidebar lists each with its directories."
  (let ((basket (make-instance 'contexts))
        (calls 0))
    (watch-basket basket (lambda () (incf calls)))
    (is (string= "Contexts" (basket-note basket)))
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
  "Stepping goes on from the one that is there and comes round again. The
general Dired is in the ring, before the contexts."
  (let ((basket (make-instance 'contexts)))
    (is (null (step-context basket 1)))
    (let ((one (add-context basket "one"))
          (two (add-context basket "two"))
          (three (add-context basket "three"))
          (dired (contexts-default basket)))
      (is (eq dired (current-context basket)))
      (is (eq one (step-context basket 1)))
      (is (eq three (step-context basket -1)))
      (activate-context basket one)
      (is (eq two (step-context basket 1)))
      (is (eq dired (step-context basket -1)))
      (activate-context basket three)
      (is (eq dired (step-context basket 1)))
      (activate-context basket dired)
      (is (null (contexts-active basket)))
      (is (eq dired (current-context basket)))
      (is (eq one (step-context basket 1))))))

(test the-general-dired-is-a-context-that-is-kept
  "The general Dired keeps what it had open as a context does, is not in
the list, and cannot be made, renamed to, or named as another."
  (with-temp-tree (root '())
    (let* ((file (tree-path root "data" "contexts.sexp"))
           (basket (make-instance 'contexts :file file))
           (dired (contexts-default basket))
           (state '(:files ("/tmp/a.txt") :panes ((:file "/tmp/a.txt"))
                    :active 0)))
      (is (default-context-p dired))
      (is (equal "Dired" (context-name dired)))
      (is (null (contexts-list basket)))
      (is (eq dired (add-context basket "Dired")))
      (is (null (contexts-list basket)))
      (keep-context-state basket dired state)
      (let ((one (add-context basket "one")))
        (is (not (rename-context basket one "Dired")))
        (is (equal state
                   (context-state
                    (contexts-default (load-contexts file)))))))))

(test the-scope-of-a-context-names-the-places
  "A context is noted under the name of its place in Dired."
  (let ((basket (make-instance 'contexts)))
    (is (equal "places/Dired"
               (context-scope (current-context basket))))
    (is (equal "places/one"
               (context-scope (add-context basket "one"))))))

(test dired-lists-its-contexts-once-there-is-one
  "The general Dired is listed with the contexts once there is a context,
marked while it is there, and is then not a heading with directories."
  (let ((basket (make-instance 'contexts)))
    (is (null (dired-context-items basket)))
    (let* ((one (add-context basket "one"))
           (items (dired-context-items basket)))
      (is (equal '("Dired" "one") (mapcar #'item-name items)))
      (is (item-active-p (first items)))
      (is (not (item-active-p (second items))))
      (activate-context basket one)
      (is (not (item-active-p (first items))))
      (is (item-active-p (second items)))
      (is (typep (first items) 'default-context-item)))))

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

(test a-context-owns-the-paths-in-its-directories
  "A path is in a context when it is a directory of it, or in one."
  (let* ((basket (make-instance 'contexts))
         (one (add-context basket "one" :roots '("/tmp/a" "/tmp/b"))))
    (is (context-owns-p one "/tmp/a"))
    (is (context-owns-p one "/tmp/b/locutus.txt"))
    (is (not (context-owns-p one "/tmp/ab/locutus.txt")))
    (is (not (context-owns-p one "/tmp/c")))))

(test a-state-that-is-not-well-formed-is-let-go
  "Only the shape that a context keeps is kept: other things are let go."
  (let ((good '(:files ("/tmp/a/one.txt")
                :panes ((:file "/tmp/a/one.txt") (:directory "/tmp/a"))
                :active 1)))
    (is (equal good (valid-state good)))
    (is (null (valid-state '(:files "one.txt"))))
    (is (null (valid-state '(:panes ((:other "/tmp"))))))
    (is (null (valid-state '(:panes ((:file "/tmp/a")) :active 3))))
    (is (null (valid-state '(:files))))))

(test the-state-of-a-context-is-kept-in-the-file
  "What a context was when it was left is read again from the file, and a
state that was changed by hand is let go, and not the context."
  (with-temp-tree (root '())
    (let* ((file (tree-path root "data" "contexts.sexp"))
           (basket (make-instance 'contexts :file file))
           (one (add-context basket "one" :roots '("/tmp/a")))
           (state '(:files ("/tmp/a/one.txt")
                    :panes ((:file "/tmp/a/one.txt")) :active 0)))
      (add-context basket "two" :roots '("/tmp/b"))
      (is (equal state (keep-context-state basket one state)))
      (is (null (keep-context-state basket one '(:panes 3))))
      (keep-context-state basket one state)
      (let ((again (load-contexts file)))
        (is (equal state (context-state (find-context again "one"))))
        (is (null (context-state (find-context again "two")))))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string "(:yogi-contexts :version 1 :active nil :contexts
((:name \"one\" :kind :dired :roots (\"/tmp/a\") :state (:panes 3))))"
                      out))
      (let ((again (load-contexts file)))
        (is (equal '("one") (mapcar #'context-name
                                    (contexts-list again))))
        (is (null (context-state (find-context again "one"))))))))
