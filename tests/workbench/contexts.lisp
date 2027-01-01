(defpackage :yogi-tests/workbench/contexts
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
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:make-text-buffer
                #:text-buffer-path)
  (:import-from :yogi/core/buffer
                #:note-buffer-entry
                #:note-buffer-viewed)
  (:import-from :yogi/core/context
                #:activate-context
                #:add-context
                #:context-state
                #:contexts
                #:contexts-active
                #:context-scope
                #:contexts-default
                #:current-context)
  (:import-from :yogi/workbench/basket
                #:capture-state
                #:context-add-items
                #:context-switcher-items
                #:context-switcher-label
                #:entry-scope
                #:show-last-file
                #:restore-active-context
                #:restore-state
                #:save-active-context
                #:switch-context)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/pane
                #:pane-buffer
                #:pane-frame)
  (:import-from :yogi/workbench/frame
                #:close-view
                #:frame
                #:mark-views
                #:split-frame
                #:frame-active
                #:frame-layout
                #:frame-views)
  (:documentation "Tests for the state that a context keeps in
YOGI/WORKBENCH/BASKET."))

(in-package :yogi-tests/workbench/contexts)

;;; Code:

(in-suite workbench-suite)

(defclass context-pane (fake-pane) ()
  (:documentation "A fake pane that keeps the buffer it is shown."))

(defmethod show-buffer ((view context-pane) buffer &key focus)
  (declare (ignore focus))
  (setf (pane-buffer view) buffer))

(defclass context-frame (frame) ()
  (:documentation "A frame of panes that draw nothing, which can be split
in two and closed."))

(defvar *baskets* '()
  "The baskets that the panes of the frame under test have.")

(defun make-context-pane ()
  "Return a pane that browses /tmp, with the baskets under test."
  (let ((directory (make-directory-buffer :location "/tmp")))
    (make-instance 'context-pane :directory directory :buffer directory
                                 :baskets *baskets*)))

(defmethod mark-views ((frame context-frame)) nil)

(defmethod split-frame ((frame context-frame))
  (setf (frame-views frame)
        (append (frame-views frame) (list (make-context-pane)))))

(defmethod close-view ((frame context-frame) view)
  (setf (frame-views frame) (remove view (frame-views frame))
        (frame-active frame) (first (frame-views frame))))

(defun make-context-frame ()
  "Return a frame with the one pane."
  (let ((frame (make-instance 'context-frame))
        (pane (make-context-pane)))
    (setf (frame-views frame) (list pane)
          (frame-active frame) pane)
    frame))

(defun text-in (root name)
  "Return a text buffer for the file NAME in the tree ROOT."
  (make-text-buffer (tree-path root name)))

(test a-context-keeps-its-files-and-panes
  "Switching from a context keeps the files it has open, and what the
panes show, and not the files that are in other directories."
  (with-temp-tree (root '(("a" . ("one.txt" "two.txt")) ("b" . ("x.txt"))))
    (let* ((a (tree-path root "a"))
           (basket (make-instance 'contexts))
           (*baskets* (list basket))
           (one (text-in root "a/one.txt"))
           (other (text-in root "b/x.txt"))
           (*buffers* (list one (text-in root "a/two.txt") other))
           (frame (make-context-frame))
           (here (add-context basket "here" :roots (list a)))
           (there (add-context basket "there")))
      (setf (pane-buffer (frame-active frame)) one)
      (activate-context basket here)
      (switch-context frame there)
      (is (equal (list :files (list (tree-path a "one.txt")
                                    (tree-path a "two.txt"))
                       :panes (list (list :file (tree-path a "one.txt")))
                       :active 0)
                 (context-state here)))
      (is (equal "there" (contexts-active basket))))))

(test a-context-brings-back-its-files-and-panes
  "Switching to a context opens the files it had that are closed, splits
the window as it was, shows what each pane showed, and gives the keys to
the pane that had them. A file that is gone is left out, and said."
  (with-temp-tree (root '(("a" . ("one.txt" "two.txt"))))
    (let* ((a (tree-path root "a"))
           (basket (make-instance 'contexts))
           (*baskets* (list basket))
           (*buffers* '())
           (frame (make-context-frame))
           (state (list :files (list (tree-path a "one.txt")
                                     (tree-path a "two.txt")
                                     "/nonexistent/locutus.txt")
                        :panes (list (list :file (tree-path a "one.txt"))
                                     (list :file (tree-path a "two.txt")))
                        :active 1)))
      (is (= 1 (restore-state frame state)))
      (is (= 2 (length (frame-views frame))))
      (is (equal (list (tree-path a "one.txt") (tree-path a "two.txt"))
                 (mapcar (lambda (view)
                           (text-buffer-path (pane-buffer view)))
                         (frame-views frame))))
      (is (eq (second (frame-views frame)) (frame-active frame)))
      (is (= 2 (count-if (lambda (buffer)
                           (and (eq :text (buffer-kind buffer))
                                (text-buffer-path buffer)))
                         *buffers*)))
      (restore-state frame (list :panes (list (list :file
                                                    (tree-path a
                                                               "one.txt")))
                                 :active 0))
      (is (= 1 (length (frame-views frame))))
      (is (equal (tree-path a "one.txt")
                 (text-buffer-path (pane-buffer (frame-active frame))))))))

(test the-active-context-is-kept-when-yogi-is-left-and-comes-back
  "The state of the active context is kept to be saved, and is what the
window shows again when yogi starts and that context is active; with no
active context, the general Dired is kept, and there is nothing to bring
back until it has been."
  (with-temp-tree (root '(("a" . ("one.txt" "two.txt"))))
    (let* ((a (tree-path root "a"))
           (basket (make-instance 'contexts))
           (*baskets* (list basket))
           (*buffers* '())
           (frame (make-context-frame))
           (here (add-context basket "here" :roots (list a))))
      (is (null (restore-active-context frame)))
      (is (getf (save-active-context frame) :panes))
      (activate-context basket here)
      (setf (pane-buffer (frame-active frame))
            (open-file-buffer root "a/two.txt"))
      (save-active-context frame)
      (is (equal (list (tree-path a "two.txt"))
                 (getf (context-state here) :files)))
      (setf *buffers* '()
            (pane-buffer (frame-active frame))
            (make-directory-buffer :location "/tmp"))
      (restore-active-context frame)
      (is (equal (tree-path a "two.txt")
                 (text-buffer-path (pane-buffer (frame-active frame))))))))

(defun open-file-buffer (root name)
  "Return a text buffer for the file NAME in ROOT, that is registered."
  (yogi/core/buffer:register-buffer (text-in root name)))

(test the-title-bar-switcher-lists-the-contexts
  "The switcher says the active context, or Contexts, and lists each
context with the active one marked, a line, how to make one, and under a
line how to pin the open project and take it off."
  (let* ((basket (make-instance 'contexts))
         (*baskets* (list basket))
         (frame (make-context-frame))
         (one (add-context basket "one"))
         (two (add-context basket "two")))
    (declare (ignore one))
    (is (equal "Contexts" (context-switcher-label frame)))
    (activate-context basket two)
    (is (equal "two" (context-switcher-label frame)))
    (let ((items (context-switcher-items frame)))
      (is (equal '("   Dired" "   one" "✓  two" nil "New Context..."
                   "New Project Context" nil "Pin Project"
                   "Remove Project")
                 (mapcar #'car items))))))

(test directories-can-be-added-to-a-context-from-a-menu
  "A menu for a directory offers to put it in the active context, which is
named, and in one that is asked for; with no active context, only the
second; with no contexts in the window, nothing."
  (flet ((items-of (baskets)
           (let* ((*baskets* baskets)
                  (frame (make-context-frame))
                  (view (frame-active frame)))
             (setf (pane-frame view) frame)
             (mapcar #'car (context-add-items view "/tmp")))))
    (is (null (items-of '())))
    (let* ((basket (make-instance 'contexts))
           (made (add-context basket "work")))
      (is (equal '("Add to Context...") (items-of (list basket))))
      (activate-context basket made)
      (is (equal '("Add to work" "Add to Context...")
                 (items-of (list basket)))))))

(test switching-to-the-general-dired-keeps-and-brings-back-its-state
  "Going to a context keeps what the general Dired had open with it, and
going back to it brings that back, as for any context."
  (with-temp-tree (root '(("a" . ("one.txt" "two.txt"))))
    (let* ((a (tree-path root "a"))
           (basket (make-instance 'contexts))
           (*baskets* (list basket))
           (*buffers* '())
           (frame (make-context-frame))
           (dired (contexts-default basket))
           (there (add-context basket "there" :roots (list a))))
      (setf (pane-buffer (frame-active frame))
            (open-file-buffer root "a/one.txt"))
      (switch-context frame there)
      (is (eq there (current-context basket)))
      (is (equal (list :file (tree-path a "one.txt"))
                 (first (getf (context-state dired) :panes))))
      (setf *buffers* '())
      (switch-context frame dired)
      (is (eq dired (current-context basket)))
      (is (null (contexts-active basket)))
      (is (equal (tree-path a "one.txt")
                 (text-buffer-path (pane-buffer (frame-active frame))))))))

(test the-scope-of-a-file-is-the-context-and-the-project
  "A file opened in the places is noted under the context that is there,
and one in Scribe under its project, and the other views have none."
  (let* ((basket (make-instance 'contexts))
         (*baskets* (list basket))
         (frame (make-context-frame)))
    (is (equal "places/Dired" (entry-scope frame "places")))
    (activate-context basket (add-context basket "one"))
    (is (equal "places/one" (entry-scope frame "places")))
    (is (null (entry-scope frame "search")))))

(test switching-shows-the-file-looked-at-last-in-the-scope
  "Showing the last file of the context that is there picks the one of its
files that was looked at last, and leaves the pane when it has none."
  (with-temp-tree (root '(("a" . ("one.txt" "two.txt"))))
    (let* ((basket (make-instance 'contexts))
           (*baskets* (list basket))
           (*buffers* '())
           (frame (make-context-frame))
           (scope (context-scope (contexts-default basket)))
           (one (open-file-buffer root "a/one.txt"))
           (two (open-file-buffer root "a/two.txt")))
      (setf (frame-layout frame) "places")
      (show-last-file frame)
      (is (not (member (pane-buffer (frame-active frame)) (list one two))))
      (note-buffer-entry one scope)
      (note-buffer-entry two scope)
      (note-buffer-viewed two)
      (note-buffer-viewed one)
      (show-last-file frame)
      (is (eq one (pane-buffer (frame-active frame)))))))
