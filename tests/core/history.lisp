(defpackage :yogi-tests/core/history
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/history
                #:can-step-back-p
                #:can-step-forward-p
                #:history-current
                #:history-outline
                #:history-root
                #:history-size
                #:history-test
                #:jump-to
                #:load-history
                #:make-history
                #:node-active
                #:node-value
                #:prune-history
                #:recent-values
                #:save-history
                #:step-back
                #:step-forward
                #:visit)
  (:documentation "Tests for YOGI/CORE/HISTORY."))

(in-package :yogi-tests/core/history)

;;; Code:

(in-suite core-suite)


;;; Code:

(defun here (history)
  "Return the path of the current place of HISTORY."
  (node-value (history-current history)))

(defun outline (history)
  "Return the outline of HISTORY as (DEPTH . PATH) pairs."
  (mapcar (lambda (pair) (cons (car pair) (node-value (cdr pair))))
          (history-outline history)))

(defun find-node (history path)
  "Return the place of HISTORY with PATH."
  (cdr (find path (history-outline history)
             :key (lambda (pair) (node-value (cdr pair)))
             :test #'string=)))

(test new-history
  "A new history holds one place, with nowhere to go."
  (let ((history (make-history "/a")))
    (is (string= "/a" (here history)))
    (is (not (can-step-back-p history)))
    (is (not (can-step-forward-p history)))))

(test recent-places
  "The recent places are the way taken, the last first, each once."
  (let ((history (make-history "/a")))
    (visit history "/a/b")
    (visit history "/a/b/c")
    (visit history "/a/b")
    (is (equal '("/a/b" "/a/b/c" "/a")
               (recent-values history 9)))
    (is (equal '("/a/b" "/a/b/c") (recent-values history 2)))))

(test visit-step
  "Stepping back and forward walks the way that was taken."
  (let ((history (make-history "/a")))
    (visit history "/a/b")
    (visit history "/a/b/c")
    (is (string= "/a/b/c" (here history)))
    (step-back history)
    (step-back history)
    (is (string= "/a" (here history)))
    (is (not (can-step-back-p history)))
    (step-forward history)
    (step-forward history)
    (is (string= "/a/b/c" (here history)))
    (is (not (can-step-forward-p history)))))

(test visit-same-place
  "Going where one is, or the way one went before, adds nothing."
  (let ((history (make-history "/a")))
    (visit history "/a")
    (is (equal '((0 . "/a")) (outline history)))
    (visit history "/b")
    (step-back history)
    (visit history "/b")
    (is (equal '((0 . "/a") (1 . "/b")) (outline history)))
    (is (string= "/b" (here history)))))

(test branches-are-kept
  "Going somewhere new after stepping back starts a branch."
  (let ((history (make-history "/a")))
    (visit history "/b")
    (step-back history)
    (visit history "/c")
    (is (not (can-step-forward-p history)))
    (is (equal '((0 . "/a") (1 . "/b") (1 . "/c")) (outline history)))
    (step-back history)
    (is (string= "/c" (node-value
                       (history-current (step-forward history)))))))

(test jump-to
  "A jump makes its branch the one that going forward leads along."
  (let ((history (make-history "/a")))
    (visit history "/b")
    (visit history "/b/x")
    (step-back history)
    (step-back history)
    (visit history "/c")
    (jump-to history (find-node history "/b/x"))
    (is (string= "/b/x" (here history)))
    (step-back history)
    (step-back history)
    (step-forward history)
    (is (string= "/b" (here history)))
    (step-forward history)
    (is (string= "/b/x" (here history)))))

(test jump-to-foreign-place
  "A place from another history cannot be jumped to."
  (let ((history (make-history "/a"))
        (other (make-history "/a")))
    (signals error (jump-to history (history-root other)))
    (is (string= "/a" (here history)))))

(test outline-order
  "The outline lists a place before what was reached from it."
  (let ((history (make-history "/a")))
    (visit history "/b")
    (visit history "/b/x")
    (step-back history)
    (step-back history)
    (visit history "/c")
    (is (equal '((0 . "/a") (1 . "/b") (2 . "/b/x") (1 . "/c"))
               (outline history)))))

(defparameter *odd-paths*
  (list "/with \"quotes\"" "/back\\slash"
        (format nil "/tab~Chere" #\Tab)
        (format nil "/caf~C ~C" (code-char #xe9) (code-char #x4e2d))
        "/(parens) ;semi")
  "Names that need care when written out and read back.")

(test save-and-load
  "A saved history comes back with its tree, its branches and its place."
  (with-temp-tree (root '())
    (let ((history (make-history "/a"))
          (file (tree-path root "new" "history.sexp")))
      (visit history "/b")
      (visit history "/b/x")
      (step-back history)
      (step-back history)
      (visit history "/c")
      (visit history "/c/y")
      (dolist (path *odd-paths*)
        (visit history path))
      (step-back history)
      (save-history history file)
      (let ((loaded (load-history file)))
        (is (equal (outline history) (outline loaded)))
        (is (string= (here history) (here loaded)))
        (is (can-step-forward-p loaded))
        (is (can-step-back-p loaded))
        (step-forward loaded)
        (is (string= (first (last *odd-paths*)) (here loaded)))
        (jump-to loaded (find-node loaded "/b/x"))
        (step-back loaded)
        (step-back loaded)
        (step-forward loaded)
        (is (string= "/b" (here loaded)))))))

(defun file-text (file)
  "Return the text of FILE."
  (with-open-file (in file :external-format :utf-8)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(test saved-file-is-plain
  "The file shows paths as plain strings, as a person would write them."
  (with-temp-tree (root '())
    (let ((history (make-history (coerce "/a" 'simple-base-string)))
          (file (tree-path root "history.sexp")))
      (visit history "/a/b")
      (save-history history file)
      (is (equal (format nil "~{~A~%~}"
                         '("(:yogi-history"
                           " :version 2"
                           " :current (0)"
                           " :tree"
                           " (:value \"/a\" :active 0"
                           "  :children"
                           "  ((:value \"/a/b\"))))"))
                 (file-text file))))))

(test save-leaves-no-part-file
  "Saving twice replaces the file and leaves nothing else behind."
  (with-temp-tree (root '())
    (let ((history (make-history "/a"))
          (file (tree-path root "history.sexp")))
      (save-history history file)
      (visit history "/b")
      (save-history history file)
      (is (probe-file file))
      (is (not (probe-file (concatenate 'string file ".part"))))
      (is (string= "/b" (here (load-history file)))))))

(test load-bad-file
  "A missing file, and one that holds no history, give NIL."
  (with-temp-tree (root '(("empty" . "")
                          ("junk" . "(((")
                          ("other" . "(:something-else :version 1)")
                          ("path" . "(:yogi-history :version 1 :current ()
                                      :tree (:path 5))")
                          ("route" . "(:yogi-history :version 1 :current (3)
                                       :tree (:path \"/a\"))")))
    (dolist (name '("missing" "empty" "junk" "other" "path" "route"))
      (is (null (load-history (tree-path root name)))))))

(defvar *evaluated* nil
  "Set to true if reading a history file ran code.")

(defparameter *evil*
  "#.(setf yogi-tests/core/history::*evaluated* t)"
  "File text that would run code if it were read with the reader's
#. syntax on.")

(test load-does-not-evaluate
  "Reading a history never runs code in the file."
  (with-temp-tree (root (list (cons "evil" *evil*)))
    (let ((*evaluated* nil))
      (is (null (load-history (tree-path root "evil"))))
      (is (not *evaluated*)))))

(defun walk (history paths)
  "Visit each of PATHS in turn from the current place of HISTORY."
  (dolist (path paths history)
    (visit history path)))

(test prune-keeps-small-history
  "A history within the limit is left as it is."
  (let ((history (walk (make-history "/a") '("/b" "/c"))))
    (prune-history history 3)
    (is (= 3 (history-size history)))))

(test prune-drops-oldest-leaves
  "The oldest branch is cut from its tip first, never the way to here."
  (let ((history (make-history "/a")))
    (walk history '("/b" "/c"))
    (step-back history)
    (step-back history)
    (walk history '("/d" "/e"))
    (prune-history history 3)
    (is (= 3 (history-size history)))
    (is (string= "/e" (here history)))
    (is (equal '("/a" "/d" "/e")
               (mapcar (lambda (item) (node-value (cdr item)))
                       (history-outline history))))))

(test prune-keeps-the-way-forward
  "Places that going forward leads through are not dropped."
  (let ((history (walk (make-history "/a") '("/b" "/c" "/d"))))
    (step-back history)
    (step-back history)
    (prune-history history 1)
    (is (= 4 (history-size history)))
    (step-forward history)
    (step-forward history)
    (is (string= "/d" (here history)))))

(test prune-fixes-the-active-child
  "A parent that loses its active child goes forward to another."
  (let ((history (make-history "/a")))
    (walk history '("/b"))
    (step-back history)
    (walk history '("/c"))
    (step-back history)
    (step-forward history)
    (is (string= "/c" (here history)))
    (prune-history history 2)
    (step-back history)
    (is (string= "/a" (here history)))
    (is (= 2 (history-size history)))
    (is (can-step-forward-p history))))

(test a-history-holds-any-value-and-compares-with-its-test
  "A history of values that are not paths takes its own test for what is
the same place, so with EQ two equal lists are two places."
  (let ((history (make-history (list 1) :test #'eq))
        (again (list 2)))
    (visit history again)
    (visit history again)
    (visit history (list 2))
    (is (= 3 (history-size history)))
    (is (eq #'eq (history-test history)))
    (is (eq again (node-value (node-active (history-root history)))))
    (let ((equal-history (make-history (list 1))))
      (visit equal-history (list 2))
      (visit equal-history (list 2))
      (is (= 2 (history-size equal-history))))))

(test a-saved-history-of-other-values-is-printed-and-read-back
  "Values are written by a printer and made again by a reader."
  (with-temp-tree (root '())
    (let ((history (make-history 1))
          (file (tree-path root "numbers.sexp")))
      (visit history 2)
      (visit history 3)
      (save-history history file :printer #'1+)
      (let ((loaded (load-history file :reader #'1- :test #'eql)))
        (is (equal '(1 2 3)
                   (mapcar (lambda (pair) (node-value (cdr pair)))
                           (history-outline loaded))))
        (is (eq #'eql (history-test loaded)))
        (is (eql 3 (node-value (history-current loaded))))))))

(test a-file-of-the-first-version-is-still-read
  "A history written before values were any, with :PATH, loads."
  (with-temp-tree (root '(("old" . "(:yogi-history :version 1 :current (0)
 :tree (:path \"/a\" :active 0 :children ((:path \"/a/b\"))))")))
    (let ((history (load-history (tree-path root "old"))))
      (is (string= "/a/b" (here history)))
      (is (can-step-back-p history)))))
