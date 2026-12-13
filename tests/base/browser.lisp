(defpackage :yogi/tests/base/browser
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/files
                #:entry
                #:entry-name
                #:make-entry
                #:unreadable-directory)
  (:import-from :yogi/base/history
                #:history-current
                #:history-outline
                #:make-history
                #:node-path)
  (:import-from :yogi/base/browser
                #:browser-entries
                #:browser-location
                #:can-go-back-p
                #:can-go-forward-p
                #:can-go-up-p
                #:go-back
                #:browser-history
                #:browser-marks
                #:call-with-listing
                #:entry-marked-p
                #:go-forward
                #:go-to-place
                #:go-up
                #:invert-marks
                #:make-browser
                #:mark-entry
                #:marked-entries
                #:navigate
                #:open-entry
                #:open-file
                #:refresh
                #:toggle-hidden
                #:toggle-mark
                #:unmark-all
                #:unmark-entry)
  (:documentation "Tests for YOGI/BASE/BROWSER."))

(in-package :yogi/tests/base/browser)

(in-suite base-suite)


;;; Code:

(defparameter *spec*
  '(("one" "a.txt" ".dot") ("two" ("deep")) "top.txt")
  "A directory with two directories in it, one of them in turn holding
another, and a file.")

(defun names (browser)
  "Return the names of the entries of BROWSER."
  (mapcar #'entry-name (browser-entries browser)))

(test make-browser
  "A browser starts where it is told, with nothing to go back to."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root)))
      (is (string= root (browser-location browser)))
      (is (equal '("one" "two" "top.txt") (names browser)))
      (is (not (can-go-back-p browser)))
      (is (not (can-go-forward-p browser)))
      (is (can-go-up-p browser)))))

(test navigate-back-forward
  "Back and forward walk the history in both directions."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (is (equal '("a.txt") (names browser)))
      (navigate browser two)
      (is (string= two (browser-location browser)))
      (go-back browser)
      (is (string= one (browser-location browser)))
      (is (can-go-forward-p browser))
      (go-back browser)
      (is (string= root (browser-location browser)))
      (is (not (can-go-back-p browser)))
      (go-forward browser)
      (go-forward browser)
      (is (string= two (browser-location browser)))
      (is (not (can-go-forward-p browser))))))

(test navigate-forgets-forward
  "A new move drops the places that going back had left."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root)))
      (navigate browser (tree-path root "one"))
      (go-back browser)
      (navigate browser (tree-path root "two"))
      (is (not (can-go-forward-p browser))))))

(test navigate-same-place
  "Going where the browser already is adds nothing to the history."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root)))
      (navigate browser (format nil "~A/" root))
      (is (not (can-go-back-p browser))))))

(test go-up
  "Up goes to the parent, and stops at the root."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location (tree-path root "two" "deep"))))
      (go-up browser)
      (is (string= (tree-path root "two") (browser-location browser)))
      (is (can-go-back-p browser))))
  (let ((browser (make-browser :location "/")))
    (is (not (can-go-up-p browser)))
    (go-up browser)
    (is (string= "/" (browser-location browser)))
    (is (not (can-go-back-p browser)))))

(test failed-move-changes-nothing
  "A directory that cannot be read leaves the browser where it was."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root)))
      (signals unreadable-directory
        (navigate browser (tree-path root "missing")))
      (is (string= root (browser-location browser)))
      (is (equal '("one" "two" "top.txt") (names browser)))
      (is (not (can-go-back-p browser))))))

(test toggle-hidden
  "Toggling shows the dot files, and toggling again hides them."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location (tree-path root "one"))))
      (is (equal '("a.txt") (names browser)))
      (toggle-hidden browser)
      (is (equal '(".dot" "a.txt") (sort (names browser) #'string<)))
      (toggle-hidden browser)
      (is (equal '("a.txt") (names browser))))))

(test refresh
  "Refresh sees what changed on disk."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location (tree-path root "one"))))
      (with-open-file (out (tree-path root "one" "new.txt")
                           :direction :output)
        (write-string "x" out))
      (is (equal '("a.txt") (names browser)))
      (refresh browser)
      (is (equal '("a.txt" "new.txt") (names browser))))))

(defun places (browser)
  "Return the paths of the places in the history of BROWSER, as an outline
of (DEPTH . PATH) pairs."
  (mapcar (lambda (pair) (cons (car pair) (node-path (cdr pair))))
          (history-outline (browser-history browser))))

(test navigate-keeps-branches
  "A move after going back starts a branch, and the old way stays."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (go-back browser)
      (navigate browser two)
      (is (equal (list (cons 0 root) (cons 1 one) (cons 1 two))
                 (places browser)))
      (go-to-place browser
                   (cdr (second (history-outline (browser-history browser)))))
      (is (string= one (browser-location browser)))
      (is (equal '("a.txt") (names browser)))
      (go-back browser)
      (go-forward browser)
      (is (string= one (browser-location browser))))))

(test go-to-place-unreadable
  "A place that cannot be read is not gone to."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (one (tree-path root "one")))
      (navigate browser one)
      (go-back browser)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname one)
                                  :validate t)
      (signals unreadable-directory (go-forward browser))
      (is (string= root (browser-location browser)))
      (is (can-go-forward-p browser)))))

(test go-back-passes-over-unreadable
  "Back skips a place that is gone and lands on the one before it."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (navigate browser two)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname one)
                                  :validate t)
      (go-back browser)
      (is (string= root (browser-location browser)))
      (is (not (can-go-back-p browser))))))

(test make-browser-carries-on-history
  "A given history goes on from where it left off."
  (with-temp-tree (root *spec*)
    (let* ((one (tree-path root "one"))
           (history (make-history one))
           (browser (make-browser :location root :history history)))
      (is (eq history (browser-history browser)))
      (is (equal (list (cons 0 one) (cons 1 root)) (places browser)))
      (go-back browser)
      (is (string= one (browser-location browser))))))

(test make-browser-unreadable-keeps-history
  "A start that cannot be read leaves the given history alone."
  (with-temp-tree (root *spec*)
    (let ((history (make-history root)))
      (signals unreadable-directory
        (make-browser :location (tree-path root "missing")
                      :history history))
      (is (string= root (node-path (history-current history))))
      (is (equal (list (cons 0 root))
                 (mapcar (lambda (pair)
                           (cons (car pair) (node-path (cdr pair))))
                         (history-outline history)))))))

(defun entry-named (browser name)
  "Return the entry of BROWSER called NAME."
  (find name (browser-entries browser) :key #'entry-name :test #'string=))

(defun marked-names (browser)
  "Return the names of the marked entries of BROWSER."
  (mapcar #'entry-name (marked-entries browser)))

(test marks
  "Marks are set, taken off, toggled and inverted."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-browser :location root))
           (one (entry-named browser "one"))
           (top (entry-named browser "top.txt")))
      (is (null (marked-entries browser)))
      (mark-entry browser top)
      (mark-entry browser top)
      (mark-entry browser one)
      (is (equal '("one" "top.txt") (marked-names browser)))
      (is (entry-marked-p browser one))
      (unmark-entry browser one)
      (is (not (entry-marked-p browser one)))
      (toggle-mark browser one)
      (toggle-mark browser top)
      (is (equal '("one") (marked-names browser)))
      (invert-marks browser)
      (is (equal '("two" "top.txt") (marked-names browser)))
      (unmark-all browser)
      (is (null (browser-marks browser))))))

(test marks-follow-the-place
  "Marks are dropped when the place changes, and kept on a reload for
the entries that are still there."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root)))
      (mark-entry browser (entry-named browser "one"))
      (mark-entry browser (entry-named browser "top.txt"))
      (refresh browser)
      (is (equal '("one" "top.txt") (marked-names browser)))
      (delete-file (tree-path root "top.txt"))
      (refresh browser)
      (is (equal '("one") (marked-names browser)))
      (navigate browser (tree-path root "two"))
      (is (null (browser-marks browser)))
      (go-back browser)
      (is (null (marked-entries browser))))))

(defvar *opened* '()
  "The names OPEN-FILE was asked to open, latest first.")

(defstruct (recording-entry (:include entry) (:copier nil))
  "An entry whose OPEN-FILE records the name instead of starting a
program.")

(defmethod open-file ((entry recording-entry))
  (push (entry-name entry) *opened*))

(test open-entry
  "A directory is entered; anything else goes to OPEN-FILE."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-browser :location root))
           (dir (find "one" (browser-entries browser)
                      :key #'entry-name :test #'string=))
           (file (make-recording-entry :name "top.txt"
                                       :path (tree-path root "top.txt")))
           (*opened* '()))
      (open-entry browser file)
      (is (equal '("top.txt") *opened*))
      (is (string= root (browser-location browser)))
      (open-entry browser dir)
      (is (equal '("top.txt") *opened*))
      (is (string= (tree-path root "one") (browser-location browser))))))

(test listing-made-ahead-is-used
  "A listing made ahead of time is what the browser takes, once it goes
to that place, and another place is listed as always."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (fake (list (make-entry :name "made-up"
                                  :path (tree-path root "one" "made-up")))))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda () (navigate browser (tree-path root "one"))))
      (is (equal '("made-up") (names browser)))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda () (navigate browser (tree-path root "two"))))
      (is (equal '("deep") (names browser))))))

(test listing-made-ahead-must-agree-on-hidden
  "A listing made without the hidden entries is not used to show them."
  (with-temp-tree (root *spec*)
    (let ((browser (make-browser :location root))
          (fake (list (make-entry :name "made-up"
                                  :path (tree-path root "one" "made-up")))))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda ()
                           (navigate browser (tree-path root "one"))
                           (toggle-hidden browser)))
      (is (equal '(".dot" "a.txt") (names browser))))))
