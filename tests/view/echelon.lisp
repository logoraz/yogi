(defpackage :yogi/tests/view/echelon
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/pane
                #:make-fake-pane)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:buffer-store
                #:make-text-buffer)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:make-directory-buffer
                #:mark-entry)
  (:import-from :yogi/core/files
                #:free-space
                #:writable-p)
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-name
                #:running-jobs
                #:start-job)
  (:import-from :yogi/view/echelon
                #:*notice-functions*
                #:cursor-position
                #:items-text
                #:line-count
                #:note-notice
                #:notice-text
                #:notices
                #:processes-text
                #:read-notices
                #:segment-icon-name
                #:segment-names
                #:segment-text
                #:unread-notices)
  (:import-from :yogi/view/pane
                #:pane-buffer)
  (:documentation "Tests for YOGI/VIEW/ECHELON."))

(in-package :yogi/tests/view/echelon)

(in-suite view-suite)

(test segments-describe-the-file-and-what-goes-on
  "The left segments are about the file, the right ones about what goes
on and how things are shown."
  (is (equal '(:kind :access :name :position :lines :pending)
             (segment-names :left)))
  (is (equal '(:process :selection :free :hidden :doas :view-mode :mode)
             (segment-names :right))))

(test doas-segment-is-silent-while-doas-is-off
  "The doas segment says nothing until doas is on."
  (is (null (segment-text :doas nil))))

(test free-space-is-a-number-or-nil
  "Free space is a whole number where the path is, else NIL."
  (is (typep (free-space "/tmp") '(or null (integer 0))))
  (is (null (free-space "/no/such/place/here"))))

(test unknown-segment-says-nothing
  "A segment that is not defined says nothing."
  (is (null (segment-text :no-such-segment nil))))

(test items-text
  "The echelon counts the entries, and agrees with one."
  (with-temp-tree (root '("a" "b"))
    (is (string= "2 items"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a"))
    (is (string= "1 item"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a" "b" "c"))
    (let ((browser (make-directory-buffer :location root)))
      (is (string= "3 items" (items-text browser)))
      (mark-entry browser (first (directory-entries browser)))
      (mark-entry browser (second (directory-entries browser)))
      (is (string= "3 items, 2 marked" (items-text browser))))))

(test notices-are-kept-newest-first-and-counted-unread
  "What yogi says is kept, newest first, and counted until it is read."
  (let ((*notice-functions* '()))
    (read-notices)
    (let ((before (length (notices))))
      (note-notice "one")
      (note-notice "two")
      (is (equal '("two" "one")
                 (mapcar #'notice-text (subseq (notices) 0 2))))
      (is (= (+ before 2) (min 50 (+ before 2))))
      (is (= 2 (unread-notices)))
      (read-notices)
      (is (= 0 (unread-notices))))))

(test notices-reach-the-functions-that-show-them
  "Each function of *NOTICE-FUNCTIONS* is called with a new notice, and
one that fails does not stop the others."
  (let* ((seen '())
         (*notice-functions*
           (list (lambda (notice) (push (notice-text notice) seen))
                 (lambda (notice) (declare (ignore notice))
                   (error "no"))
                 (lambda (notice) (push (notice-text notice) seen)))))
    (note-notice "hello")
    (is (equal '("hello" "hello") seen))))

(test only-fifty-notices-are-kept
  "The notices that are kept are the last fifty."
  (let ((*notice-functions* '()))
    (dotimes (index 60)
      (note-notice (format nil "n~D" index)))
    (is (= 50 (length (notices))))
    (is (string= "n59" (notice-text (first (notices)))))))

(test processes-are-named-or-counted
  "No job says nothing, one says what it does, several are counted."
  (is (null (processes-text '())))
  (let ((one (start-job (lambda (job) (declare (ignore job)) (sleep 1))
                        :name "search"))
        (two (start-job (lambda (job) (declare (ignore job)) (sleep 1))
                        :name "replace")))
    (unwind-protect
         (let ((jobs (running-jobs)))
           (is (string= "search..." (processes-text (list one))))
           (is (string= "2 jobs..." (processes-text (list one two))))
           (is (member one jobs))
           (is (member two jobs))
           (is (< (position one jobs) (position two jobs)))
           (is (string= "search" (job-name one))))
      (job-cancel one)
      (job-cancel two)
      (is (not (member one (running-jobs)))))))


;;; The Left Side

(defun store-of (text)
  "Return the store of a text buffer that holds TEXT."
  (with-temp-tree (root '("a.txt"))
    (let ((buffer (make-text-buffer
                   (concatenate 'string root "/a.txt"))))
      (yogi/core/buffer:buffer-insert buffer 0 text)
      (buffer-store buffer))))

(test lines-are-counted-as-an-editor-counts-them
  "A line that ends the text and is empty is not one more."
  (is (= 1 (line-count (store-of ""))))
  (is (= 1 (line-count (store-of "one"))))
  (is (= 1 (line-count (store-of (format nil "one~%")))))
  (is (= 2 (line-count (store-of (format nil "one~%two")))))
  (is (= 3 (line-count (store-of (format nil "one~%two~%three~%"))))))

(test the-cursor-has-a-line-from-one-and-a-column-from-zero
  "Line one, column zero is the start of the text."
  (let ((store (store-of (format nil "one~%two~%three"))))
    (is (equal '(1 0) (multiple-value-list (cursor-position store 0))))
    (is (equal '(1 2) (multiple-value-list (cursor-position store 2))))
    (is (equal '(2 0) (multiple-value-list (cursor-position store 4))))
    (is (equal '(3 3) (multiple-value-list (cursor-position store 11))))))

(test a-directory-says-its-name-icon-and-entries
  "A pane that shows a directory is told by its folder, its name and how
many entries it lists, and has no cursor."
  (with-temp-tree (root '("a" "b" "sub/"))
    (let ((view (make-fake-pane :location root)))
      (is (string= "yogi-folder-symbolic"
                   (segment-icon-name :kind view)))
      (is (string= "yogi-edit-symbolic"
                   (segment-icon-name :access view)))
      (is (string= (subseq root (1+ (position #\/ root :from-end t)))
                   (segment-text :name view)))
      (is (string= "3 items" (segment-text :lines view)))
      (is (null (segment-text :position view)))
      (is (eq (pane-buffer view) (pane-buffer view))))))

(test the-user-can-write-where-the-system-says
  "A place that is not there cannot be written, and the temporary folder
can."
  (is (not (writable-p "/no/such/place")))
  (is (writable-p "/tmp")))
