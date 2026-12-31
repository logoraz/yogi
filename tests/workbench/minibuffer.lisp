(defpackage :yogi-tests/workbench/minibuffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-said
                #:make-fake-pane)
  (:import-from :yogi-tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/core/dired
                #:entry-marked-p)
  (:import-from :yogi/workbench/pane
                #:pane-directory
                #:pane-entries
                #:refresh-marks)
  (:import-from :yogi/workbench/dired
                #:mark-between)
  (:import-from :yogi/workbench/minibuffer
                #:minibuffer-text
                #:minibuffer-task-p
                #:begin-minibuffer-task
                #:destination-matches
                #:edit-minibuffer
                #:finish-minibuffer-task
                #:show-minibuffer
                #:stop-typing)
  (:import-from :yogi/workbench/prompt
                #:ask-choice
                #:ask-in-minibuffer
                #:ask-path)
  (:documentation "Tests for the questions asked in the minibuffer, and
for the marks of a range, which need no display."))

(in-package :yogi-tests/workbench/minibuffer)


(in-suite workbench-suite)


;;; Code:

(defclass bar-pane (fake-pane)
  ((text :initform "" :accessor bar-text
         :documentation "What the minibuffer holds."))
  (:documentation "A fake pane with a minibuffer."))

(defmethod refresh-marks ((view fake-pane)) nil)
(defmethod edit-minibuffer ((view bar-pane) text)
  (setf (bar-text view) text))
(defmethod minibuffer-text ((view bar-pane)) (bar-text view))
(defmethod show-minibuffer ((view bar-pane) kind)
  (declare (ignore kind))
  (setf (bar-text view) ""))
(defmethod ask-in-minibuffer ((view bar-pane) question text function
                       &key (kind :directories) choices)
  (begin-minibuffer-task view question text function
                  :kind kind :choices choices))

(defun make-bar-pane ()
  "Return a fake pane with a minibuffer."
  (let ((view (make-fake-pane)))
    (change-class view 'bar-pane)
    view))

(test ask-path-in-bar
  "A path is asked in the minibuffer, which holds the hint, and the
answer typed there goes to the function."
  (let ((view (make-bar-pane))
        (got nil))
    (ask-path view "Move 2 items to:" "/tmp/"
              (lambda (text) (setf got text)))
    (is (minibuffer-task-p view))
    (is (string= "/tmp/" (minibuffer-text view)))
    (is (string= "Move 2 items to:" (first (fake-pane-said view))))
    (is (finish-minibuffer-task view " /tmp/locutus "))
    (is (string= "/tmp/locutus" got))
    (is (not (minibuffer-task-p view)))))

(test minibuffer-task-cancel
  "An empty answer, or stopping, drops the question and calls nothing."
  (let ((view (make-bar-pane))
        (called nil))
    (begin-minibuffer-task view "Where:" "/tmp/" (lambda (text)
                                           (declare (ignore text))
                                           (setf called t)))
    (finish-minibuffer-task view "  ")
    (is (not called))
    (is (not (minibuffer-task-p view)))
    (begin-minibuffer-task view "Where:" "/tmp/" (lambda (text)
                                           (declare (ignore text))
                                           (setf called t)))
    (stop-typing view)
    (is (not (minibuffer-task-p view)))
    (is (not (finish-minibuffer-task view "/tmp/")))
    (is (not called))))

(test minibuffer-task-error
  "What goes wrong in the function is said, not raised."
  (let ((view (make-bar-pane)))
    (begin-minibuffer-task view "Where:" "/" (lambda (text)
                                        (error "Cannot go to ~A" text)))
    (finish-minibuffer-task view "/nowhere")
    (is (search "Cannot go to /nowhere" (first (fake-pane-said view))))))

(test ask-path-without-bar
  "A pane with no minibuffer asks at the bottom, as it did."
  (let ((view (make-fake-pane)))
    (ask-path view "Move to:" "/tmp/" (lambda (text) text))
    (is (not (minibuffer-task-p view)))))

(test ask-choice-in-bar-and-without
  "A choice is asked in the minibuffer when there is one, and answered
with the string, and at the bottom when there is none."
  (let ((view (make-bar-pane))
        (answer nil))
    (ask-choice view "Delete x?" '("Yes" "No")
                (lambda (text) (setf answer text)))
    (is (minibuffer-task-p view))
    (finish-minibuffer-task view "Yes")
    (is (equal "Yes" answer)))
  (let ((view (make-fake-pane)))
    (ask-choice view "Delete x?" '("Yes" "No") (lambda (text) text))
    (is (not (minibuffer-task-p view)))))

(test destination-matches
  "The folders below the typed place are listed, fuzzy matched on the
end of what is typed, and files are left out."
  (with-temp-tree (root '(("alpha" . ("x.txt")) ("beta" . ("y.txt"))
                          ("alps" . ()) "file.txt"))
    (let ((text (format nil "~A/" root)))
      (multiple-value-bind (head matches) (destination-matches text "/")
        (is (string= text head))
        (is (equal '("alpha" "alps" "beta") (mapcar #'first matches))))
      (multiple-value-bind (head matches)
          (destination-matches (format nil "~Aal" text) "/")
        (is (string= text head))
        (is (equal '("alpha" "alps") (sort (mapcar #'first matches)
                                           #'string<)))
        (is (every #'second matches)))
      (is (null (nth-value 1 (destination-matches
                              (format nil "~Azzz" text) "/")))))))

(test mark-between
  "A range of entries is marked, whichever end comes first, and the
marks that were there stay."
  (let* ((view (make-fake-pane))
         (names '("a" "b" "c" "d" "e"))
         (entries (mapcar (lambda (name)
                            (make-entry :name name
                                        :path (format nil "/tmp/~A" name)))
                          names)))
    (setf (pane-entries view) (coerce entries 'vector))
    (mark-between view (first entries) (first entries))
    (mark-between view (fourth entries) (second entries))
    (is (equal '(t t t t nil)
               (mapcar (lambda (entry)
                         (and (entry-marked-p (pane-directory view) entry)
                              t))
                       entries)))))
