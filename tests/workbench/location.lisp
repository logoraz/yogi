(defpackage :yogi/tests/workbench/location
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane
                #:fake-pane-said
                #:make-fake-pane)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/core/dired
                #:entry-marked-p)
  (:import-from :yogi/workbench/window
                #:pane-directory
                #:pane-entries
                #:refresh-marks)
  (:import-from :yogi/workbench/echelon
                #:ask-choice
                #:ask-in-bar
                #:ask-path)
  (:import-from :yogi/workbench/dired
                #:mark-between)
  (:import-from :yogi/workbench/location
                #:address-text
                #:bar-task-p
                #:begin-bar-task
                #:destination-matches
                #:edit-address
                #:finish-bar-task
                #:show-address
                #:stop-typing)
  (:documentation "Tests for the questions asked in the address bar, and
for the marks of a range, which need no display."))

(in-package :yogi/tests/workbench/location)


(in-suite workbench-suite)


;;; Code:

(defclass bar-pane (fake-pane)
  ((text :initform "" :accessor bar-text
         :documentation "What the address bar holds."))
  (:documentation "A fake pane with an address bar."))

(defmethod refresh-marks ((view fake-pane)) nil)
(defmethod edit-address ((view bar-pane) text)
  (setf (bar-text view) text))
(defmethod address-text ((view bar-pane)) (bar-text view))
(defmethod show-address ((view bar-pane) kind)
  (declare (ignore kind))
  (setf (bar-text view) ""))
(defmethod ask-in-bar ((view bar-pane) question text function
                       &key (kind :directories) choices)
  (begin-bar-task view question text function
                  :kind kind :choices choices))

(defun make-bar-pane ()
  "Return a fake pane with an address bar."
  (let ((view (make-fake-pane)))
    (change-class view 'bar-pane)
    view))

(test ask-path-in-bar
  "A path is asked in the address bar, which holds the hint, and the
answer typed there goes to the function."
  (let ((view (make-bar-pane))
        (got nil))
    (ask-path view "Move 2 items to:" "/tmp/"
              (lambda (text) (setf got text)))
    (is (bar-task-p view))
    (is (string= "/tmp/" (address-text view)))
    (is (string= "Move 2 items to:" (first (fake-pane-said view))))
    (is (finish-bar-task view " /tmp/locutus "))
    (is (string= "/tmp/locutus" got))
    (is (not (bar-task-p view)))))

(test bar-task-cancel
  "An empty answer, or stopping, drops the question and calls nothing."
  (let ((view (make-bar-pane))
        (called nil))
    (begin-bar-task view "Where:" "/tmp/" (lambda (text)
                                           (declare (ignore text))
                                           (setf called t)))
    (finish-bar-task view "  ")
    (is (not called))
    (is (not (bar-task-p view)))
    (begin-bar-task view "Where:" "/tmp/" (lambda (text)
                                           (declare (ignore text))
                                           (setf called t)))
    (stop-typing view)
    (is (not (bar-task-p view)))
    (is (not (finish-bar-task view "/tmp/")))
    (is (not called))))

(test bar-task-error
  "What goes wrong in the function is said, not raised."
  (let ((view (make-bar-pane)))
    (begin-bar-task view "Where:" "/" (lambda (text)
                                        (error "Cannot go to ~A" text)))
    (finish-bar-task view "/nowhere")
    (is (search "Cannot go to /nowhere" (first (fake-pane-said view))))))

(test ask-path-without-bar
  "A pane with no address bar asks at the bottom, as it did."
  (let ((view (make-fake-pane)))
    (ask-path view "Move to:" "/tmp/" (lambda (text) text))
    (is (not (bar-task-p view)))))

(test ask-choice-in-bar-and-without
  "A choice is asked in the address bar when there is one, and answered
with the string, and at the bottom when there is none."
  (let ((view (make-bar-pane))
        (answer nil))
    (ask-choice view "Delete x?" '("Yes" "No")
                (lambda (text) (setf answer text)))
    (is (bar-task-p view))
    (finish-bar-task view "Yes")
    (is (equal "Yes" answer)))
  (let ((view (make-fake-pane)))
    (ask-choice view "Delete x?" '("Yes" "No") (lambda (text) text))
    (is (not (bar-task-p view)))))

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
