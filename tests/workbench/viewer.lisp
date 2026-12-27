(defpackage :yogi-tests/workbench/viewer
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
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:buffer-name
                #:unregister-buffer)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:run-command)
  (:import-from :yogi/core/viewer
                #:find-viewer-buffer
                #:viewer-buffer-path
                #:viewer-buffer-turns
                #:viewer-buffer-version)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/viewer
                #:adjust-viewer
                #:open-entry-as-viewer
                #:reload-viewer)
  (:import-from :yogi/workbench/window
                #:pane-buffer)
  (:documentation "Tests for YOGI/WORKBENCH/VIEWER."))

(in-package :yogi-tests/workbench/viewer)

;;; Code:

(in-suite workbench-suite)

(defvar *adjusted* '()
  "What the fake pane was asked to do to its file, last first.")

(defmethod show-buffer ((view fake-pane) buffer &key focus)
  (declare (ignore focus))
  (setf (pane-buffer view) buffer))

(defmethod adjust-viewer ((view fake-pane) action)
  (push action *adjusted*))

(defmethod reload-viewer ((view fake-pane))
  (push :reload *adjusted*))

(defparameter *spec* '("a.png" "b.png" "c.txt")
  "A folder with two images and a text.")

(defun entry-of (path)
  "Return an entry for the file at PATH."
  (make-entry :name (subseq path (1+ (position #\/ path :from-end t)))
              :path path))

(test the-keys-of-the-viewer-are-bound
  "The keys that zoom, fit, turn, step and quit are bound in :VIEWER."
  (dolist (pair '(("+" . :viewer-zoom-in) ("-" . :viewer-zoom-out)
                  ("0" . :viewer-fit) ("1" . :viewer-actual)
                  ("r" . :viewer-turn-right) ("R" . :viewer-turn-left)
                  ("n" . :viewer-next) ("p" . :viewer-previous)
                  ("q" . :viewer-quit)))
    (is (eq (cdr pair) (lookup-key :viewer (list (car pair)))))))

(test an-image-is-opened-in-the-pane
  "An image entry is opened as a viewer buffer in the pane, which comes to
show it, and a text, or a folder, is left alone."
  (with-temp-tree (root *spec*)
    (let ((view (make-fake-pane))
          (path (tree-path root "a.png")))
      (is (open-entry-as-viewer view (entry-of path)))
      (let ((buffer (pane-buffer view)))
        (unwind-protect
             (progn
               (is (equal path (viewer-buffer-path buffer)))
               (is (eq buffer (find-viewer-buffer path))))
          (unregister-buffer buffer)))
      (is (null (open-entry-as-viewer
                 view (entry-of (tree-path root "c.txt"))))))))

(test the-keys-do-their-commands-on-the-pane
  "The commands zoom and fit through the pane, turn the buffer and draw
it again, and step to the next file in the folder and back."
  (with-temp-tree (root *spec*)
    (let ((view (make-fake-pane))
          (*adjusted* '()))
      (open-entry-as-viewer view (entry-of (tree-path root "a.png")))
      (let ((buffer (pane-buffer view)))
        (unwind-protect
             (progn
               (run-command :viewer-zoom-in view)
               (run-command :viewer-fit view)
               (is (equal '(:fit :zoom-in) *adjusted*))
               (run-command :viewer-turn-right view)
               (is (= 1 (viewer-buffer-turns buffer)))
               (is (eq :reload (first *adjusted*)))
               (let ((version (viewer-buffer-version buffer)))
                 (run-command :viewer-next view)
                 (is (equal (tree-path root "b.png")
                            (viewer-buffer-path buffer)))
                 (is (equal "b.png" (buffer-name buffer)))
                 (is (= (1+ version) (viewer-buffer-version buffer)))
                 (is (= 0 (viewer-buffer-turns buffer)))
                 (run-command :viewer-previous view)
                 (is (equal (tree-path root "a.png")
                            (viewer-buffer-path buffer)))))
          (unregister-buffer buffer))))))
