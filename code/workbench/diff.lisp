(defpackage :yogi/workbench/diff
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:find-text-buffer)
  (:import-from :yogi/core/diff
                #:diff-buffer-path
                #:diff-buffer-rows
                #:diff-row-target-line
                #:open-diff-buffer)
  (:import-from :yogi/core/basket
                #:item-action
                #:item-buttons)
  (:import-from :yogi/core/commits
                #:commit-files
                #:commit-item
                #:commit-item-commit
                #:commit-item-owner
                #:commit-item-root)
  (:import-from :yogi/core/yogit
                #:make-change-item
                #:change-item
                #:change-item-change
                #:change-item-root)
  (:import-from :yogi/workbench/buffer
                #:forget-editor
                #:line-offset
                #:open-text-file
                #:show-buffer)
  (:import-from :yogi/workbench/editor
                #:place-point)
  (:import-from :yogi/workbench/pane
                #:call-later
                #:pane-editors
                #:say-pane)
  (:import-from :yogi/workbench/frame
                #:alert
                #:frame-active
                #:frame-views)
  (:export #:show-change-diff
           #:open-diff-line)
  (:documentation "What Yogit does with the difference of a change: a row
of the changes opens it, in the active pane, as a buffer of its own, and
a double click on a line of it goes to that line of the file, in the
buffer that edits the file. The difference stays among the open buffers,
so the pane can go back to it."))

(in-package :yogi/workbench/diff)

;;; Code:

(defun show-change-diff (frame item)
  "Show the difference of the change of ITEM, a row of Yogit, in the
active pane of FRAME. When it is open already it is read again from git,
and the panes that show it draw it again."
  (let ((view (frame-active frame)))
    (multiple-value-bind (buffer new-p)
        (open-diff-buffer (change-item-root item)
                          (change-item-change item))
      (unless new-p
        (dolist (pane (frame-views frame))
          (forget-editor pane buffer)))
      (show-buffer view buffer))))

(defmethod item-action ((item change-item))
  (list :call (lambda (frame) (show-change-diff frame item))))

(defmethod item-buttons ((item commit-item))
  (list (list "yogi-open-changes-symbolic" "Open Changes"
              (list :call (lambda (frame)
                            (open-commit-changes frame item)))
              nil)))

(defun open-commit-changes (frame item)
  "Show the difference of the first file that the commit of ITEM changed,
in the active pane of FRAME, as one file is shown at a time; the others
are rows of the commit when it is open. Say so when it changed none."
  (let* ((root (commit-item-root item))
         (files (commit-files root (commit-item-commit item))))
    (if files
        (show-change-diff frame
                          (make-change-item (commit-item-owner item) root
                                            (first files)))
        (alert frame "That commit changed no file"))))

(defun open-diff-line (view buffer index)
  "Edit the file of the diff BUFFER in the pane VIEW, with the cursor at
the line of the file that the row at INDEX of the difference is of."
  (let ((line (diff-row-target-line (diff-buffer-rows buffer) index))
        (path (diff-buffer-path buffer)))
    (cond ((null line)
           (say-pane view "There is no line of the file here"))
          ((not (probe-file path))
           (say-pane view "The file is not there"))
          ((open-text-file view path)
           (let ((text (find-text-buffer path)))
             (call-later view 60
                         (lambda ()
                           (let ((editor (and text
                                              (gethash text
                                                       (pane-editors view)))))
                             (when editor
                               (place-point editor
                                            (line-offset text
                                                         (1- line))))))))))))
