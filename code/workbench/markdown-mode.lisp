(defpackage :yogi/workbench/markdown-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-replace
                #:buffer-string
                #:editor-buffer
                #:editor-point
                #:with-change-group)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p)
  (:import-from :yogi/core/markdown-html
                #:markdown-html)
  (:import-from :yogi/core/table
                #:table-step)
  (:import-from :yogi/workbench/preview
                #:define-previewer)
  (:import-from :yogi/workbench/window
                #:pane-buffer)
  (:import-from :yogi/workbench/editor
                #:editor-of
                #:editor-state
                #:place-point
                #:selection-offsets)
  (:documentation "The Markdown mode: the keys that work in the text of
Markdown only.

Tab in a table lays the table out again, with the columns as wide as their
widest cell and aligned as the line of dashes says, and goes to the next
cell, as it does in the markdown-mode of Emacs. After the last cell it
adds a row. Shift+Tab goes to the cell before. Tab anywhere else is as it
is.

A text of Markdown has a preview: the pane can show it as a page, as
YOGI/WORKBENCH/PREVIEW says, which C-c C-p does."))

(in-package :yogi/workbench/markdown-mode)


;;; Code:

(defun table-editor (view)
  "Return the widget that edits the text of VIEW when that is Markdown and
nothing in it is selected, or NIL."
  (let ((buffer (pane-buffer view)))
    (when (buffer-in-mode-p buffer :markdown)
      (let ((widget (editor-of view)))
        (and widget (null (selection-offsets widget)) widget)))))

(defun step-table (view step)
  "Lay out the table that the cursor is in, in the text of VIEW, and move
the cursor to the next cell, for STEP :FORWARD, or the one before, for
:BACKWARD. Return true when there was a table, and NIL when the key is to
be left alone."
  (let ((editor (table-editor view)))
    (when editor
      (let* ((state (editor-state editor))
             (buffer (editor-buffer state))
             (text (buffer-string buffer)))
        (multiple-value-bind (start end new point)
            (table-step text (editor-point state) step)
          (when start
            (unless (string= new text :start2 start :end2 end)
              (with-change-group (buffer)
                (buffer-replace buffer start end new)))
            (place-point editor point)
            t))))))

(define-command :table-next-cell (view)
  "In a table of Markdown, lay the table out again and go to the next cell,
adding a row after the last one. Elsewhere the key is left alone."
  (or (step-table view :forward) :pass))

(define-command :table-previous-cell (view)
  "In a table of Markdown, lay the table out again and go to the cell
before. Elsewhere the key is left alone."
  (or (step-table view :backward) :pass))

(bind-key :markdown "Tab" :table-next-cell)
(bind-key :markdown "S-Tab" :table-previous-cell)

(define-previewer :markdown
  :match (lambda (buffer)
           (and (eq (buffer-kind buffer) :text)
                (buffer-in-mode-p buffer :markdown)))
  :render (lambda (buffer)
            (markdown-html (buffer-string buffer))))
