(defpackage :yogi/view/markdown-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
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
  (:import-from :yogi/core/table
                #:table-step)
  (:import-from :yogi/view/dock
                #:define-dock-tab
                #:show-dock)
  (:import-from :yogi/view/window
                #:frame-active
                #:pane-buffer
                #:say)
  (:import-from :yogi/view/editor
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

C-c C-p shows the Preview tab of the dock, which shows the text of the
active pane as a page, and follows what is typed."))

(in-package :yogi/view/markdown-mode)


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

(define-dock-tab :preview "Preview"
  :note "The preview needs WebKitGTK.")

(define-command :show-preview (frame)
  "Show the Preview tab of the dock, which shows the Markdown of the
active pane as a page, and keeps it up to date as the text is changed."
  (if (buffer-in-mode-p (pane-buffer (frame-active frame)) :markdown)
      (show-dock frame :preview)
      (say frame "The preview is of Markdown")))

(bind-key :frame "C-c C-p" :show-preview)
