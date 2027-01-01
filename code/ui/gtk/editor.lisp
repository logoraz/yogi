(defpackage :yogi/ui/gtk/editor
  (:use :cl)
  (:import-from :gtk
                #:connect)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-size
                #:editor-buffer
                #:editor-mark-kind
                #:editor-point)
  (:import-from :yogi/workbench/pane
                #:pane-buffer
                #:pane-frame
                #:pane-prompt
                #:resolve-view)
  (:import-from :yogi/workbench/editor
                #:clear-selection
                #:clipboard-changed
                #:clipboard-send
                #:editor-delete
                #:editor-key
                #:editor-move
                #:editor-of
                #:editor-state
                #:place-point
                #:recenter-point
                #:request-paste
                #:select-offsets
                #:selection-offsets
                #:watch-clipboard
                #:word-offset)
  (:import-from :yogi/ui/gtk/buffer
                #:emit
                #:document-offset
                #:iter-at
                #:reveal-offset
                #:sbuf-of)
  (:import-from :yogi/workbench/minibuffer
                #:typing-p)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/workbench/frame
                #:frame-prefix)
  (:export #:connect-editor-keys)
  (:documentation "The editor of the GTK window: a GtkSource view. The
keys of YOGI/WORKBENCH/EDITOR do what GtkTextView does for the same thing, so
moving by lines, words and pages, and the clipboard, work as they do
everywhere else in GTK."))

(in-package :yogi/ui/gtk/editor)


;;; Code:

(defconstant +logical-positions+ 0
  "GtkMovementStep: by a character.")
(defconstant +words+ 2
  "GtkMovementStep: by a word.")
(defconstant +display-lines+ 3
  "GtkMovementStep: by a line, as it is shown.")
(defconstant +display-line-ends+ 4
  "GtkMovementStep: to the end of a line, as it is shown.")
(defconstant +pages+ 7
  "GtkMovementStep: by a page.")
(defconstant +buffer-ends+ 8
  "GtkMovementStep: to the start or the end of the text.")

(defconstant +delete-chars+ 0
  "GtkDeleteType: a character.")

(defun movement-step (step)
  "Return the GtkMovementStep that STEP, a keyword of EDITOR-MOVE, is."
  (ecase step
    (:char +logical-positions+)
    (:word +words+)
    (:line +display-lines+)
    (:line-end +display-line-ends+)
    (:page +pages+)
    (:buffer-end +buffer-ends+)))

(defmethod editor-move (editor step count)
  (when (eq step :buffer-end)
    (reveal-offset (sbuf-of editor)
                   (if (plusp count)
                       (buffer-size (editor-buffer (editor-state editor)))
                       0)))
  (emit editor "move-cursor" (movement-step step) count
        (if (eq (editor-mark-kind (editor-state editor)) :region) 1 0)))

(defmethod editor-delete (editor count)
  (emit editor "delete-from-cursor" +delete-chars+ count))

(defmethod clear-selection (editor)
  (emit editor "select-all" 0))

(defmethod place-point (editor offset)
  (let ((sbuf (sbuf-of editor)))
    (reveal-offset sbuf offset)
    (gir:invoke (sbuf 'place-cursor) (iter-at sbuf offset))))

(defmethod recenter-point (editor position)
  (let ((insert (gir:invoke ((sbuf-of editor) 'get-insert))))
    (gir:invoke (editor 'scroll-to-mark) insert 0d0 t 0d0
                (ecase position
                  (:top 0d0)
                  (:center 0.5d0)
                  (:bottom 1d0)))))

(defmethod select-offsets (editor insert bound)
  (let ((sbuf (sbuf-of editor)))
    (reveal-offset sbuf insert)
    (gir:invoke (sbuf 'select-range) (iter-at sbuf insert)
                (iter-at sbuf bound))))

(defmethod selection-offsets (editor)
  (let ((bounds (multiple-value-list
                 (gir:invoke ((sbuf-of editor) 'get-selection-bounds)))))
    (when (first bounds)
      (values (document-offset (sbuf-of editor)
                               (gir:invoke ((second bounds) 'get-offset)))
              (document-offset (sbuf-of editor)
                               (gir:invoke ((third bounds) 'get-offset)))))))

(defmethod word-offset (editor step)
  (let ((sbuf (sbuf-of editor))
        (here (editor-point (editor-state editor))))
    (emit editor "move-cursor" +words+ step 0)
    (let ((there (document-offset sbuf (gir:property sbuf "cursor-position"))))
      (place-point editor here)
      there)))

(defun clipboard-set-text (clipboard string)
  "Put STRING on CLIPBOARD, a GdkClipboard, with the function of GDK
itself, for a GTK whose bindings have no method to set text."
  (let ((name (or (cffi:foreign-symbol-pointer "gdk_clipboard_set_text")
                  (progn
                    (cffi:load-foreign-library "libgtk-4.so.1")
                    (cffi:foreign-symbol-pointer "gdk_clipboard_set_text")))))
    (cffi:foreign-funcall-pointer name () :pointer (gir::this-of clipboard)
                                          :string string
                                          :void)))

(defmethod clipboard-send (editor string)
  (let ((clipboard (gir:invoke (editor 'get-clipboard))))
    (handler-case (gir:invoke (clipboard 'set-text) string)
      (error ()
        (clipboard-set-text clipboard string)))))

(defmethod watch-clipboard (editor)
  (connect (gir:invoke (editor 'get-clipboard)) "changed"
           (lambda (clipboard)
             (declare (ignore clipboard))
             (clipboard-changed))))

(defmethod request-paste (editor)
  (emit editor "paste-clipboard"))

(defun connect-editor-keys (source window)
  "Make the keys of this file work in WINDOW for the view that SOURCE
stands for, while its text has the focus, and no key of a prefix, as
Control+X, is waited for, nor is a question open or a location typed."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (pane-frame view))
                         (editor (editor-of view)))
                    (when (and editor
                               (member (buffer-kind (pane-buffer
                                                     view))
                                       '(:text :messages))
                               (not (and frame (frame-prefix frame)))
                               (not (typing-p view))
                               (not (pane-prompt view))
                               (gir:property editor "has-focus"))
                      (editor-key view keyval state))))))
