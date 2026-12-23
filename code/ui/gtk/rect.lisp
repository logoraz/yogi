(defpackage :yogi/ui/gtk/rect
  (:use :cl)
  (:import-from :yogi/workbench/rect
                #:shade-rectangle
                #:watch-cursor)
  (:import-from :yogi/ui/gtk/buffer
                #:iter-at
                #:sbuf-of)
  (:documentation "The shade of a rectangle of text in a GtkSourceView,
for YOGI/WORKBENCH/RECT."))

(in-package :yogi/ui/gtk/rect)


;;; Code:

(defvar *tags* (make-hash-table :test #'eq :weakness :key)
  "The tag that shows the rectangle, for each GtkTextBuffer.")

(defun rectangle-tag (sbuf)
  "Return the tag that shades the rectangle in SBUF, made the first time
it is asked for."
  (or (gethash sbuf *tags*)
      (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
             (tag (gir:invoke (gtk "TextTag" 'new) nil)))
        (setf (gir:property tag "background") "#3e5065")
        (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'add) tag)
        (setf (gethash sbuf *tags*) tag))))

(defmethod shade-rectangle (editor spans)
  (let* ((sbuf (sbuf-of editor))
         (tag (rectangle-tag sbuf)))
    (gir:invoke (sbuf 'remove-tag) tag (iter-at sbuf 0)
                (iter-at sbuf (gir:invoke (sbuf 'get-char-count))))
    (loop :for (start end) :in spans
          :do (gir:invoke (sbuf 'apply-tag) tag (iter-at sbuf start)
                          (iter-at sbuf end)))))

(defmethod watch-cursor (editor function)
  (gtk:connect (sbuf-of editor) "notify::cursor-position"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (funcall function))))
