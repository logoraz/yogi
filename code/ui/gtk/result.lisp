(defpackage :yogi/ui/gtk/result
  (:use :cl)
  (:import-from :gtk
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:box-append
                #:label-text
                #:label-xalign
                #:make-box
                #:make-label
                #:make-scrolled-window
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-policy
                #:stack-add-named
                #:text-buffer-text
                #:text-view-buffer
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-start
                #:widget-margin-top
                #:widget-vexpand-p)
  (:import-from :yogi/core/files
                #:read-text-file)
  (:import-from :yogi/core/highlight
                #:find-lexer
                #:lex-text)
  (:import-from :yogi/core/mode
                #:path-lexer-name)
  (:import-from :yogi/core/result
                #:result-buffer-current
                #:result-buffer-matches
                #:result-buffer-path
                #:step-result-current)
  (:import-from :yogi/workbench/faces
                #:syntax-palette
                #:theme-color)
  (:import-from :yogi/workbench/frame
                #:frame-prefix)
  (:import-from :yogi/workbench/pane
                #:pane-buffer
                #:pane-editors
                #:pane-frame)
  (:import-from :yogi/workbench/result
                #:result-key
                #:step-result)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-entry-stack)
  (:export #:make-result-page)
  (:documentation "The page of a file that a search found, in a pane: the
whole file, read only, with the code colored as its type is read and every
match of the search set off by its letters in the color of the matches,
in bold. The match that the keys have gone to is underlined as well,
and is scrolled into view; a line
over the text says which match of how many it is."))

(in-package :yogi/ui/gtk/result)

;;; Code:

(defparameter *syntax-limit* 400000
  "The most characters of a file that are colored as code, since a larger
file takes long to read.")

(defstruct (result-state (:conc-name rp-))
  "What a page of a file that a search found is made of."
  view caption)

(defvar *pages* (make-hash-table :test 'eq :weakness :key)
  "The RESULT-STATE of each page that has been made, by its widget.")

(defun gtk-namespace ()
  "Return the namespace of GTK."
  (gir:require-namespace "Gtk" "4.0"))

(defun make-tag (buffer name &rest properties)
  "Add to the text BUFFER the tag called NAME, with the PROPERTIES, a list
of a property name and its value, and return it."
  (let ((tag (gir:invoke ((gtk-namespace) "TextTag" 'new) name)))
    (loop :for (property value) :on properties :by #'cddr
          :do (setf (gir:property tag property) value))
    (gir:invoke ((gir:invoke (buffer 'get-tag-table)) 'add) tag)
    tag))

(defun iter-at (buffer line column)
  "Return the place of the text BUFFER at COLUMN of LINE, counted from
one."
  (nth-value 1 (gir:invoke (buffer 'get-iter-at-line-offset)
                           (max 0 (1- line)) column)))

(defun color-code (buffer path text)
  "Color the code of TEXT, shown in the text BUFFER, as the lexer of the
type of PATH reads it, with the colors of the theme."
  (let* ((name (path-lexer-name path))
         (lexer (and name (find-lexer name))))
    (when (and lexer (<= (length text) *syntax-limit*))
      (let ((tags (loop :for (kind . spec) :in (syntax-palette)
                        :collect (cons kind
                                       (make-tag
                                        buffer
                                        (format nil "syntax-~(~A~)" kind)
                                        "foreground"
                                        (if (consp spec)
                                            (first spec)
                                            spec))))))
        (loop :for (start end kind) :in (lex-text lexer text)
              :for tag := (cdr (assoc kind tags))
              :when tag
                :do (gir:invoke (buffer 'apply-tag) tag
                                (nth-value 1 (gir:invoke
                                              (buffer 'get-iter-at-offset)
                                              start))
                                (nth-value 1 (gir:invoke
                                              (buffer 'get-iter-at-offset)
                                              end))))))))

(defun mark-matches (buffer matches)
  "Set off the MATCHES, a list of (LINE START END), in the text BUFFER."
  (let ((tag (make-tag buffer "match"
                       "foreground" (theme-color :match)
                       "weight" 700)))
    (loop :for (line start end) :in matches
          :do (gir:invoke (buffer 'apply-tag) tag
                          (iter-at buffer line start)
                          (iter-at buffer line end)))))

(defun show-current (page buffer)
  "Draw the current match of the result BUFFER as the one the keys are at,
write which it is over the text, and scroll to it."
  (let* ((text-view (rp-view page))
         (sbuf (text-view-buffer text-view))
         (matches (result-buffer-matches buffer))
         (index (result-buffer-current buffer))
         (match (nth index matches))
         (tag (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'lookup)
                          "current")))
    (gir:invoke (sbuf 'remove-tag) tag
                (nth-value 1 (gir:invoke (sbuf 'get-start-iter)))
                (nth-value 1 (gir:invoke (sbuf 'get-end-iter))))
    (setf (label-text (rp-caption page))
          (format nil "~A    ~:[No matches~;Match ~:*~D of ~D~]    ~
n next   p previous   e edit   q close"
                  (result-buffer-path buffer)
                  (and match (1+ index)) (length matches)))
    (when match
      (destructuring-bind (line start end) match
        (gir:invoke (sbuf 'apply-tag) tag
                    (iter-at sbuf line start) (iter-at sbuf line end))
        (glib:timeout-add
         60
         (lambda ()
           (gir:invoke (text-view 'scroll-to-iter)
                       (iter-at sbuf line start) 0.1d0 t 0.0d0 0.4d0)
           nil))))))

(defun make-caption ()
  "Return a small dim label to go over the text."
  (let ((label (make-label :str "")))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-start label) 10
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4
          (gir:property label "ellipsize") 1)
    (widget-add-css-class label "diff-caption")
    label))

(defun make-result-page (pane buffer name)
  "Make the page of the result BUFFER for the pane PANE, add it to the
stack of PANE as NAME, and return it."
  (let* ((path (result-buffer-path buffer))
         (page (make-box :orientation +orientation-vertical+ :spacing 0))
         (scroller (make-scrolled-window))
         (text-view (make-text-view))
         (caption (make-caption))
         (state (make-result-state :view text-view :caption caption))
         (text (handler-case (read-text-file path)
                 (error () "The file could not be read as text."))))
    (setf (gir:property text-view "editable") nil
          (gir:property text-view "cursor-visible") nil
          (gir:property text-view "monospace") t
          (gir:property text-view "wrap-mode") 0
          (gir:property text-view "left-margin") 8
          (gir:property text-view "right-margin") 8
          (scrolled-window-child scroller) text-view
          (scrolled-window-policy scroller)
          (list +policy-type-automatic+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (widget-hexpand-p page) t
          (widget-vexpand-p page) t
          (text-buffer-text (text-view-buffer text-view)) text)
    (widget-add-css-class text-view "diff-text")
    (let ((sbuf (text-view-buffer text-view)))
      (color-code sbuf path text)
      (mark-matches sbuf (result-buffer-matches buffer))
      (make-tag sbuf "current" "foreground" (theme-color :match)
                               "weight" 700 "underline" 1))
    (connect-keys page
                  (lambda (keyval state)
                    (let ((frame (pane-frame pane)))
                      (and (eq (pane-buffer pane) buffer)
                           (not (and frame (frame-prefix frame)))
                           (result-key pane keyval state)))))
    (box-append page caption)
    (box-append page scroller)
    (setf (gethash page *pages*) state)
    (stack-add-named (pane-view-entry-stack pane) page name)
    (show-current state buffer)
    page))

(defmethod step-result ((view pane-view) step)
  (let* ((buffer (pane-buffer view))
         (page (gethash buffer (pane-editors view)))
         (state (and page (gethash page *pages*))))
    (when (and state (step-result-current buffer step))
      (show-current state buffer))))
