(defpackage :yogi/workbench/html-mode
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-saves
                #:buffer-string
                #:text-buffer-path)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p)
  (:import-from :yogi/workbench/preview
                #:define-previewer)
  (:export #:page-stamp
           #:style-sheets)
  (:documentation "HTML and its style sheets.

A text of HTML has a preview: the pane can show it as the page that its
own text is, not as a body that gets the colors of the theme, which
C-c C-p does, and the page is written to a PDF as it is. The links of
the page are read from the directory of the file, so the style sheet that
it names is the one that is drawn. A style sheet is a text of CSS, which
has no page of its own.

The page is drawn again when the text is saved, not at each key, and when
a style sheet that is open beside it is saved, so what is half written
does not run."))

(in-package :yogi/workbench/html-mode)

;;; Code:

(defun same-directory-p (one other)
  "True when the files at the paths ONE and OTHER are in the same
directory."
  (equal (pathname-directory (truename-or-self one))
         (pathname-directory (truename-or-self other))))

(defun truename-or-self (path)
  "Return the true name of PATH, or PATH when there is no such file."
  (or (ignore-errors (probe-file path)) (pathname path)))

(defun style-sheets (buffer)
  "Return the texts of CSS that are open and are in the directory of the
text BUFFER, which a page of it may name."
  (let ((path (text-buffer-path buffer)))
    (and path
         (remove-if-not
          (lambda (other)
            (and (buffer-in-mode-p other :css)
                 (same-directory-p (text-buffer-path other) path)))
          *buffers*))))

(defun page-stamp (buffer)
  "Return what changes when the page of the text BUFFER is to be drawn
again: how many times it was saved, and how many times each style sheet
beside it was."
  (cons (buffer-saves buffer)
        (mapcar (lambda (sheet)
                  (cons sheet (buffer-saves sheet)))
                (style-sheets buffer))))

(define-previewer :html
  :match (lambda (buffer)
           (and (eq (buffer-kind buffer) :text)
                (buffer-in-mode-p buffer :html)))
  :render #'buffer-string
  :whole t
  :stamp #'page-stamp)
