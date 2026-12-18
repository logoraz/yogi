(defpackage :yogi/view/listing
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:import-from :yogi/core/files
                #:entry
                #:entry-directory-p
                #:entry-kind
                #:entry-mtime
                #:entry-size)
  (:import-from :yogi/core/dired
                #:format-mtime
                #:human-size)
  (:export #:entry-icon-name
           #:entry-size-text
           #:entry-mtime-text
           #:thumbnail-size)
  (:documentation "How the entries of a directory are described in a
list, whatever draws it: the icon of an entry, its size and the time it
was last changed. Define methods on ENTRY-ICON-NAME to change how entries
look."))

(in-package :yogi/view/listing)


;;; Code:

(define-setting :list-icon-size 40
  :type '(integer 16 96)
  :documentation "The side, in pixels, that the icon of a row of the list
is shown at.")

(define-setting :grid-icon-size 96
  :type '(integer 48 256)
  :documentation "The side, in pixels, that the icon of a cell of the grid
is shown at.")

(defun thumbnail-size (icon-size)
  "Return the side of the thumbnails to make for icons of ICON-SIZE: twice
that, so they stay sharp on a screen of a higher density."
  (* 2 icon-size))

(defgeneric entry-icon-name (entry)
  (:documentation "Return the name, in the icon theme, of the icon that
stands for ENTRY. Define a method to give some entries another icon."))

(defmethod entry-icon-name ((entry entry))
  (ecase (entry-kind entry)
    (:directory "folder-symbolic")
    (:file "text-x-generic-symbolic")
    (:other "dialog-question-symbolic")))

(defun entry-size-text (entry)
  "Return the size of ENTRY as shown in the list. A directory has none."
  (if (entry-directory-p entry)
      ""
      (human-size (entry-size entry))))

(defun entry-mtime-text (entry)
  "Return the time ENTRY was last changed, as shown in the list."
  (format-mtime (entry-mtime entry)))
