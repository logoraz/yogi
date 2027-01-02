(defpackage :yogi/ui/gtk/icons
  (:use :cl)
  (:import-from :gtk
                #:make-image
                #:widget-add-css-class)
  (:export #:make-icon)
  (:documentation "The icons that the rows and the pages draw: an image of
a named icon of the theme of yogi, in which the icon of a folder has the
class folder-icon, so that it is yellow wherever it is drawn, as it is in
Dired."))

(in-package :yogi/ui/gtk/icons)

;;; Code:

(defun make-icon (icon-name)
  "Return an image of the icon named ICON-NAME. The icon of a folder is
given the class folder-icon, which the style colors."
  (let ((image (make-image :icon-name icon-name)))
    (when (member icon-name '("yogi-folder-symbolic" "folder-symbolic")
                  :test #'string=)
      (widget-add-css-class image "folder-icon"))
    image))
