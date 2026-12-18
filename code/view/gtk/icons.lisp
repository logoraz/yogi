(defpackage :yogi/view/gtk/icons
  (:use :cl)
  (:import-from :gtk
                #:icon-theme-get-for-display
                #:icon-theme-search-path)
  (:import-from :yogi/core/files
                #:cache-directory
                #:join-path)
  (:import-from :yogi/view/icons
                #:write-icons)
  (:export #:install-icons)
  (:documentation "Makes the icon theme of GTK look for the icons that
yogi draws, which are in YOGI/VIEW/ICONS, in a directory of the cache."))

(in-package :yogi/view/gtk/icons)


;;; Code:

(defun install-icons ()
  "Write the icons to the cache and make the icon theme of the display
look there, once however many windows open."
  (let ((directory (join-path (cache-directory) "icons"))
        (theme (icon-theme-get-for-display (gdk:display-default))))
    (write-icons directory)
    (let ((path (icon-theme-search-path theme)))
      (unless (member directory path :test #'string=)
        (setf (icon-theme-search-path theme)
              (append path (list directory)))))))
