(defpackage :yogi/view/icons
  (:use :cl)
  (:import-from :gtk
                #:icon-theme-get-for-display
                #:icon-theme-search-path)
  (:import-from :yogi/base/paths
                #:cache-directory
                #:join-path)
  (:export #:icon-names
           #:icon-svg
           #:write-icons
           #:install-icons)
  (:documentation "The icons that yogi draws for itself, so that the
buttons look the same whatever icon theme is in use. They are symbolic
icons, which take the color of the text, and are all of shapes that are
filled, as GTK does not color a line. They are kept here as SVG, written
to a directory in the cache, and the icon theme is told to look there."))

(in-package :yogi/view/icons)


;;; Code:

(defparameter *icons*
  (list
   (cons "yogi-grid-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 1.5h9a2 2 0 0 1 2 2v9a2 2 "
          "0 0 1-2 2h-9a2 2 0 0 1-2-2v-9a2 2 0 0 1 2-2zm0 1.2a.8.8 0 0 "
          "0-.8.8v9a.8.8 0 0 0 .8.8h9a.8.8 0 0 0 .8-.8v-9a.8.8 0 0 "
          "0-.8-.8z'/>"
          "<path d='M7.4 2.7h1.2v10.6H7.4zM2.7 7.4h10.6v1.2H2.7z'/>"))
   (cons "yogi-more-symbolic"
         (concatenate
          'string
          "<circle cx='3' cy='8' r='1.3'/>"
          "<circle cx='8' cy='8' r='1.3'/>"
          "<circle cx='13' cy='8' r='1.3'/>"))
   (cons "yogi-history-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M8 1.5A6.5 6.5 0 1 0 8 14.5 "
          "6.5 6.5 0 1 0 8 1.5zM8 2.8A5.2 5.2 0 1 0 8 13.2 5.2 5.2 "
          "0 1 0 8 2.8z'/>"
          "<path d='M7.4 4.5h1.2v3h2.6v1.2H7.4z'/>"))
   (cons "yogi-controls-symbolic"
         (concatenate
          'string
          "<path d='M1.5 4.2h13v1.2h-13zM1.5 10.6h13v1.2h-13z'/>"
          "<circle cx='10.5' cy='4.8' r='2.2'/>"
          "<circle cx='5.5' cy='11.2' r='2.2'/>"))
   (cons "yogi-chevron-right-symbolic"
         "<path d='M5.6 3.4L10.2 8l-4.6 4.6-.9-.9L8.4 8 4.7 4.3z'/>")
   (cons "yogi-chevron-down-symbolic"
         "<path d='M3.4 5.6L8 10.2l4.6-4.6-.9-.9L8 8.4 4.3 4.7z'/>")
   (cons "yogi-file-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 1.5h6l3 3v10h-9z"
          "m1.2 1.2v10.6h6.6V5.1H8.9V2.7z'/>"))
   (cons "yogi-lambda-symbolic"
         (concatenate
          'string
          "<path d='M3 2h2l8 12h-2z'/>"
          "<path d='M3 14l4.3-6.6 1.2 1.8L5.2 14z'/>"))
   (cons "yogi-folder-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M1.5 2.5h4.2l1.5 1.7h7.3v9.3h-13z"
          "m1.2 1.2v8.6h10.6V5.4H6.7L5.2 3.7z'/>"))
   (cons "yogi-search-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M6.5 1.5a5 5 0 1 0 0 10 5 5 0 1 "
          "0 0-10zm0 1.2a3.8 3.8 0 1 1 0 7.6 3.8 3.8 0 1 1 0-7.6z'/>"
          "<path d='M9.6 10.5l.9-.9 4 4-.9.9z'/>"))
   (cons "yogi-buffers-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M5.5 5.5h8v8h-8zm1.2 1.2v5.6h5.6"
          "V6.7z'/>"
          "<path d='M2.5 2.5h8v1.2H3.7v6.8H2.5z'/>"))
   (cons "yogi-extensions-symbolic"
         (concatenate
          'string
          "<path d='M2 2h5v5H2zM2 9h5v5H2zM9 9h5v5H9z'/>"
          "<path d='M11.5 1l3.5 3.5-3.5 3.5L8 4.5z'/>"))
   (cons "yogi-user-symbolic"
         (concatenate
          'string
          "<circle cx='8' cy='5' r='2.8'/>"
          "<path d='M2.5 14c0-3 2.5-4.6 5.5-4.6s5.5 1.6 5.5 4.6z'/>"))
   (cons "yogi-settings-symbolic"
         (apply #'concatenate
                'string
                "<path fill-rule='evenodd' d='M8 3.4a4.6 4.6 0 1 0 0 9.2 "
                "4.6 4.6 0 1 0 0-9.2zm0 2.6a2 2 0 1 1 0 4 2 2 0 1 1 0-4z'/>"
                (loop :for angle :from 0 :below 360 :by 45
                      :collect (format nil "<path d='M7 1h2v3H7z' ~
                                            transform='rotate(~D 8 8)'/>"
                                       angle)))))
  "The icons, as pairs of a name and what goes inside the SVG.")

(defun icon-names ()
  "Return the names of the icons that yogi draws."
  (mapcar #'car *icons*))

(defun icon-svg (name)
  "Return the SVG of the icon NAME, as text, or NIL if there is none."
  (let ((icon (assoc name *icons* :test #'string=)))
    (and icon
         (format nil "<svg xmlns='http://www.w3.org/2000/svg' ~
                      width='16' height='16' viewBox='0 0 16 16'>~
                      ~A</svg>~%"
                 (cdr icon)))))

(defun write-icons (directory)
  "Write the icons as files under DIRECTORY, in the layout of an icon
theme, and return the names of the files."
  (loop :for name :in (icon-names)
        :for file := (join-path directory
                                (format nil "hicolor/scalable/actions/~A.svg"
                                        name))
        :do (ensure-directories-exist file)
            (with-open-file (out file :direction :output
                                      :if-exists :supersede)
              (write-string (icon-svg name) out))
        :collect file))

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
