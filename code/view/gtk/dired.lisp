(defpackage :yogi/view/gtk/dired
  (:use :cl)
  (:import-from :yogi/view/pane
                #:resolve-view)
  (:import-from :yogi/view/dired
                #:dired-key)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:export #:connect-dired-keys)
  (:documentation "The keys of dired, which are in YOGI/VIEW/DIRED, in a
GTK window."))

(in-package :yogi/view/gtk/dired)


;;; Code:

(defun connect-dired-keys (source window)
  "Make the keys of YOGI/VIEW/DIRED work in WINDOW for the view that
SOURCE stands for, except while the location is being typed or a question
is open."
  (connect-keys window
                (lambda (keyval state)
                  (dired-key (resolve-view source) keyval state))))
