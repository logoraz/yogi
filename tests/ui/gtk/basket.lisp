(defpackage :yogi/tests/ui/gtk/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/workbench/faces
                #:icon-names)
  (:import-from :yogi/core/rail
                #:make-rail-entries
                #:rail-entry-icon
                #:rail-entry-name
                #:rail-entry-title)
  (:documentation "Tests for YOGI/UI/GTK/BASKET, the parts that need no
display."))

(in-package :yogi/tests/ui/gtk/basket)


(in-suite workbench-suite)


;;; Code:

(test rail-entries-have-icons
  "The entries are in the order of the rail, and each has an icon of its
own that yogi draws, and a title."
  (let ((entries (make-rail-entries '() :directory-function
                                    (lambda () "/"))))
    (is (equal '("places" "search" "buffers" "scribe" "yogit"
                 "extensions")
               (mapcar #'rail-entry-name entries)))
    (dolist (entry entries)
      (is (member (rail-entry-icon entry) (icon-names)
                  :test #'string=))
      (is (stringp (rail-entry-title entry))))))

(test rail-icons
  "The icons of the buttons at the bottom of the rail are drawn too."
  (is (member "yogi-user-symbolic" (icon-names) :test #'string=))
  (is (member "yogi-settings-symbolic" (icon-names) :test #'string=)))
