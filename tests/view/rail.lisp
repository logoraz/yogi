(defpackage :yogi/tests/view/rail
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/icons
                #:icon-names)
  (:import-from :yogi/view/rail
                #:sidebar-views)
  (:documentation "Tests for YOGI/VIEW/RAIL, the parts that need no
display."))

(in-package :yogi/tests/view/rail)

(in-suite view-suite)


;;; Code:

(test sidebar-views
  "The views are in the order of the rail, and each has an icon of its
own that yogi draws."
  (is (equal '("favorites" "search" "buffers" "project"
               "extensions")
             (mapcar #'first (sidebar-views))))
  (dolist (view (sidebar-views))
    (is (member (second view) (icon-names) :test #'string=))
    (is (stringp (third view)))))

(test rail-icons
  "The icons of the buttons at the bottom of the rail are drawn too."
  (is (member "yogi-user-symbolic" (icon-names) :test #'string=))
  (is (member "yogi-settings-symbolic" (icon-names) :test #'string=)))
