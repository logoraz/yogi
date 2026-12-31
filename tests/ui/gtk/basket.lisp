(defpackage :yogi-tests/ui/gtk/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/basket-page
                #:basket-page
                #:page-members-p
                #:page-open)
  (:import-from :yogi/ui/gtk/basket-footers
                #:raise-open-footers)
  (:import-from :yogi/workbench/faces
                #:icon-names)
  (:import-from :yogi/core/rail
                #:rail-entry-icon
                #:rail-entry-name
                #:rail-entry-title
                #:make-rail-entries)
  (:documentation "Tests for YOGI/UI/GTK/BASKET, the parts that need no
display."))

(in-package :yogi-tests/ui/gtk/basket)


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

(test open-sections-raise-and-shut-ones-drop
  "In the places, the favorites and the drives stay on top, shut or not;
of the others the open ones come next and the shut ones last, each in the
order of the baskets, whatever order they were in."
  (let* ((baskets (loop :for title :in '("Favorites" "Drives" "Bookmarks"
                                         "Contexts")
                        :collect (make-instance 'yogi/core/basket:basket
                                                :title title)))
         (nest (make-instance 'yogi/core/basket:places-basket
                              :title "Dired" :members baskets))
         (page (make-instance 'basket-page
                              :basket nest))
         (footers (mapcar (lambda (basket)
                            (make-instance 'basket-page
                                           :basket basket))
                          baskets)))
    (setf (page-members-p page) t)
    (flet ((titles (list)
             (mapcar (lambda (footer)
                       (yogi/core/basket:basket-title
                        (yogi/workbench/basket:page-basket footer)))
                     list))
           (arranged (favorites drives bookmarks contexts)
             (destructuring-bind (f d b c) footers
               (setf (page-open f) favorites
                     (page-open d) drives
                     (page-open b) bookmarks
                     (page-open c) contexts)
               (raise-open-footers
                page (list c d b f)))))
      (is (equal '("Favorites" "Drives" "Bookmarks" "Contexts")
                 (titles (arranged t t t t))))
      (is (equal '("Favorites" "Drives" "Contexts" "Bookmarks")
                 (titles (arranged t t nil t))))
      (is (equal '("Favorites" "Drives" "Contexts" "Bookmarks")
                 (titles (arranged nil nil nil t))))
      (is (equal '("Favorites" "Drives" "Bookmarks" "Contexts")
                 (titles (arranged t nil nil nil)))))))
