(defpackage :yogi-tests/ui/gtk/basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/basket
                #:change-markup)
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
         (page (make-instance 'yogi/ui/gtk/basket::basket-page
                              :basket nest))
         (footers (mapcar (lambda (basket)
                            (make-instance 'yogi/ui/gtk/basket::basket-page
                                           :basket basket))
                          baskets)))
    (setf (yogi/ui/gtk/basket::page-members-p page) t)
    (flet ((titles (list)
             (mapcar (lambda (footer)
                       (yogi/core/basket:basket-title
                        (yogi/ui/gtk/basket::page-basket footer)))
                     list))
           (arranged (favorites drives bookmarks contexts)
             (destructuring-bind (f d b c) footers
               (setf (yogi/ui/gtk/basket::page-open f) favorites
                     (yogi/ui/gtk/basket::page-open d) drives
                     (yogi/ui/gtk/basket::page-open b) bookmarks
                     (yogi/ui/gtk/basket::page-open c) contexts)
               (yogi/ui/gtk/basket::raise-open-footers
                page (list c d b f)))))
      (is (equal '("Favorites" "Drives" "Bookmarks" "Contexts")
                 (titles (arranged t t t t))))
      (is (equal '("Favorites" "Drives" "Contexts" "Bookmarks")
                 (titles (arranged t t nil t))))
      (is (equal '("Favorites" "Drives" "Contexts" "Bookmarks")
                 (titles (arranged nil nil nil t))))
      (is (equal '("Favorites" "Drives" "Bookmarks" "Contexts")
                 (titles (arranged t nil nil nil)))))))

(test a-deleted-file-is-crossed-out
  "The line of a deleted file is struck through, name and folder, and the
line of any other change is not."
  (is (search "<s>" (change-markup "a.lisp" "code/core" t)))
  (is (search "code/core</span></s>" (change-markup "a.lisp" "code/core" t)))
  (is (string= "<s>a.lisp</s>" (change-markup "a.lisp" "" t)))
  (is (null (search "<s>" (change-markup "a.lisp" "code/core"))))
  (is (string= "a&lt;b.lisp" (change-markup "a<b.lisp" ""))))
