(defpackage :yogi/tests/view/menu-bar
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keys)
  (:import-from :yogi/view/menu
                #:*menu-bar*
                #:command-item
                #:menu-bar-menus)
  (:documentation "Tests for the menu bar of YOGI/VIEW/MENU."))

(in-package :yogi/tests/view/menu-bar)

(in-suite view-suite)

(test the-menu-bar-has-four-menus
  "The menus are File, Edit, View and Help."
  (is (equal '("File" "Edit" "View" "Help")
             (mapcar #'car *menu-bar*)))
  (is (equal '("File" "Edit" "View" "Help")
             (mapcar #'car (menu-bar-menus nil)))))

(test every-item-is-a-line-or-a-label-and-a-command
  "An item is NIL for a line, or a label and the command it runs, which is
NIL for what is not built yet."
  (dolist (menu *menu-bar*)
    (dolist (item (rest menu))
      (when item
        (is (stringp (first item)))
        (is (typep (second item) '(or null keyword)))))))

(test the-commands-of-the-menus-are-there
  "A command that a menu runs exists, as far as this system has it. The
window defines a few more."
  (let ((missing '()))
    (dolist (menu *menu-bar*)
      (dolist (item (rest menu))
        (when (and item (second item)
                   (not (command-context (second item))))
          (push (second item) missing))))
    (is (subsetp missing '(:toggle-sidebar :show-history :show-favorites
                           :command-palette :show-about)))))

(test an-item-has-the-keys-of-its-command
  "The item of a command carries the keys that do the same, and a function
to call."
  (let ((item (command-item nil "Save" :save-buffer)))
    (is (string= "Save" (first item)))
    (is (functionp (second item)))
    (is (equal (command-keys :save-buffer) (cddr item)))
    (is (stringp (cddr item))))
  (let ((item (command-item nil "Keys" nil)))
    (is (null (cddr item)))))

(test the-items-of-a-menu-are-made-when-it-opens
  "A menu gives its items when asked, a line as (NIL . NIL)."
  (let* ((file (assoc "File" (menu-bar-menus nil) :test #'string=))
         (items (funcall (cdr file))))
    (is (equal "Open File..." (car (first items))))
    (is (find-if (lambda (item) (and (null (car item)) (null (cdr item))))
                 items))))
