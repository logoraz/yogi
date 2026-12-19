(defpackage :yogi/view/gtk/menu-bar
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:make-box
                #:make-label
                #:make-menu-button
                #:make-popover
                #:menu-button-popover
                #:popover-child
                #:popover-has-arrow-p
                #:widget-add-css-class)
  (:import-from :yogi/view/gtk/context-menu
                #:fill-menu)
  (:import-from :yogi/view/menu
                #:menu-bar-menus)
  (:export #:make-menu-bar)
  (:documentation "The menu bar at the start of the header, as a code
editor has it: a button for each menu, which opens the items that
YOGI/VIEW/MENU says it has, with the keys that do each of them. The
items are asked for each time a menu opens."))

(in-package :yogi/view/gtk/menu-bar)


;;; Code:

(defun make-menu-title (title items-function)
  "Return the button of a menu called TITLE, which opens the items that
ITEMS-FUNCTION, a function with no arguments, returns."
  (let ((button (make-menu-button))
        (popover (make-popover)))
    (setf (gir:property button "child") (make-label :str title)
          (menu-button-popover button) popover
          (popover-has-arrow-p popover) nil)
    (widget-add-css-class button "menu-title")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))

(defun make-menu-bar (frame)
  "Return the menu bar of the window of FRAME: its menus, one after the
other."
  (let ((bar (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class bar "menu-bar")
    (loop :for (title . items-function) :in (menu-bar-menus frame)
          :do (box-append bar (make-menu-title title items-function)))
    bar))
