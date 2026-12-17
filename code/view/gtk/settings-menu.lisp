(defpackage :yogi/view/gtk/settings-menu
  (:use :cl)
  (:import-from :gtk
                #:+orientation-vertical+
                #:connect
                #:make-box
                #:make-menu-button
                #:make-popover
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:widget-add-css-class
                #:widget-tooltip-text)
  (:import-from :yogi/view/gtk/context-menu
                #:fill-menu)
  (:export #:make-settings-button)
  (:documentation "The button with three dots at the end of the header,
which opens a menu of what can be changed about the window and how it
shows things. The window says what is in the menu, as a list of items in
the form of the context menu, so that what the menu offers lives with
what it acts on."))

(in-package :yogi/view/gtk/settings-menu)


;;; Code:

(defun make-settings-button (items-function)
  "Return a button, three dots, that opens a menu of the items that
ITEMS-FUNCTION, a function with no arguments, returns, as a list of
(LABEL . FUNCTION) pairs, a label of NIL being a line. The items are
asked for each time the menu opens, so that their labels tell how things
are at that moment."
  (let ((button (make-menu-button))
        (popover (make-popover)))
    (setf (menu-button-icon-name button) "yogi-more-symbolic"
          (menu-button-popover button) popover
          (widget-tooltip-text button) "Settings")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))
