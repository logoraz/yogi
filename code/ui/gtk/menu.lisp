(defpackage :yogi/ui/gtk/menu
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:button-child
                #:connect
                #:label-text
                #:label-xalign
                #:image-pixel-size
                #:make-box
                #:make-image
                #:make-button
                #:make-label
                #:make-menu-button
                #:make-popover
                #:make-separator
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-has-arrow-p
                #:popover-pointing-to
                #:popover-popdown
                #:popover-popup
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-top
                #:widget-parent
                #:widget-tooltip-text
                #:widget-translate-coordinates
                #:widget-unparent)
  (:import-from :yogi/workbench/menu
                #:background-items
                #:menu-bar-menus
                #:menu-items)
  (:import-from :yogi/workbench/window
                #:show-background-menu
                #:show-context-menu)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view-pane)
  (:export #:fill-menu
           #:make-items-button
           #:make-switcher-button
           #:popup-items
           #:make-menu-bar
           #:make-settings-button)
  (:documentation "The menus of yogi, drawn with GTK: the right click menu, the
menu bar and the settings menu.

The menu that the right button pops up over a row, as a popover of
buttons, for the items of YOGI/WORKBENCH/MENU.

The menu bar at the start of the header, as a code
editor has it: a button for each menu, which opens the items that
YOGI/WORKBENCH/MENU says it has, with the keys that do each of them. The
items are asked for each time a menu opens.

The button with three dots at the end of the header,
which opens a menu of what can be changed about the window and how it
shows things. The window says what is in the menu, as a list of items in
the form of the context menu, so that what the menu offers lives with
what it acts on."))

(in-package :yogi/ui/gtk/menu)


;;; Code:

(defun make-item-button (label function popover &optional keys)
  "Return a flat button that says LABEL, and KEYS, the keys that do the
same, dimmer and at its end, when it has them, and that, when clicked,
closes POPOVER and calls FUNCTION."
  (let ((button (make-button))
        (box (make-box :orientation +orientation-horizontal+ :spacing 24))
        (text (make-label :str label)))
    (setf (label-xalign text) 0.0
          (widget-hexpand-p text) t)
    (box-append box text)
    (when keys
      (let ((hint (make-label :str keys)))
        (widget-add-css-class hint "dim-label")
        (widget-add-css-class hint "menu-keys")
        (box-append box hint)))
    (setf (button-child button) box)
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (popover-popdown popover)
               (funcall function)))
    button))

(defun fill-menu (box items popover)
  "Put the items of a menu in BOX, a button for each of ITEMS, a list of
(LABEL . FUNCTION) as MENU-ITEMS gives it, or (LABEL FUNCTION . KEYS)
when the keys that do the same are to be shown, and a line for a label
of NIL. A button closes POPOVER, the one the menu is in, and calls its
function."
  (widget-add-css-class box "tight-menu")
  (dolist (item items)
    (if (car item)
        (if (consp (cdr item))
            (box-append box (make-item-button (car item) (cadr item)
                                              popover (cddr item)))
            (box-append box (make-item-button (car item) (cdr item)
                                              popover)))
        (let ((line (make-separator
                     :orientation +orientation-horizontal+)))
          (setf (widget-margin-top line) 4
                (widget-margin-bottom line) 4)
          (box-append box line)))))

(defun make-items-popover (items pane x y)
  "Return a popover over PANE, at X and Y, with the menu of ITEMS, as
FILL-MENU takes them. It is not put over the row, since a selected row
gives its light text to what is inside it."
  (let ((popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 0)))
    (fill-menu box items popover)
    (setf (widget-parent popover) pane
          (popover-child popover) box
          (popover-has-arrow-p popover) nil)
    (cffi:with-foreign-object (rectangle '(:struct gdk4:rectangle))
      (cffi:with-foreign-slots ((gdk::x gdk::y gdk::width gdk::height)
                                rectangle (:struct gdk4:rectangle))
        (setf gdk::x (round x)
              gdk::y (round y)
              gdk::width 0
              gdk::height 0))
      (setf (popover-pointing-to popover)
            (gobj:pointer-object rectangle 'gdk:rectangle)))
    (connect popover "closed"
             (lambda (popover)
               (glib:idle-add (lambda ()
                                (widget-unparent popover)
                                nil))))
    popover))

(defun make-menu-popover (view entry pane x y)
  "Return a popover over PANE, at X and Y, with the menu of ENTRY."
  (make-items-popover (menu-items view entry) pane x y))

(defun popup-items (view items widget x y)
  "Open a menu of ITEMS, as FILL-MENU takes them, at X and Y of WIDGET,
over the pane of VIEW."
  (let ((pane (browser-view-pane view)))
    (multiple-value-bind (found pane-x pane-y)
        (widget-translate-coordinates widget pane x y)
      (popover-popup (if found
                         (make-items-popover items pane pane-x pane-y)
                         (make-items-popover items pane x y))))))

(defmethod show-context-menu (view entry widget x y)
  (let ((pane (browser-view-pane view)))
    (multiple-value-bind (found pane-x pane-y)
        (widget-translate-coordinates widget pane x y)
      (popover-popup (if found
                         (make-menu-popover view entry pane pane-x pane-y)
                         (make-menu-popover view entry pane x y))))))


(defmethod show-background-menu (view widget x y)
  (popup-items view (background-items view) widget x y))


;;; Menu Bar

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


;;; Settings Menu

(defun make-items-button (icon-name tooltip items-function)
  "Return a button, with the icon ICON-NAME and the TOOLTIP, that opens a
menu of the items that ITEMS-FUNCTION, a function with no arguments,
returns, as a list of (LABEL . FUNCTION) pairs, a label of NIL being a
line. The items are asked for each time the menu opens, so that their
labels tell how things are at that moment."
  (let ((button (make-menu-button))
        (popover (make-popover)))
    (setf (menu-button-icon-name button) icon-name
          (menu-button-popover button) popover
          (widget-tooltip-text button) tooltip)
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))

(defun make-settings-button (items-function)
  "Return the button, three dots, that opens the menu of the items that
ITEMS-FUNCTION returns, as MAKE-ITEMS-BUTTON takes them."
  (make-items-button "yogi-more-symbolic" "Settings" items-function))

;;; The Switcher

(defun make-switcher-button (icon tooltip label-function items-function)
  "Return a button, an icon and a label, that opens a menu of the items
that ITEMS-FUNCTION, a function with no arguments, returns, as
MAKE-ITEMS-BUTTON takes them; the words of the label are what
LABEL-FUNCTION, a function with no arguments, returns. Return a function
as a second value that sets the label again, to call when what it says
changed."
  (let* ((button (make-menu-button))
         (popover (make-popover))
         (box (make-box :orientation +orientation-horizontal+ :spacing 6))
         (image (make-image :icon-name icon))
         (label (make-label :str (funcall label-function))))
    (setf (image-pixel-size image) 14)
    (box-append box image)
    (box-append box label)
    (setf (gir:property button "child") box
          (menu-button-popover button) popover
          (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "context-switcher")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    (values button
            (lambda ()
              (setf (label-text label) (funcall label-function))))))
