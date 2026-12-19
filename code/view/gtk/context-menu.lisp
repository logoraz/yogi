(defpackage :yogi/view/gtk/context-menu
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:button-child
                #:connect
                #:label-xalign
                #:make-box
                #:make-button
                #:make-label
                #:make-popover
                #:make-separator
                #:popover-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:popover-pointing-to
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-top
                #:widget-parent
                #:widget-translate-coordinates
                #:widget-unparent)
  (:import-from :yogi/view/menu
                #:menu-items)
  (:import-from :yogi/view/pane
                #:show-context-menu)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-pane)
  (:export #:fill-menu)
  (:documentation "The menu that the right button pops up over a row, as a popover of
buttons, for the items of YOGI/VIEW/MENU."))

(in-package :yogi/view/gtk/context-menu)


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

(defun make-menu-popover (view entry pane x y)
  "Return a popover over PANE, at X and Y, with the menu of ENTRY. It is
not put over the row, since a selected row gives its light text to what
is inside it."
  (let ((popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 0)))
    (fill-menu box (menu-items view entry) popover)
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

(defmethod show-context-menu (view entry widget x y)
  (let ((pane (browser-view-pane view)))
    (multiple-value-bind (found pane-x pane-y)
        (widget-translate-coordinates widget pane x y)
      (popover-popup (if found
                         (make-menu-popover view entry pane pane-x pane-y)
                         (make-menu-popover view entry pane x y))))))
