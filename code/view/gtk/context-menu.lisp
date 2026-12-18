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
  (:import-from :yogi/core/dired
                #:directory-location
                #:entry-marked-p
                #:mark-entry
                #:marked-entries
                #:open-entry
                #:unmark-entry)
  (:import-from :yogi/core/files
                #:in-trash-p)
  (:import-from :yogi/view/pane
                #:act
                #:act-open
                #:pane-directory
                #:show-context-menu
                #:show-status)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-pane)
  (:import-from :yogi/view/dired
                #:ask-delete
                #:ask-rename
                #:ask-transfer
                #:ask-trash)
  (:import-from :yogi/view/pane
                #:refresh-marks)
  (:export #:context-targets
           #:menu-items
           #:fill-menu)
  (:documentation "The menu that the right button pops up over a row: the
things that can be done to the file, the ones that the keys of the
window do, so none is only there. It works on the marked files when the
one clicked is marked, else on the one clicked alone."))

(in-package :yogi/view/gtk/context-menu)


;;; Code:

(defun context-targets (browser entry)
  "Return the entries that the context menu of ENTRY is for: all the
marked ones when ENTRY is one of them, else ENTRY alone."
  (if (entry-marked-p browser entry)
      (marked-entries browser)
      (list entry)))

(defun menu-items (view entry)
  "Return what the context menu of ENTRY in VIEW offers, as a list of
(LABEL . FUNCTION), a function with no arguments, in order. A label of
NIL is a line between two groups."
  (let* ((browser (pane-directory view))
         (targets (context-targets browser entry))
         (marked (entry-marked-p browser entry)))
    (flet ((mark ()
             (if marked
                 (unmark-entry browser entry)
                 (mark-entry browser entry))
             (refresh-marks view)
             (show-status view)))
      (append
       (list (cons "Open"
                   (lambda ()
                     (act-open view entry)))
             (cons (if marked "Unmark" "Mark") #'mark)
             (cons nil nil)
             (cons "Rename..."
                   (lambda () (ask-rename view targets)))
             (cons "Copy to..."
                   (lambda () (ask-transfer view :copy "Copy" targets)))
             (cons "Move to..."
                   (lambda () (ask-transfer view :move "Move" targets)))
             (cons nil nil))
       (unless (in-trash-p (directory-location browser))
         (list (cons "Move to Trash"
                     (lambda () (ask-trash view targets)))))
       (list (cons "Delete..."
                   (lambda () (ask-delete view targets))))))))

(defun make-item-button (label function popover)
  "Return a flat button that says LABEL and, when clicked, closes POPOVER
and calls FUNCTION."
  (let* ((button (make-button :label label))
         (text (gobj:coerce (button-child button) 'gtk:label)))
    (setf (label-xalign text) 0.0
          (widget-hexpand-p text) t)
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (popover-popdown popover)
               (funcall function)))
    button))

(defun fill-menu (box items popover)
  "Put the items of a menu in BOX, a button for each of ITEMS, a list of
(LABEL . FUNCTION) as MENU-ITEMS gives it, and a line for a label of NIL.
A button closes POPOVER, the one the menu is in, and calls its function."
  (dolist (item items)
    (if (car item)
        (box-append box (make-item-button (car item) (cdr item) popover))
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
