(defpackage :yogi/ui/gtk/basket-rail
  (:use :cl)
  (:import-from :gtk
                #:+align-end+
                #:+orientation-vertical+
                #:+position-type-right+
                #:box-append
                #:connect
                #:image-pixel-size
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-menu-button
                #:make-overlay
                #:overlay-add-overlay
                #:overlay-child
                #:make-popover
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-position
                #:stack-visible-child-name
                #:widget-add-css-class
                #:widget-halign
                #:widget-margin-end
                #:widget-margin-start
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/core/yogit
                #:yogit-basket
                #:yogit-basket-count
                #:watch-yogit-count)
  (:import-from :yogi/core/rail
                #:rail-entry-basket
                #:rail-entry-icon
                #:rail-entry-name
                #:rail-entry-title)
  (:import-from :yogi/ui/gtk/menu
                #:fill-menu)
  (:export #:logo-file
           #:make-logo
           #:make-rail-menu
           #:badged
           #:make-rail)
  (:documentation "The rail down the left of the window: the logo, a button for
each view of the sidebar and the buttons of the user and the settings."))

(in-package :yogi/ui/gtk/basket-rail)


;;; Code:

(defun logo-file ()
  "Return the name of the file of the logo of yogi, a PNG, or NIL when
it is not to be found next to the system."
  (let ((file (asdf:system-relative-pathname
               :yogi "data/graphics/yogi.png")))
    (and (probe-file file)
         (namestring file))))

(defun make-logo ()
  "Return the logo of yogi, for the start of the title bar, above the
rail, or NIL when there is none."
  (let ((file (logo-file)))
    (when file
      (let ((image (make-image :filename file)))
        (setf (image-pixel-size image) 26
              (widget-margin-start image) 8
              (widget-margin-end image) 12)
        (widget-add-css-class image "yogi-logo")
        image))))

(defun make-rail-menu (icon tooltip items-function)
  "Return a button of the rail, with ICON, that opens a menu to its right
of the items that ITEMS-FUNCTION, a function with no arguments, returns,
as a list of (LABEL . FUNCTION) pairs, a label of NIL being a line. The
items are asked for each time the menu opens."
  (let ((button (make-menu-button))
        (popover (make-popover)))
    (setf (menu-button-icon-name button) icon
          (menu-button-popover button) popover
          (popover-position popover) +position-type-right+
          (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "flat")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))

(defun badged (button basket)
  "Return BUTTON, a button of the rail for BASKET, with a round badge over
its corner that says how many files are changed when BASKET is the one of
Yogit and that is not none, as VS Code does for source control."
  (if (not (typep basket 'yogit-basket))
      button
      (let ((overlay (make-overlay))
            (badge (make-label :str "")))
        (setf (overlay-child overlay) button
              (widget-halign badge) +align-end+
              (widget-valign badge) +align-end+
              (gir:property badge "can-target") nil)
        (widget-add-css-class badge "rail-badge")
        (overlay-add-overlay overlay badge)
        (flet ((show (count)
                 (if (and count (plusp count))
                     (setf (gir:property badge "label")
                           (if (> count 99) "99+" (princ-to-string count))
                           (widget-visible-p badge) t)
                     (setf (widget-visible-p badge) nil))))
          (show (yogit-basket-count basket))
          (watch-yogit-count basket #'show))
        overlay)))

(defun make-rail (stack entries toggle visible-p user-items settings-items
                  &optional on-view on-current)
  "Return the rail for STACK, the stack of the views of the sidebar, with
a button for each of ENTRIES, the rail entries of the core. A
button of a view shows it in STACK, and shows the sidebar if it is
hidden, by calling TOGGLE; the button of the view that is shown hides the
sidebar, by calling TOGGLE. VISIBLE-P is a function with no arguments
that tells whether the sidebar is shown. USER-ITEMS and SETTINGS-ITEMS
are functions with no arguments that return the items of the menus of the
two buttons at the bottom, as MAKE-RAIL-MENU takes them. The button of
the view that STACK shows is marked, whoever changes the view. ON-VIEW,
if given, is called with the name of a view when its button shows it.
ON-CURRENT, if given, is called with the name of the view that is shown
when its button is clicked; when it returns true the click is done, and
the sidebar stays, which is how a view brings its page back."
  (let ((rail (make-box :orientation +orientation-vertical+ :spacing 2))
        (buttons '())
        (spacer (make-box :orientation +orientation-vertical+ :spacing 0)))
    (widget-add-css-class rail "rail")
    (dolist (entry entries)
      (let ((name (rail-entry-name entry))
            (icon (rail-entry-icon entry))
            (title (rail-entry-title entry)))
        (let ((button (make-button :icon-name icon)))
          (widget-add-css-class button "flat")
          (setf (widget-tooltip-text button) title)
          (push (cons name button) buttons)
          (connect button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (if (and (funcall visible-p)
                              (string= name
                                       (stack-visible-child-name stack)))
                         (unless (and on-current
                                      (funcall on-current name))
                           (funcall toggle))
                         (progn
                           (setf (stack-visible-child-name stack) name)
                           (unless (funcall visible-p)
                             (funcall toggle))
                           (when on-view
                             (funcall on-view name))))))
          (box-append rail (badged button (rail-entry-basket entry))))))
    (flet ((mark ()
             (loop :for (name . button) :in buttons
                   :do (if (string= name (stack-visible-child-name stack))
                           (widget-add-css-class button "rail-active")
                           (widget-remove-css-class button
                                                    "rail-active")))))
      (connect stack "notify::visible-child-name"
               (lambda (stack pspec)
                 (declare (ignore stack pspec))
                 (mark)))
      (mark))
    (setf (widget-vexpand-p spacer) t)
    (box-append rail spacer)
    (box-append rail (make-rail-menu "yogi-user-symbolic" "User"
                                     user-items))
    (box-append rail (make-rail-menu "yogi-settings-symbolic" "Settings"
                                     settings-items))
    rail))
