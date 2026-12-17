(defpackage :yogi/view/gtk/rail
  (:use :cl)
  (:import-from :gtk
                #:+align-start+
                #:+orientation-vertical+
                #:+position-type-right+
                #:box-append
                #:connect
                #:label-max-width-chars
                #:label-wrap-p
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-menu-button
                #:make-popover
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-position
                #:image-pixel-size
                #:stack-add-named
                #:stack-visible-child-name
                #:make-stack
                #:widget-add-css-class
                #:widget-halign
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-vexpand-p)
  (:import-from :yogi/view/gtk/context-menu
                #:fill-menu)
  (:export #:sidebar-views
           #:make-sidebar-stack
           #:make-logo
           #:make-rail)
  (:documentation "The rail down the left of the window, as in VS Code:
at the top the logo of yogi, under it a button for each of the views of
the sidebar, Dired, Search, Buffers, Lambda and Extensions, and at
the bottom the buttons for the user and for the settings of yogi. A
button of a view shows that view in the sidebar; the button of the view
that is shown hides the sidebar. Dired, the baskets, Lambda and
Buffers have something in them: the others are the place where their
work will go."))

(in-package :yogi/view/gtk/rail)


;;; Code:

(defparameter *views*
  '(("favorites" "yogi-folder-symbolic" "Dired"
     "The places you keep are in the baskets.")
    ("search" "yogi-search-symbolic" "Search"
     "Searching for files will be done here.")
    ("buffers" "yogi-buffers-symbolic" "Buffers"
     "What is open as a buffer will be listed here.")
    ("project" "yogi-lambda-symbolic" "Lambda"
     "The files of the project you edit are in the tree.")
    ("extensions" "yogi-extensions-symbolic" "Extensions"
     "Extensions of yogi will be managed here."))
  "The views of the sidebar, from the top of the rail down, each as its
name, its icon, its title, and what the page says until it has more.")

(defun sidebar-views ()
  "Return the views of the sidebar as a list of (NAME ICON TITLE), the
name being what the stack of the sidebar calls the page of the view."
  (mapcar (lambda (view) (subseq view 0 3)) *views*))

(defun make-placeholder-page (title text)
  "Return a page for a view that has nothing to show yet: TITLE, as a
heading, over TEXT."
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 6))
        (heading (make-label :str title))
        (caption (make-label :str text)))
    (setf (widget-margin-start heading) 12
          (widget-margin-end heading) 12
          (widget-margin-top heading) 12
          (widget-halign heading) +align-start+
          (widget-halign caption) +align-start+
          (widget-margin-start caption) 12
          (widget-margin-end caption) 12
          (label-wrap-p caption) t
          (label-max-width-chars caption) 10)
    (widget-add-css-class heading "heading")
    (widget-add-css-class caption "dim-label")
    (box-append page heading)
    (box-append page caption)
    page))

(defun make-sidebar-stack (favorites &optional buffers project search)
  "Return the stack of the views of the sidebar, with FAVORITES, a widget,
as the page of Favorites, BUFFERS, a widget, if there is one, as the page
of Buffers, PROJECT and SEARCH, likewise, as those of Project and Search,
and a page that says what it will hold for each of the others. It shows
Favorites."
  (let ((stack (make-stack)))
    (dolist (view *views*)
      (destructuring-bind (name icon title text) view
        (declare (ignore icon))
        (stack-add-named stack
                         (cond ((string= name "favorites") favorites)
                               ((and buffers (string= name "buffers"))
                                buffers)
                               ((and project (string= name "project"))
                                project)
                               ((and search (string= name "search"))
                                search)
                               (t (make-placeholder-page title text)))
                         name)))
    (setf (stack-visible-child-name stack) "favorites")
    stack))

(defun logo-file ()
  "Return the name of the file of the logo of yogi, a PNG, or NIL when
it is not to be found next to the system."
  (let ((file (asdf:system-relative-pathname
               :yogi "data/graphics/lisp-icon.png")))
    (and (probe-file file)
         (namestring file))))

(defun make-logo ()
  "Return the logo of yogi, for the start of the title bar, above the
rail, or NIL when there is none."
  (let ((file (logo-file)))
    (when file
      (let ((image (make-image :filename file)))
        (setf (image-pixel-size image) 20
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

(defun make-rail (stack toggle visible-p user-items settings-items
                  &optional on-view)
  "Return the rail for STACK, the stack of the views of the sidebar. A
button of a view shows it in STACK, and shows the sidebar if it is
hidden, by calling TOGGLE; the button of the view that is shown hides the
sidebar, by calling TOGGLE. VISIBLE-P is a function with no arguments
that tells whether the sidebar is shown. USER-ITEMS and SETTINGS-ITEMS
are functions with no arguments that return the items of the menus of the
two buttons at the bottom, as MAKE-RAIL-MENU takes them. The button of
the view that STACK shows is marked, whoever changes the view. ON-VIEW,
if given, is called with the name of a view when its button shows it."
  (let ((rail (make-box :orientation +orientation-vertical+ :spacing 2))
        (buttons '())
        (spacer (make-box :orientation +orientation-vertical+ :spacing 0)))
    (widget-add-css-class rail "rail")
    (dolist (view (sidebar-views))
      (destructuring-bind (name icon title) view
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
                         (funcall toggle)
                         (progn
                           (setf (stack-visible-child-name stack) name)
                           (unless (funcall visible-p)
                             (funcall toggle))
                           (when on-view
                             (funcall on-view name))))))
          (box-append rail button))))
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
