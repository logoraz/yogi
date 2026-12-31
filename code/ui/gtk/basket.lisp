(defpackage :yogi/ui/gtk/basket
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :yogi/core/process
                #:run-on-main)
  (:import-from :gtk
                #:+align-center+
                #:+align-end+
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-external+
                #:+policy-type-never+
                #:+position-type-right+
                #:+propagation-phase-capture+
                #:box-append
                #:box-remove
                #:button-child
                #:button-icon-name
                #:connect
                #:editable-text
                #:event-controller-propagation-phase
                #:image-pixel-size
                #:label-max-width-chars
                #:label-markup
                #:label-text
                #:label-wrap-p
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-activatable-p
                #:list-box-row-child
                #:list-box-row-index
                #:list-box-row-selectable-p
                #:list-box-select-row
                #:list-box-selected-row
                #:list-box-unselect-all
                #:make-box
                #:make-separator
                #:make-button
                #:make-entry
                #:make-event-controller-focus
                #:make-event-controller-motion
                #:make-gesture-click
                #:make-gesture-drag
                #:make-image
                #:make-label
                #:make-list-box
                #:make-list-box-row
                #:make-event-controller-key
                #:make-menu-button
                #:make-overlay
                #:make-text-view
                #:overlay-add-overlay
                #:overlay-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:widget-parent
                #:widget-unparent
                #:scrolled-window-max-content-height
                #:scrolled-window-min-content-height
                #:text-buffer-text
                #:text-view-buffer
                #:make-popover
                #:make-scrolled-window
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-position
                #:scrolled-window-child
                #:scrolled-window-min-content-width
                #:scrolled-window-policy
                #:stack-visible-child-name
                #:gesture-single-button
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-cursor-from-name
                #:widget-grab-focus
                #:widget-first-child
                #:widget-halign
                #:widget-height
                #:widget-translate-coordinates
                #:widget-hexpand-p
                #:widget-is-ancestor
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:widget-sensitive-p
                #:widget-visible-p
                #:window-focus)
  (:import-from :yogi/core/commits
                #:commit-item
                #:commit-item-current-p
                #:more-item)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/yogit
                #:change-code
                #:change-item
                #:change-item-change
                #:change-group
                #:change-path
                #:group-item
                #:yogit-basket
                #:yogit-basket-count
                #:update-yogit-count
                #:watch-yogit-count
                #:yogit-section
                #:yogit-section-kind)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-composer
                #:item-badges
                #:item-card
                #:item-tooltip
                #:composer-main
                #:composer-groups
                #:composer-enabled
                #:composer-key
                #:composer-placeholder
                #:basket-actions
                #:basket-editable-p
                #:basket-editing-p
                #:basket-movable-p
                #:basket-ejectable-p
                #:basket-field-delay
                #:basket-field-enabled-p
                #:basket-field-value
                #:basket-fields
                #:basket-footers
                #:basket-item
                #:basket-item-basket
                #:basket-item-open-p
                #:basket-items
                #:drives
                #:basket-members
                #:basket-busy-p
                #:basket-note
                #:basket-splash
                #:basket-open-p
                #:basket-pending
                #:basket-refresh
                #:basket-rows
                #:basket-shape
                #:basket-status
                #:basket-badge
                #:basket-title
                #:basket-toggled
                #:command-item
                #:directory-p
                #:field-buttons
                #:field-enabled-by
                #:field-group
                #:field-key
                #:field-kind
                #:field-label
                #:field-placeholder
                #:field-tooltip
                #:field-within
                #:file-item
                #:item-action
                #:item-branch-p
                #:item-buttons
                #:item-active-p
                #:item-badge-active-p
                #:item-count
                #:item-detail
                #:item-directory-p
                #:item-heading-p
                #:item-icon
                #:item-key
                #:item-name
                #:item-operation
                #:item-path
                #:item-peek
                #:make-row
                #:nested-basket
                #:places-basket
                #:notify-basket
                #:project-root
                #:row-depth
                #:row-item
                #:row-open-p
                #:bookmarks
                #:bookmarks-add
                #:bookmarks-member-p
                #:bookmarks-remove
                #:subsection-item
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:special-buffer-p
                #:text-buffer-path)
  (:import-from :yogi/core/context
                #:context-item)
  (:import-from :yogi/core/extension
                #:extension-author
                #:extension-description
                #:extension-icon-file
                #:extension-problem
                #:extension-status
                #:extension-version)
  (:import-from :yogi/core/rail
                #:find-rail-basket
                #:rail-entry-basket
                #:rail-entry-icon
                #:rail-entry-name
                #:rail-entry-title)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/files
                #:eject
                #:home-directory
                #:inside-p
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:chord-string
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/faces
                #:file-icon-name)
  (:import-from :yogi/ui/gtk/dired
                #:select-name
                #:watch-outside-clicks)
  (:import-from :yogi/ui/gtk/watcher
                #:follow-mounts
                #:follow-tree
                #:follow-repository)
  (:import-from :yogi/core/buffer
                #:buffer-keymap)
  (:import-from :yogi/core/basket-buffer
                #:basket-buffer
                #:basket-buffer-for)
  (:import-from :yogi/workbench/special
                #:special-leave
                #:special-next
                #:special-open
                #:special-previous
                #:special-refresh
                #:view-special-buffer)
  (:import-from :yogi/workbench/pane
                #:*sidebar-typing*
                #:pane
                #:act
                #:act-load
                #:focus-entries
                #:focus-zone
                #:pane-baskets
                #:pane-directory
                #:pane-buffer
                #:pane-frame
                #:resolve-view)
  (:import-from :yogi/workbench/basket
                #:context-item-menu
                #:place-item-menu
                #:project-item-menu
                #:activate-item
                #:view-bookmarks
                #:create-entry
                #:rename-entry
                #:do-action
                #:fill-page
                #:fill-scheduled
                #:find-page
                #:frame-pages
                #:heading-rows
                #:later
                #:page
                #:page-basket
                #:page-frame
                #:page-keep
                #:page-name
                #:page-rows
                #:page-scheduled-p
                #:page-token
                #:perform-action
                #:scribe-of
                #:register-page
                #:schedule-fill
                #:schedule-refresh
                #:selected-index
                #:selected-item
                #:toggle-bookmark
                #:toggle-item)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view-bookmark-button
                #:pane-view-status-label)
  (:import-from :yogi/ui/gtk/frame
                #:window-frame
                #:frame-focusers
                #:frame-lists
                #:frame-sidebar)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p
                #:close-buffer-asking
                #:go-to-buffer
                #:open-text-file
                #:peek-buffer
                #:show-buffer)
  (:import-from :yogi/workbench/landing
                #:rail-view-of)
  (:import-from :yogi/ui/gtk/menu
                #:fill-menu
                #:popup-items)
  (:import-from :yogi/ui/gtk/keys
                #:cancel-key-p
                #:connect-keys)
  (:import-from :yogi/ui/gtk/field-keys
                #:view-key-handler)
  (:import-from :yogi/workbench/prompt
                #:ask-path)
  (:import-from :yogi/workbench/frame
                #:pane-selected
                #:*pane-selected-functions*
                #:rail-focus
                #:rail-focus-hits
                #:rail-focus-field
                #:rail-reveal
                #:rail-current
                #:rail-show
                #:say
                #:set-zone
                #:frame-active
                #:frame-prefix
                #:frame-rail
                #:frame-toggle)
  (:import-from :yogi/core/extensions-basket
                #:extension-item
                #:extensions-basket
                #:extension-item-extension)
  (:import-from :yogi/core/scribe-basket
                #:create-project-entry
                #:file-buffer-item
                #:scribe-basket
                #:scribe-watched-directories
                #:set-project-root
                #:scribe-basket-root)
  (:import-from :yogi/core/projects
                #:project-pin-item)
  (:import-from :yogi/core/buffers-basket
                #:buffers-basket
                #:watch-members
                #:buffer-item
                #:buffer-item-buffer)
  (:export #:page
           #:page-frame
           #:page-basket
           #:page-widget
           #:page-list-box
           #:page-rows
           #:page-fields
           #:find-page
           #:frame-pages
           #:make-sidebar
           #:reset-sections
           #:show-page
           #:focus-page
           #:fill-page
           #:reveal-group
           #:selected-item
           #:do-action
           #:make-item-widget
           #:add-item-buttons
           #:after-make-page
           #:after-fill
           #:make-icon-button
           #:make-section
           #:make-toggle
           #:widget-of
           #:show-baskets
           #:connect-sidebar-keys
           #:make-bookmark-button
           #:make-context-button
           #:scribe-of
           #:make-logo
           #:make-rail)
  (:documentation "The sidebar, drawn with GTK: the baskets, the project view
and the rail.

The sidebar: each basket of the rail drawn as a page
of it, by its shape. A :LIST is rows, a :TREE rows with children that
open and shut, and :FIELDS the inputs of the basket over a tree. Each item
is drawn by the generic MAKE-ITEM-WIDGET, so a sort of item has its own
look, and what choosing one does is the generic PERFORM-ACTION, so it
has its own meaning. A basket that is nested is a heading over each of
its members.

A click on a row does what its item says. Control+D, or the bookmark
button, puts the current place among the bookmarks, or takes it off.
Control+C o gives the sidebar the focus; there N and Control+N, and P and
Control+P, choose the next row and the one before, Enter does what the
chosen one says, and Escape, or Control+G, gives the focus back to the
pane, as the :BASKET keymap, which every basket inherits, has it.

The Project view of the sidebar, which the lambda in
the rail shows: the files under the root of the project as a tree whose
directories open and shut, as the explorer of VS Code is. A click on a
directory opens or shuts it, and a click on a file edits it in the
active pane. The basket draws it; this adds what is special to a project:
the row where the name of a new file is typed, and the commands.

The root is found from the first file that is opened, as the nearest
directory above it that has a marker of a project, or its own directory
when there is none, and it changes when a file outside of it is
opened. C-x p d opens a directory as the root, C-x p p a project, whose
root is found from the path that is given, and C-x p c closes it. With
no root, the view and the pane say how to begin. A section at the bottom
of the view, which can be shut, always has the ways to begin, the scratch
buffer first, so the project can be changed from it.

The rail down the left of the window, as in VS Code:
at the top the logo of yogi, under it a button for each of the views of
the sidebar, one for each basket on the rail, Dired, Search, Buffers,
Scribe and Extensions, and at the bottom the buttons for the user and for
the settings of yogi. A button of a view shows that view in the sidebar;
the button of the view that is shown hides the sidebar."))

(in-package :yogi/ui/gtk/basket)


;;; Code:

;;; Pages

(defclass basket-page (page)
  ((widget :initform nil :accessor page-widget
           :documentation "What the page is drawn in.")
   (list-box :initform nil :accessor page-list-box
             :documentation "The list box that holds the rows.")
   (scroller :initform nil :accessor page-scroller
             :documentation "The scrolled window that holds the list.")
   (section :initform nil :accessor page-section
            :documentation "The section the page is in, if it is in one.")
   (heading :initform nil :accessor page-heading
            :documentation "The label of the title.")
   (badge :initform nil :accessor page-badge
          :documentation "The round count in the header of the section,
which is hidden when the basket has none.")
   (show :initform nil :accessor page-show
         :documentation "The function that opens or shuts the section.")
   (note :initform nil :accessor page-note
         :documentation "What says that there is nothing to show.")
   (splash :initform nil :accessor page-splash
           :documentation "The box that says what the basket says in place
of all that it shows, when it has something of the sort to say.")
   (status :initform nil :accessor page-status
           :documentation "The label that says how the search is going.")
   (fields :initform (make-hash-table :test #'eq) :accessor page-fields
           :documentation "The widgets of the inputs, by key.")
   (composer :initform nil :accessor page-composer
             :documentation "The box over the rows that holds the box to
write a message in, for a basket that has a composer, or NIL.")
   (groups :initform (make-hash-table :test #'eq) :accessor page-groups
           :documentation "The widgets of each group of inputs, by name,
with whether it is shown: a list of that, the arrow and the widgets.")
   (buttons :initform '() :accessor page-buttons
            :documentation "The buttons of items that wait for a group, as
(BUTTON . GROUP).")
   (footers :initform '() :accessor page-footers
            :documentation "The pages under this one.")
   (footer-box :initform nil :accessor page-footer-box
               :documentation "The box that holds the sections of the
footers, in their order.")
   (open :initform :unset :accessor page-open
         :documentation "Whether the user has the section of this page
open or shut, as T or NIL, for a member of a nested basket, which has no
state of its own; :UNSET until the user has touched it.")
   (members-p :initform nil :accessor page-members-p
              :documentation "True when the footers of this page are the
members of its basket, each a section of its own.")
   (progress :initform nil :accessor page-progress
             :documentation "The line that moves under the header of the
section of this page while its basket is busy, or NIL.")
   (pulse :initform nil :accessor page-pulse
          :documentation "The mark of the timer that moves the line, or NIL
while it is still.")
   (sash :initform nil :accessor page-sash
         :documentation "The line over the section of this page, which the
user drags to change how high it is.")
   (heights :initform (make-hash-table :test #'eq) :accessor page-heights
            :documentation "The height that the user gave the body of each
section of the page, by the page that draws it, for those that have one."))
  (:documentation "One basket drawn in a window, with the widgets of it."))

(defgeneric make-item-widget (item page owner row)
  (:documentation "Return the widget that draws ITEM, which is ROW of
PAGE and of the basket OWNER. Define a method to give a sort of item its
own look."))

(defgeneric after-make-page (basket page)
  (:documentation "Called when PAGE has been made for BASKET, to connect
what is special to the sort of basket. The default does nothing.")
  (:method (basket page)
    nil))

(defgeneric after-fill (basket page)
  (:documentation "Called when the rows of PAGE have been made again, for
what is special to the sort of basket. The default does nothing.")
  (:method (basket page)
    nil))


;;; Actions

(defmethod selected-index ((page basket-page))
  (let ((row (and (page-list-box page)
                  (list-box-selected-row (page-list-box page)))))
    (and row (list-box-row-index row))))

;;; Widgets

(defun widget-of (object)
  "Return OBJECT, a widget made through the introspection, as a widget
that BOX-APPEND takes."
  (gobj:coerce object 'gtk:widget))

(defun make-toggle (text tooltip active function)
  "Return a flat toggle button labeled TEXT, with TOOLTIP, that is on
when ACTIVE is true, and calls FUNCTION with whether it is on whenever
it changes. It is outlined while it is on, as in VS Code."
  (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
         (button (gir:invoke (gtk "ToggleButton" 'new-with-label) text)))
    (gir:invoke (button 'set-active) (and active t))
    (gir:invoke (button 'add-css-class) "flat")
    (gir:invoke (button 'add-css-class) "search-toggle")
    (gir:invoke (button 'set-tooltip-text) tooltip)
    (connect button "toggled"
             (lambda (button)
               (funcall function (and (gir:invoke (button 'get-active))
                                      t))))
    button))

(defun make-icon-button (icon tooltip function)
  "Return a small flat button with ICON and TOOLTIP that calls FUNCTION."
  (let ((button (make-button :icon-name icon)))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "search-action-bar")
    (setf (widget-tooltip-text button) tooltip)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun make-action-button (icon tooltip function)
  "Return a flat button of the icon named ICON, with TOOLTIP, that calls
FUNCTION when it is clicked, for the header of a tree."
  (let ((button (make-button))
        (image (make-image :icon-name icon)))
    (setf (image-pixel-size image) 14
          (button-child button) image
          (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "flat")
    (widget-add-css-class button "tree-action")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun make-section (title body open &key grow on-toggle actions)
  "Return a section of a view of the sidebar, as the explorer of VS Code
has them: a header that is TITLE, in capitals, with an arrow that points
down when the section is open and right when it is shut, over BODY, a
widget, which is shown while it is open. It starts open when OPEN is true,
and fills the room that is left while it is open when GROW is. ON-TOGGLE,
a function of whether it is open now, is called when the header is
clicked. ACTIONS, a list of buttons, are put at the end of the header,
always shown. The label of the header is the second value, the function
that opens or shuts the section the third, and the line over it, which is
hidden and which the caller shows and lets be dragged, the fourth, and the
line that moves while work is going on, which is hidden, the fifth, and
the round count after the title, hidden until it is given, the sixth."
  (let* ((section (make-box :orientation +orientation-vertical+
                            :spacing 0))
         (sash (make-box :orientation +orientation-vertical+ :spacing 0))
         (header (make-button))
         (row (make-box :orientation +orientation-horizontal+ :spacing 6))
         (down (make-image :icon-name "yogi-chevron-down-symbolic"))
         (right (make-image :icon-name "yogi-chevron-right-symbolic"))
         (label (make-label :str title))
         (badge (make-label :str ""))
         (progress (gir:invoke ((gir:require-namespace "Gtk" "4.0")
                                "ProgressBar" 'new))))
    (flet ((show (open)
             (setf (widget-visible-p body) open
                   (widget-visible-p down) open
                   (widget-visible-p right) (not open)
                   (widget-vexpand-p section) (and open grow))))
      (setf (image-pixel-size down) 12
            (image-pixel-size right) 12
            (label-xalign label) 0.0
            (widget-hexpand-p label) t
            (gir:property label "ellipsize") 3
            (widget-margin-start row) 6
            (button-child header) row)
      (widget-add-css-class header "flat")
      (widget-add-css-class header "section-header")
      (widget-add-css-class label "caption-heading")
      (box-append row down)
      (box-append row right)
      (box-append row label)
      ;; The count ends where those of the rows end, or, before buttons,
      ;; as far from the first as the buttons are from each other.
      (setf (widget-valign badge) +align-center+
            (widget-margin-start badge) 6
            (widget-margin-end badge) (if actions 3 8)
            (widget-visible-p badge) nil)
      (widget-add-css-class badge "group-count")
      (widget-add-css-class badge "section-count")
      (box-append row badge)
      (setf (widget-hexpand-p header) t
            (widget-visible-p sash) nil
            (widget-cursor-from-name sash) "ns-resize")
      (widget-add-css-class sash "section-sash")
      (box-append section sash)
      (if actions
          (let ((top (make-box :orientation +orientation-horizontal+
                               :spacing 0)))
            (box-append top header)
            (dolist (action actions)
              (box-append top action))
            (box-append section top))
          (box-append section header))
      (setf (widget-visible-p progress) nil)
      (widget-add-css-class progress "section-progress")
      (box-append section progress)
      (box-append section body)
      (show open)
      (connect header "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (let ((open (not (widget-visible-p body))))
                   (show open)
                   (when on-toggle (funcall on-toggle open)))))
      (values section label #'show sash progress badge))))

(defun make-heading-row (title)
  "Return a row that says TITLE, which no click does anything to."
  (let ((label (make-label :str title))
        (row (make-list-box-row)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 12
          (widget-margin-top label) 12
          (widget-margin-bottom label) 4
          (list-box-row-child row) label
          (list-box-row-activatable-p row) nil
          (list-box-row-selectable-p row) nil)
    (widget-add-css-class label "dim-label")
    (widget-add-css-class label "caption-heading")
    row))

(defun update-splash (page splash)
  "Draw SPLASH, what the basket of PAGE says in place of its rows, as
BASKET-SPLASH has it, in the splash box of PAGE, and leave the sections of
the page out while it is there. With SPLASH NIL the box is empty and out
of sight, and the sections are as they were."
  (let ((box (page-splash page)))
    (when box
      (loop :for child := (widget-first-child box)
            :while child
            :do (box-remove box child))
      (setf (widget-visible-p box) (and splash t))
      (when splash
        (destructuring-bind (text &optional label action) splash
          (let ((caption (make-label :str text)))
            (setf (widget-halign caption) +align-start+
                  (label-xalign caption) 0.0
                  (label-wrap-p caption) t
                  (label-max-width-chars caption) 10)
            (widget-add-css-class caption "splash-text")
            (box-append box caption)
            (when label
              (let ((button (make-button :label label)))
                (widget-add-css-class button "splash-button")
                (connect button "clicked"
                         (lambda (button)
                           (declare (ignore button))
                           (do-action page action)))
                (box-append box button))))))
      (when (page-members-p page)
        (dolist (footer (page-footers page))
          (when splash
            (setf (widget-visible-p (page-widget footer)) nil)))))))

(defun make-note-box (title text)
  "Return what says that a basket called TITLE has nothing to show: TITLE
as a heading over TEXT."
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

(defun group-open-p (page group)
  "True when the group GROUP of inputs of PAGE is shown."
  (and group (car (gethash group (page-groups page)))))

(defun add-item-buttons (box page item)
  "Put at the end of BOX the buttons that ITEM has, as ITEM-BUTTONS says,
those of a group being shown only while the group is."
  (loop :for (icon tooltip action group) :in (item-buttons item)
        :do (let ((button (make-button :icon-name icon)))
              (widget-add-css-class button "flat")
              (widget-add-css-class button "search-action")
              (setf (widget-tooltip-text button) tooltip
                    (widget-visible-p button)
                    (or (null group) (group-open-p page group)))
              (connect button "clicked"
                       (lambda (button)
                         (declare (ignore button))
                         (do-action page action item)))
              (when group
                (push (cons button group) (page-buttons page)))
              (box-append box button))))

(defun remove-button (page owner item)
  "Return a button that takes ITEM out of the basket OWNER, in the window
of PAGE. It is seen while its row is passed over, chosen or has the
focus."
  (let ((button (make-button :icon-name "window-close-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "change-action")
    (setf (widget-valign button) +align-center+)
    (setf (widget-tooltip-text button) "Remove bookmark")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act (frame-active (page-frame page))
                    (lambda ()
                      (bookmarks-remove owner (item-path item))))))
    button))

(defun finish-eject (view item problem)
  "Say how it went with ejecting ITEM, which PROBLEM tells, in VIEW, and
show the places again. When VIEW was in the drive, it goes home."
  (let ((browser (pane-directory view)))
    (act view (lambda ()
                (when (and (null problem)
                           (inside-p (directory-location browser)
                                     (item-path item)))
                  (navigate browser (home-directory)))))
    (setf (label-text (pane-view-status-label view))
          (if problem
              (format nil "Could not eject ~A: ~A" (item-name item) problem)
              (format nil "Ejected ~A" (item-name item))))))

(defun start-eject (view item)
  "Unmount the drive ITEM, in the background, and tell VIEW when done."
  (setf (label-text (pane-view-status-label view))
        (format nil "Ejecting ~A..." (item-name item)))
  (bt2:make-thread
   (lambda ()
     (let ((problem (eject (item-path item))))
       (run-on-main (lambda ()
                      (finish-eject view item problem)
                      nil))))
   :name "yogi eject"))

(defun make-eject-button (page item)
  "Return a button that unmounts the drive ITEM, in the window of PAGE."
  (let ((button (make-button :icon-name "media-eject-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (setf (widget-tooltip-text button) "Eject")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (start-eject (frame-active (page-frame page)) item)))
    button))

(defmethod make-item-widget ((item yogi/core/basket:item) page owner row)
  "A place: its icon and its name, and a button to take it out of its
basket when the user can, or to eject it when it is a drive, and the
buttons that it has, seen while the row is passed over, and while the
items are moved about, buttons to move it up and down."
  (declare (ignore row))
  (let* ((buttons-p (or (basket-editable-p owner)
                        (basket-ejectable-p owner)
                        (item-buttons item)))
         (box (make-box :orientation +orientation-horizontal+
                        :spacing 6))
         (icon (make-image :icon-name (item-icon item)))
         (label (make-label :str (item-name item))))
    (setf (label-xalign label) 0.0
          (gir:property label "ellipsize") 2
          (image-pixel-size icon) 14
          (widget-hexpand-p label) t
          (widget-margin-top box) (if buttons-p 0 2)
          (widget-margin-bottom box) (if buttons-p 0 2)
          (widget-margin-start box) 6
          (widget-margin-end box) 4
          (widget-tooltip-text box) (item-path item))
    (box-append box icon)
    (box-append box label)
    (when (basket-editable-p owner)
      (box-append box (remove-button page owner item)))
    (when (basket-ejectable-p owner)
      (box-append box (make-eject-button page item)))
    (loop :for (button-icon tooltip action) :in (item-buttons item)
          :do (box-append box (make-change-button page item button-icon
                                                  tooltip action)))
    (when (and (basket-movable-p owner) (basket-editing-p owner))
      (box-append box (make-icon-button
                       "go-up-symbolic" "Move Up"
                       (lambda ()
                         (do-action page (list :basket :move-up) item))))
      (box-append box (make-icon-button
                       "go-down-symbolic" "Move Down"
                       (lambda ()
                         (do-action page (list :basket :move-down) item)))))
    (connect-item-menu page item box #'place-item-menu)
    box))

(defun connect-item-menu (page item widget
                          &optional (menu #'project-item-menu))
  "Make a click with the right button on WIDGET, which shows the file,
directory or place ITEM in PAGE, open the menu of what can be done to it,
which MENU returns for the pane and ITEM, as items, or NIL for no menu."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 3)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses))
               (let* ((view (frame-active (page-frame page)))
                      (items (and view (funcall menu view item))))
                 (when items
                   (popup-items view items widget x y)))))
    (widget-add-controller widget gesture)))

(defmethod make-item-widget ((item file-item) page owner row)
  "A file of a tree, as in the explorer of VS Code: the arrow of a
directory, which points down when it is open, or the icon of the kind of a
file, in the same place, indented by how deep ROW is, and its name."
  (declare (ignore owner))
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (directory-p (item-directory-p item))
         (icon (make-image
                :icon-name (cond ((not directory-p)
                                  (file-icon-name (item-name item)))
                                 ((row-open-p row)
                                  "yogi-chevron-down-symbolic")
                                 (t "yogi-chevron-right-symbolic"))))
         (name (make-label :str (item-name item))))
    (setf (label-xalign name) 0.0
          (image-pixel-size icon) 14
          (widget-margin-start box) (+ 6 (* 12 (row-depth row)))
          (widget-margin-end box) 8
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2)
    (when directory-p
      (widget-add-css-class icon "dim-label"))
    (setf (gir:property name "ellipsize") 3
          (widget-tooltip-text name) (item-name item))
    (connect-item-menu page item box)
    (box-append box icon)
    (box-append box name)
    box))

(defmethod make-item-widget ((item command-item) page owner row)
  "A way to begin: its name, set as the names of a tree are, as small
and as close, and in line with them."
  (declare (ignore page owner row))
  (let ((label (make-label :str (item-name item))))
    (setf (label-xalign label) 0.0
          (gir:property label "ellipsize") 3
          (widget-margin-start label) 24
          (widget-margin-end label) 8
          (widget-margin-top label) 2
          (widget-margin-bottom label) 2)
    label))

(defun make-change-button (page item icon tooltip action)
  "Return a button with ICON that does ACTION to ITEM, a change, in the
window of PAGE. It is seen while its row is passed over, chosen or has the
focus."
  (let ((button (make-button :icon-name icon)))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "change-action")
    (setf (widget-tooltip-text button) tooltip
          (widget-valign button) +align-center+)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (do-action page action item)))
    button))

(defmethod make-item-widget ((item group-item) page owner row)
  "A group of changes, as the source control of VS Code has it: the arrow
that points down when it is open and right when it is shut, its name, the
buttons that do something to all of it, and the number of changes in it,
in a round badge. A click shuts or opens it."
  (declare (ignore owner))
  (make-heading-widget item page row))

(defmethod make-item-widget ((item subsection-item) page owner row)
  "A subsection, drawn as a group of changes is. A context has the menu
of what can be done to it."
  (declare (ignore owner))
  (let ((box (make-heading-widget item page row)))
    (when (typep item 'context-item)
      (connect-item-menu page item box #'context-item-menu))
    box))

(defun make-heading-widget (item page row)
  "Return the row of ITEM, the heading of a group or of a subsection, in
the color of the headers of the sections, with the arrow, the buttons of
ITEM and its count, for the window of PAGE. ROW says whether it is open."
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (arrow (make-image :icon-name (if (row-open-p row)
                                           "yogi-chevron-down-symbolic"
                                           "yogi-chevron-right-symbolic")))
         (name (make-label :str (item-name item)))
         (count (make-label :str (format nil "~D" (item-count item)))))
    (setf (image-pixel-size arrow) 12
          (label-xalign name) 0.0
          (widget-hexpand-p name) t
          (gir:property name "ellipsize") 3
          (widget-valign count) +align-center+
          (widget-margin-start box) 4
          (widget-margin-end box) 8
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1)
    (widget-add-css-class name "change-name")
    (widget-add-css-class name "subsection-name")
    (widget-add-css-class count "group-count")
    (when (item-active-p item)
      (widget-add-css-class name "context-active"))
    (when (or (item-active-p item) (item-badge-active-p item))
      (widget-add-css-class count "group-count-active"))
    (box-append box arrow)
    (box-append box name)
    (box-append box count)
    (let ((actions (make-box :orientation +orientation-horizontal+
                             :spacing 0)))
      (loop :for (button-icon tooltip action) :in (item-buttons item)
            :do (box-append actions
                            (make-change-button page item button-icon
                                                tooltip action)))
      (box-append box actions))
    box))

(defun change-markup (name folder &optional struck)
  "Return the markup of the line of a change: NAME, then FOLDER in a
lighter, smaller type. They are one label, so that the folder is the first
to be cut short and the name the last, as in VS Code. When STRUCK is true,
as for a file that was deleted, the whole line is crossed out."
  (flet ((escape (text)
           (with-output-to-string (out)
             (loop :for char :across text
                   :do (case char
                         (#\& (write-string "&amp;" out))
                         (#\< (write-string "&lt;" out))
                         (#\> (write-string "&gt;" out))
                         (t (write-char char out)))))))
    (let ((markup (if (zerop (length folder))
                      (escape name)
                      (format nil "~A <span alpha=\"55%\" ~
                                   size=\"smaller\">~A</span>"
                              (escape name) (escape folder)))))
      (if struck
          (format nil "<s>~A</s>" markup)
          markup))))

(defmethod make-item-widget ((item change-item) page owner row)
  "A change of the working tree, as the source control of VS Code has it:
the icon of the file, its name and the folder it is in, in a lighter color,
the buttons that do something to it, and at the end the letter of what was
done to it. The name and the folder are one label that is cut short at its
end, so it never takes more room than the sidebar has. A file of a commit
that is open has the line of the graph in front of it, which goes on
through the rows of the files."
  (declare (ignore owner row))
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (icon (make-image :icon-name (file-icon-name (item-name item))))
         (name (make-label :str (item-name item)))
         (change (change-item-change item))
         (code (make-label :str (string (change-code change))))
         (lane-p (eq (change-group change) :commit)))
    (setf (image-pixel-size icon) 12
          (label-xalign name) 0.0
          (label-markup name) (change-markup (item-name item)
                                             (or (item-detail item) "")
                                             (char= #\D (change-code change)))
          (widget-hexpand-p name) t
          (widget-margin-start box) (if lane-p 6 16)
          (widget-margin-end box) 8
          (widget-margin-top box) (if lane-p 0 1)
          (widget-margin-bottom box) (if lane-p 0 1)
          (widget-tooltip-text box) (change-path change)
          (gir:property name "ellipsize") 3)
    (widget-add-css-class name "change-name")
    (widget-add-css-class code "change-code")
    (widget-add-css-class code (format nil "change-~A"
                                       (char-code (change-code change))))
    (when lane-p
      (box-append box (make-lane nil nil)))
    (box-append box icon)
    (box-append box name)
    (let ((actions (make-box :orientation +orientation-horizontal+
                             :spacing 0)))
      (loop :for (button-icon tooltip action) :in (item-buttons item)
            :do (box-append actions
                            (make-change-button page item button-icon
                                                tooltip action)))
      (box-append box actions))
    (box-append box code)
    box))

(defmethod make-item-widget ((item file-buffer-item) page owner row)
  "An open file, as a change is in Yogit: the icon of the file, its name
and, in a lighter color, the folder it is in, which is cut short before
the name is. A button that closes the file is at the end of the row, seen
while the row is passed over, as in the list of the buffers."
  (declare (ignore owner row))
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (icon (make-image :icon-name (file-icon-name (item-name item))))
         (name (make-label :str (item-name item))))
    (setf (image-pixel-size icon) 12
          (label-xalign name) 0.0
          (label-markup name) (change-markup (item-name item)
                                             (or (item-detail item) ""))
          (widget-hexpand-p name) t
          (widget-margin-start box) 16
          (widget-margin-end box) 8
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box)
          (text-buffer-path (buffer-item-buffer item))
          (gir:property name "ellipsize") 3)
    (widget-add-css-class name "change-name")
    (box-append box icon)
    (box-append box name)
    (when (buffer-closable-p (buffer-item-buffer item))
      (box-append box (make-buffer-close-button page
                                                (buffer-item-buffer item))))
    box))

(defun make-lane (current-p &optional (dot-p t))
  "Return the part of a row of the graph that draws the line of the
history, with a dot on it, hollow for the commit at HEAD (CURRENT-P). With
DOT-P false it is the line alone, for the rows under an open commit, so
that the line goes on through them."
  (let ((overlay (make-overlay))
        (line (make-box :orientation +orientation-vertical+ :spacing 0))
        (dot (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-halign line) +align-center+
          (widget-vexpand-p line) t
          (widget-halign dot) +align-center+
          (widget-valign dot) +align-center+
          (gir:property overlay "width-request") 16
          (overlay-child overlay) line)
    (widget-add-css-class line "graph-line")
    (when dot-p
      (widget-add-css-class dot (if current-p "graph-dot-current" "graph-dot"))
      (overlay-add-overlay overlay dot))
    overlay))

(defun make-ref-badge (kind label)
  "Return the little round label for a name that points at a commit, KIND
saying whether it is the branch at HEAD, another branch, a remote branch
or a tag."
  (let ((badge (make-label :str label)))
    (setf (gir:property badge "ellipsize") 3
          (label-max-width-chars badge) 14)
    (widget-add-css-class badge "ref-badge")
    (widget-add-css-class badge (ecase kind
                                  (:head "ref-head")
                                  (:branch "ref-branch")
                                  (:remote "ref-remote")
                                  (:tag "ref-tag")))
    badge))

(defun connect-item-tooltip (widget item)
  "Make WIDGET show the popup that ITEM says, when the pointer rests on
it: its lines, one under the other."
  (setf (gir:property widget "has-tooltip") t)
  (connect widget "query-tooltip"
           (lambda (widget x y keyboard tooltip)
             (declare (ignore widget x y keyboard))
             (let ((lines (ignore-errors (item-tooltip item))))
               (when lines
                 (gir:invoke (tooltip 'set-text)
                             (format nil "~{~A~^~%~}" lines))
                 t)))))

(defvar *card-delay* 450
  "How long, in milliseconds, the pointer rests on a row before its card
opens.")

(defun make-card-label (text &rest classes)
  "Return a label that says TEXT, at the start of its line, with CLASSES."
  (let ((label (make-label :str text)))
    (setf (label-xalign label) 0.0)
    (dolist (class classes)
      (widget-add-css-class label class))
    label))

(defun stats-class (part)
  "Return the class that the words PART of the line of the changes of a
commit have: the lines added, the lines taken away, or the files."
  (cond ((search "(+)" part) "commit-card-added")
        ((search "(-)" part) "commit-card-removed")
        (t "commit-card-files")))

(defun make-card (card)
  "Return the widget of the CARD of an item, as ITEM-CARD gives it, in the
form of the commit card of VS Code: who and when, what for, what it
changed, and the short name of it."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (who (make-box :orientation +orientation-horizontal+ :spacing 8))
        (stats (make-box :orientation +orientation-horizontal+
                         :spacing 8)))
    (box-append who (make-card-label (getf card :author)
                                     "commit-card-who"))
    (box-append who (make-card-label
                     (format nil "~A (~A)" (getf card :ago)
                             (getf card :date))
                     "commit-card-when"))
    (box-append box who)
    (box-append box (make-card-label (getf card :subject)
                                     "commit-card-subject"))
    (when (getf card :stats)
      (box-append box (make-separator :orientation
                                      +orientation-horizontal+))
      (dolist (part (getf card :stats))
        (box-append stats (make-card-label part (stats-class part))))
      (box-append box stats))
    (box-append box (make-card-label (getf card :short)
                                     "commit-card-hash"))
    box))

(defun show-card (widget card)
  "Open a popover under WIDGET that shows the CARD of its item, and return
it. It does not take the pointer, so that the pointer can leave the row
under it."
  (let ((popover (make-popover)))
    (setf (widget-parent popover) widget
          (popover-child popover) (make-card card)
          (popover-has-arrow-p popover) nil
          (gir:property popover "autohide") nil
          (gir:property popover "can-target") nil)
    (widget-add-css-class popover "commit-card")
    (popover-popup popover)
    popover))

(defun close-card (popover)
  "Close the card POPOVER, and let go of it once it is closed."
  (popover-popdown popover)
  (glib:timeout-add 200 (lambda ()
                          (ignore-errors (widget-unparent popover))
                          nil)))

(defun connect-item-card (widget item)
  "Make WIDGET open the card of ITEM, as ITEM-CARD gives it, when the
pointer has rested on it for *CARD-DELAY* milliseconds, and close it when
the pointer leaves."
  (let ((motion (make-event-controller-motion))
        (epoch 0)
        (open nil))
    (flet ((stop ()
             ;; A timer that was set before is not for the pointer now.
             (incf epoch)
             (when open
               (close-card open)
               (setf open nil))))
      (connect motion "enter"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (stop)
                 (let ((mine epoch))
                   (glib:timeout-add
                    *card-delay*
                    (lambda ()
                      (when (= mine epoch)
                        (let ((card (ignore-errors (item-card item))))
                          (when card
                            (setf open (show-card widget card)))))
                      nil)))))
      (connect motion "leave"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (stop)))
      (widget-add-controller widget motion))))

(defmethod make-item-widget ((item commit-item) page owner row)
  "A commit, as the Graph of VS Code has it: the line of the history with
a dot on it, the subject, the names that point at the commit, the button
that opens its changes, and a popup that tells who made it and when. A
click opens it into its files."
  (declare (ignore owner row))
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (name (make-label :str (item-name item)))
         (badges (make-box :orientation +orientation-horizontal+
                           :spacing 3))
         (actions (make-box :orientation +orientation-horizontal+
                            :spacing 0)))
    (setf (label-xalign name) 0.0
          (gir:property name "ellipsize") 3
          (widget-hexpand-p name) t
          (widget-margin-top name) 3
          (widget-margin-bottom name) 3
          (widget-margin-start box) 6
          (widget-margin-end box) 8
          (widget-valign badges) +align-center+)
    (widget-add-css-class name "change-name")
    (when (commit-item-current-p item)
      (widget-add-css-class name "commit-current"))
    (loop :for (kind label) :in (item-badges item)
          :do (box-append badges (make-ref-badge kind label)))
    (loop :for (button-icon tooltip action) :in (item-buttons item)
          :do (box-append actions
                          (make-change-button page item button-icon tooltip
                                              action)))
    (box-append box (make-lane (commit-item-current-p item)))
    (box-append box name)
    (box-append box actions)
    (box-append box badges)
    (connect-item-card box item)
    box))

(defmethod make-item-widget ((item more-item) page owner row)
  "The row at the end of the graph that lists more commits."
  (declare (ignore page owner row))
  (let ((label (make-label :str (item-name item))))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 28
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4)
    (widget-add-css-class label "change-name")
    (widget-add-css-class label "commit-more")
    label))

(defun make-buffer-close-button (page buffer)
  "Return a button that closes BUFFER, in the window of PAGE, asking first
when its text has not been saved. It is seen while its row is passed over,
chosen or has the focus."
  (let ((button (make-button :icon-name "window-close-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (widget-add-css-class button "buffer-close")
    (setf (widget-tooltip-text button) "Close buffer"
          (widget-valign button) +align-center+)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (glib:idle-add (lambda ()
                                (close-buffer-asking (page-frame page)
                                                     buffer)
                                nil))))
    button))

(defun make-pin-close-button (page item)
  "Return a button that takes the pinned project ITEM off, in the window of
PAGE. It is seen while its row is passed over, chosen or has the focus."
  (let ((button (make-button :icon-name "window-close-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (widget-add-css-class button "buffer-close")
    (setf (widget-tooltip-text button) "Remove Project"
          (widget-valign button) +align-center+)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (do-action page (item-operation item :discard) item)))
    button))

(defmethod make-item-widget ((item project-pin-item) page owner row)
  "A pinned project, drawn as an open file is: the icon of a folder and
the name of the project, with a button at the end of the row that takes it
off, seen while the row is passed over. The project that is open is marked."
  (declare (ignore owner row))
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (icon (make-image :icon-name (item-icon item)))
         (name (make-label :str (item-name item))))
    (setf (image-pixel-size icon) 12
          (label-xalign name) 0.0
          (label-markup name) (change-markup (item-name item) "")
          (widget-hexpand-p name) t
          (widget-margin-start box) 16
          (widget-margin-end box) 8
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box) (item-path item)
          (gir:property name "ellipsize") 3)
    (widget-add-css-class name "change-name")
    (when (item-active-p item)
      (widget-add-css-class name "context-active"))
    (box-append box icon)
    (box-append box name)
    (box-append box (make-pin-close-button page item))
    box))

(defmethod make-item-widget ((item buffer-item) page owner row)
  "An open buffer: its name, and under it what it holds, and a button
that closes it, when it can be closed."
  (declare (ignore owner row))
  (let* ((buffer (buffer-item-buffer item))
         (line (make-box :orientation +orientation-horizontal+ :spacing 4))
         (box (make-box :orientation +orientation-vertical+ :spacing 0))
         (name (make-label :str (item-name item)))
         (what (make-label :str (or (item-detail item) ""))))
    (setf (label-xalign name) 0.0
          (label-xalign what) 0.0
          (widget-hexpand-p box) t
          (widget-margin-start line) 8
          (widget-margin-end line) 4
          (widget-margin-top line) 4
          (widget-margin-bottom line) 4
          (gir:property what "ellipsize") 3)
    (widget-add-css-class what "dim-label")
    (widget-add-css-class what "caption")
    (when (special-buffer-p buffer)
      (widget-add-css-class name "special-buffer"))
    (box-append box name)
    (box-append box what)
    (box-append line box)
    (when (buffer-closable-p buffer)
      (box-append line (make-buffer-close-button page buffer)))
    line))


(defun extension-menu-items (page item)
  "Return the items of the menu of the extension ITEM, in PAGE, as
POPUP-ITEMS takes them: one for each of its buttons, such as Disable."
  (loop :for (nil tooltip action) :in (item-buttons item)
        :collect (let ((action action))
                   (cons tooltip
                         (lambda () (do-action page action item))))))

(defun make-extension-gear (page item)
  "Return the gear button of the extension ITEM, in PAGE, which opens the
menu of what can be done to it."
  (let ((button (make-button :icon-name "yogi-settings-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (setf (widget-tooltip-text button) "Manage"
          (widget-valign button) +align-center+)
    (connect button "clicked"
             (lambda (button)
               (let ((view (frame-active (page-frame page))))
                 (when view
                   (popup-items view (extension-menu-items page item)
                                button 0d0
                                (float (widget-height button) 1d0))))))
    button))

(defun extension-icon-image (extension)
  "Return the picture of EXTENSION: the file it comes with, if it does and
the file is there, else the general symbol of the extensions."
  (let ((file (ignore-errors (extension-icon-file extension))))
    (if (and file (probe-file file))
        (make-image :filename (namestring file))
        (make-image :icon-name "yogi-extensions-symbolic"))))

(defmethod make-item-widget ((item extension-item) page owner row)
  "An extension, as the list of them in VS Code has it: its picture, its
title and, lighter, its version, what it does under them, and its author
with the gear that opens the menu of what can be done to it. A failed
one says why in place of what it does."
  (declare (ignore owner row))
  (let* ((extension (extension-item-extension item))
         (line (make-box :orientation +orientation-horizontal+ :spacing 8))
         (text (make-box :orientation +orientation-vertical+ :spacing 1))
         (head (make-box :orientation +orientation-horizontal+ :spacing 6))
         (foot (make-box :orientation +orientation-horizontal+ :spacing 4))
         (icon (extension-icon-image extension))
         (name (make-label :str (item-name item)))
         (version (make-label :str (or (extension-version extension) "")))
         (what (make-label
                :str (if (eq (extension-status extension) :failed)
                         (or (extension-problem extension) "Failed")
                         (let ((text (extension-description extension)))
                           (if (plusp (length text))
                               text
                               (or (item-detail item) ""))))))
         (author (make-label :str (or (extension-author extension) ""))))
    (setf (image-pixel-size icon) 32
          (widget-valign icon) +align-start+
          (label-xalign name) 0.0
          (label-xalign what) 0.0
          (label-xalign author) 0.0
          (gir:property name "ellipsize") 3
          (gir:property what "ellipsize") 3
          (widget-hexpand-p text) t
          (widget-margin-start line) 8
          (widget-margin-end line) 4
          (widget-margin-top line) 5
          (widget-margin-bottom line) 5
          (widget-tooltip-text line) (extension-description extension))
    (widget-add-css-class name "extension-name")
    (widget-add-css-class version "dim-label")
    (widget-add-css-class version "caption")
    (widget-add-css-class what "dim-label")
    (widget-add-css-class what "caption")
    (widget-add-css-class author "extension-author")
    (when (member (extension-status extension) '(:disabled :available))
      (widget-add-css-class icon "dim-label"))
    (box-append head name)
    (box-append head version)
    (setf (widget-hexpand-p author) t)
    (box-append foot author)
    (box-append foot (make-extension-gear page item))
    (box-append text head)
    (box-append text what)
    (box-append text foot)
    (box-append line icon)
    (box-append line text)
    line))

;;; Rows

(defun item-row-widget (page pair)
  "Return the widget of a row of PAGE, from PAIR, a (ROW . OWNER)."
  (destructuring-bind (row . owner) pair
    (let ((item (row-item row)))
      (if (item-heading-p item)
          (make-heading-row (item-name item))
          (make-item-widget item page (or owner (page-basket page)) row)))))

(defun focused-key (page)
  "Return the key of the item of the row of PAGE that has the focus, or NIL
when no row has it. The rows are made again more than once when a basket
is a member of another, and the focus must stay on the row it was on."
  (let* ((row (list-box-selected-row (page-list-box page)))
         (index (and row (list-box-row-index row)))
         (rows (page-rows page)))
    (and row
         (gir:property row "has-focus")
         (< -1 index (length rows))
         (item-key (row-item (car (aref rows index)))))))

(defun scroll-state (widget)
  "Return how far each scrolled window that holds WIDGET is scrolled, as
a list of (ADJUSTMENT . VALUE), for RESTORE-SCROLL."
  (loop :for parent := (gir:invoke (widget 'get-parent))
          :then (gir:invoke (parent 'get-parent))
        :while parent
        :when (equal (gir:invoke (parent 'get-css-name)) "scrolledwindow")
          :collect (let ((adjustment (gir:property parent "vadjustment")))
                     (cons adjustment (gir:property adjustment "value")))))

(defun restore-scroll (state)
  "Scroll the windows as STATE, from SCROLL-STATE, says they were. The
rows of a list are made again when a basket changes, and the list must not
go back to its top each time."
  (loop :for (adjustment . value) :in state
        :do (setf (gir:property adjustment "value") value)))

(defun scroll-to-row (page row)
  "Scroll the list of PAGE so that ROW is in the middle of what is seen."
  (multiple-value-bind (found x y)
      (widget-translate-coordinates row (page-list-box page) 0.0d0 0.0d0)
    (declare (ignore x))
    (when found
      (let* ((adjustment (gir:property (page-scroller page) "vadjustment"))
             (room (- (gir:property adjustment "page-size")
                      (widget-height row))))
        (setf (gir:property adjustment "value")
              (max 0d0 (- y (/ room 2))))))))

(defun fill-rows (page)
  "Make the rows of the list of PAGE again, from its basket. The list stays
scrolled where it was, unless the basket asks for a row to be kept, which is
brought to the middle."
  (let* ((list-box (page-list-box page))
         (basket (page-basket page))
         (pairs (heading-rows (basket-rows basket)))
         (asked (page-keep page))
         (keep (or asked (focused-key page)))
         (scrolled (scroll-state list-box))
         (chosen nil))
    (list-box-remove-all list-box)
    (setf (page-buttons page) '()
          (page-rows page) (coerce pairs 'vector))
    (loop :for pair :in pairs
          :for index :from 0
          :do (let ((widget (item-row-widget page pair))
                    (item (row-item (car pair))))
                (list-box-append list-box widget)
                (when (and keep (not (item-heading-p item))
                           (equal keep (item-key item)))
                  (setf chosen index))))
    (setf (page-keep page) nil)
    (when (some (lambda (pair) (item-peek (row-item (car pair)))) pairs)
      (setf (gir:property list-box "activate-on-single-click") nil))
    (restore-scroll scrolled)
    (when chosen
      (let ((row (list-box-get-row-at-index list-box chosen)))
        (when row
          (list-box-select-row list-box row)
          (widget-grab-focus row)
          (restore-scroll scrolled)
          (when asked
            (glib:idle-add (lambda ()
                             (scroll-to-row page row)
                             nil))))))
    (after-fill basket page)
    (not (null pairs))))

(defun footer-open-p (page footer)
  "True when the section of FOOTER, a footer of PAGE, is to be open: as
the user left it, for a member of a nested basket, or as its basket says."
  (if (and (page-members-p page) (not (eq (page-open footer) :unset)))
      (page-open footer)
      (basket-open-p (page-basket footer))))

(defun section-parts (page)
  "Return the pages that draw a section of PAGE, from the top down: PAGE
itself when it has a section, and then its footers."
  (append (and (page-section page) (list page)) (page-footers page)))

(defun part-widget (page part)
  "Return the section that PART, one of the SECTION-PARTS of PAGE, is
drawn in."
  (if (eq part page) (page-section page) (page-widget part)))

(defun part-open-p (part)
  "True when the section of PART shows its body."
  (widget-visible-p (page-scroller part)))

(defun visible-parts (page)
  "Return the SECTION-PARTS of PAGE whose sections are shown."
  (remove-if-not (lambda (part)
                   (widget-visible-p (part-widget page part)))
                 (section-parts page)))

(defun update-dividers (page)
  "Show the line over each section of PAGE that is shown, except over the
first, so that the lines sit only between the sections."
  (let ((first t))
    (dolist (part (section-parts page))
      (when (page-sash part)
        (let ((shown (widget-visible-p (part-widget page part))))
          (setf (widget-visible-p (page-sash part)) (and shown (not first)))
          (when shown
            (setf first nil)))))))

(defconstant +least-height+ 24
  "The least height, in pixels, that dragging a line leaves a section.")

(define-setting :section-heights '()
  :type 'list
  :documentation "The heights, in pixels, that the user gave the sections
of the pages of the sidebar by dragging the line over them, as (NAME .
HEIGHT) pairs, which they have again at the next start.")

(defun part-key (page part)
  "Return the name that the height of PART, a section of PAGE, is kept
under in the setting :SECTION-HEIGHTS: that of the page and the title of
the basket of the part."
  (format nil "~A/~A" (page-name page)
          (string-downcase (basket-title (page-basket part)))))

(defun remember-height (page part height)
  "Keep that the user gave the section PART of PAGE the height HEIGHT."
  (let ((key (part-key page part)))
    (setf (setting :section-heights)
          (acons key height
                 (remove key (setting :section-heights)
                         :key #'car :test #'string=)))))

(defun restore-heights (page)
  "Give the sections of PAGE the heights that the user left them with."
  (dolist (part (section-parts page))
    (let ((saved (cdr (assoc (part-key page part)
                             (setting :section-heights)
                             :test #'string=))))
      (when (and (integerp saved) (>= saved +least-height+))
        (fix-height page part saved nil)))))

(defun fix-height (page part height &optional (remember t))
  "Give the body of PART, a section of PAGE, the height HEIGHT, which it
keeps until it is given another, and scrolls if its rows are more. It is
kept for the next start, unless REMEMBER is NIL."
  (when remember
    (remember-height page part height))
  (let ((scroller (page-scroller part)))
    (setf (gethash part (page-heights page)) height
          (scrolled-window-policy scroller)
          (list +policy-type-external+ +policy-type-automatic+)
          (gir:property scroller "height-request") height
          (widget-vexpand-p (part-widget page part)) nil)))

(defun resize-sections (page start offset)
  "Move the line over a section of PAGE by OFFSET pixels, down when it is
positive, from where it was when the drag START, as SASH-START made it.
The section over the line grows by what the one under it shrinks by. A
section that fills the room that is left, as the tree of a project does,
takes up what is left over, and keeps no height of its own."
  (destructuring-bind (above below high low) start
    (let* ((total (+ high low))
           (most (- total +least-height+))
           (new (max +least-height+ (min most (+ high offset)))))
      (cond ((eq above page)
             (fix-height page below (- total new)))
            ((eq below page)
             (fix-height page above new))
            (t (fix-height page above new)
               (fix-height page below (- total new)))))))

(defun sash-start (page part)
  "Return what a drag of the line over PART, a section of PAGE, needs to
know: the section over it, PART, and the heights of the bodies of both, or
NIL when either of them is shut, which a line does not move."
  (let* ((parts (visible-parts page))
         (at (position part parts))
         (above (and at (plusp at) (nth (1- at) parts))))
    (and above
         (part-open-p above)
         (part-open-p part)
         (list above part
               (widget-height (page-scroller above))
               (widget-height (page-scroller part))))))

(defun window-y (widget x y)
  "Return the height, in the window, of the point (X, Y) of WIDGET. A line
that is dragged moves with the sections it sets, so what the drag says, as
a distance from where it began in the line, is not the distance that the
pointer went; the window does not move."
  (multiple-value-bind (found at-x at-y)
      (widget-translate-coordinates widget (gtk:widget-root widget) x y)
    (declare (ignore at-x))
    (if found at-y y)))

(defun attach-sash (page part)
  "Let the user drag the line over the section of PART, one of the
SECTION-PARTS of PAGE, to change the height of that section and of the one
over it."
  (let ((sash (page-sash part))
        (drag (make-gesture-drag))
        (start nil)
        (from nil))
    (when sash
      (connect drag "drag-begin"
               (lambda (gesture x y)
                 (declare (ignore gesture))
                 (setf start (sash-start page part)
                       from (list x y (window-y sash x y)))))
      (connect drag "drag-update"
               (lambda (gesture x y)
                 (declare (ignore gesture))
                 (when start
                   (destructuring-bind (begin-x begin-y begin-window) from
                     (resize-sections
                      page start
                      (- (window-y sash (+ begin-x x) (+ begin-y y))
                         begin-window))))))
      (widget-add-controller sash drag))))

(defconstant +least-body+ 120
  "The least height, in pixels, of the body of the section of a nested
basket that takes the room that is left.")

(defun graph-part-p (part)
  "True when PART is the section of the graph of Yogit."
  (let ((basket (page-basket part)))
    (and (typep basket 'yogit-section)
         (eq (yogit-section-kind basket) :graph))))

(defun share-room (page)
  "Give the room that the window has left to one of the sections of PAGE,
a nested basket: the last that is open and has not been given a height by
a drag of its line. It scrolls its rows, and the sections under it are
pushed to the bottom when it is shut, as the sections of VS Code are. The
graph of Yogit, when a section is open over it and the user has not given
it a height, is a third of the page high, and the section over it takes
the room. The others are as high as their rows."
  (let* ((open (remove-if-not
                (lambda (footer)
                  (and (footer-drawn-open-p page footer)
                       (widget-visible-p (page-widget footer))))
                (page-footers page)))
         (free (remove-if (lambda (footer)
                            (gethash footer (page-heights page)))
                          open))
         (capped (and (rest open) (find-if #'graph-part-p free)))
         (found (find-if (lambda (footer) (not (eq footer capped)))
                         free :from-end t))
         (drives (and (typep (page-basket page) 'places-basket)
                      (second (page-footers page))))
         ;; The room goes to the drives, even when shut, when no section
         ;; under them is open to take it, so that they stay by the
         ;; favorites and the shut sections are at the bottom.
         (grower (if (and drives
                          (or (null found)
                              (eq found (first (page-footers page))))
                          (not (footer-drawn-open-p page drives))
                          (not (gethash drives (page-heights page))))
                     drives
                     found)))
    (dolist (footer (page-footers page))
      (unless (gethash footer (page-heights page))
        (let* ((scroller (page-scroller footer))
               (body (gir:invoke (scroller 'get-parent)))
               (grow (eq footer grower))
               (third (and (eq footer capped) grower
                           (max +least-body+
                                (floor (widget-height (page-widget page))
                                       3)))))
          (setf (widget-vexpand-p (page-widget footer)) grow
                (widget-vexpand-p body) grow
                (widget-vexpand-p scroller) grow
                (scrolled-window-policy scroller)
                (list +policy-type-external+
                      (if (or grow third)
                          +policy-type-automatic+
                          +policy-type-never+))
                (gir:property scroller "height-request") (or third -1)
                (gir:property scroller "min-content-height")
                (if grow +least-body+ 0)))))))

(defun reset-sections (frame)
  "Give the sections of every page of FRAME the heights they have by
default, which forgets what the user gave them by dragging."
  (dolist (page (frame-pages frame))
    (when (typep page 'basket-page)
      (clrhash (page-heights page))
      (dolist (part (section-parts page))
        (setf (gir:property (page-scroller part) "height-request") -1
              (scrolled-window-policy (page-scroller part))
              (if (page-section part)
                  (list +policy-type-external+ +policy-type-never+)
                  (list +policy-type-external+ +policy-type-automatic+))))
      (fill-page page))))

(defun update-progress (page)
  "Show the line under the header of the section of PAGE, and move it,
while its basket is busy, and hide it when it is not."
  (let* ((bar (page-progress page))
         (busy (and bar (basket-busy-p (page-basket page)) t)))
    (when bar
      (setf (widget-visible-p bar) busy)
      (cond ((and busy (null (page-pulse page)))
             (let ((mark (gensym "PULSE")))
               (setf (page-pulse page) mark)
               (glib:timeout-add 50
                                 (lambda ()
                                   (when (eq mark (page-pulse page))
                                     (gir:invoke (bar 'pulse))
                                     t)))))
            ((and (not busy) (page-pulse page))
             (setf (page-pulse page) nil))))))

(defmethod fill-page ((page basket-page))
  (let* ((basket (page-basket page))
         (any (and (not (page-members-p page)) (fill-rows page)))
         (note (basket-note basket)))
    (when (page-members-p page)
      (setf (widget-visible-p (page-scroller page)) nil))
    (when (page-heading page)
      (setf (label-text (page-heading page))
            (string-upcase (if (and note (not any))
                               note
                               (basket-title basket)))))
    (when (page-badge page)
      (multiple-value-bind (count active) (basket-badge basket)
        (setf (widget-visible-p (page-badge page)) (and count t))
        (when count
          (setf (label-text (page-badge page)) (princ-to-string count))
          (if active
              (widget-add-css-class (page-badge page) "group-count-active")
              (widget-remove-css-class (page-badge page)
                                       "group-count-active")))))
    (when (page-status page)
      (let ((status (basket-status basket)))
        (setf (label-text (page-status page)) (or status "")
              (widget-visible-p (page-status page)) (and status t))))
    (when (and (page-section page) (null (page-footers page)))
      (setf (widget-visible-p (page-section page)) (or any (and note t))))
    (when (and (page-footers page) (not (page-members-p page)))
      (setf (widget-visible-p (page-scroller page)) any)
      (when (page-section page)
        (setf (widget-visible-p (page-section page)) any)))
    (when (page-note page)
      (setf (widget-visible-p (page-note page)) (and (not any) note t)))
    (update-composer page)
    (sync-fields page)
    (sync-composer page)
    (update-progress page)
    (dolist (footer (page-footers page))
      (let ((filled (fill-page footer))
            (open (footer-open-p page footer)))
        (when (page-show footer)
          (funcall (page-show footer)
                   (if (page-members-p page)
                       (and open
                            (or filled
                                (basket-composer (page-basket footer)))
                            t)
                       open)))
        (when (page-members-p page)
          (setf (widget-visible-p (page-widget footer))
                (and (or filled (basket-note (page-basket footer))) t)))
        (setf (widget-vexpand-p (page-widget footer))
              (and (not any) open (not (page-members-p page))
                   (not (gethash footer (page-heights page)))))))
    (when (and (page-members-p page) (shares-room-p basket))
      (when (raising-p basket)
        (raise-footers page))
      (share-room page))
    (update-dividers page)
    (dolist (entry (page-buttons page))
      (setf (widget-visible-p (car entry))
            (and (group-open-p page (cdr entry)) t)))
    (update-splash page (basket-splash basket))
    any))

;;; Inputs

(defun reveal-group (page group open)
  "Show the inputs of PAGE that are in GROUP when OPEN is true, and hide
them when it is not, with the buttons of the rows that wait for the
group. The arrows that open it point as it is."
  (let ((entry (gethash group (page-groups page))))
    (when entry
      (setf (car entry) (and open t))
      (dolist (widget (cddr entry))
        (setf (widget-visible-p widget) (and open t)))
      (when (cadr entry)
        (setf (gir:property (cadr entry) "icon-name")
              (if open
                  "yogi-chevron-down-symbolic"
                  "yogi-chevron-right-symbolic")))
      (dolist (button (page-buttons page))
        (when (eq (cdr button) group)
          (setf (widget-visible-p (car button)) (and open t)))))))

(defun note-group (page group widget &optional arrow)
  "Note that WIDGET belongs to GROUP of the inputs of PAGE, which starts
hidden, and that ARROW is the icon of the button that shows it."
  (let ((entry (or (gethash group (page-groups page))
                   (setf (gethash group (page-groups page))
                         (list* nil nil '())))))
    (when arrow
      (setf (cadr entry) arrow))
    (when widget
      (setf (cddr entry) (cons widget (cddr entry)))
      (setf (widget-visible-p widget) (and (car entry) t)))))

(defun make-line (placeholder)
  "Return an entry to type in, with PLACEHOLDER shown while it is empty."
  (let ((entry (make-entry)))
    (setf (widget-hexpand-p entry) t
          (gir:property entry "placeholder-text") (or placeholder ""))
    (widget-add-css-class entry "search-bare")
    entry))

(defun make-field-box (entry &rest widgets)
  "Return a box that looks like one input, as in VS Code: the entry,
with no border of its own, and WIDGETS, buttons, inside the border of the
box, which turns blue while the entry has the focus."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class box "search-field")
    (setf (widget-hexpand-p box) t)
    (box-append box entry)
    (dolist (widget widgets)
      (box-append box widget))
    box))

(defun make-caption (text)
  "Return a small, dimmed label that says TEXT, for above an input."
  (let ((label (make-label :str text)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 8
          (widget-margin-top label) 4)
    (widget-add-css-class label "dim-label")
    (widget-add-css-class label "caption")
    label))

(defun align-submenu (inner button menu)
  "Move the popover INNER of BUTTON, the entry of a menu, so that the top
of its MENU is level with the entry, as the submenus of VS Code are, and
so that it touches the menu it comes from."
  (let ((shift (round (- (nth-value 1 (gir:invoke (menu 'measure)
                                                  +orientation-vertical+
                                                  -1))
                         (gir:invoke (button 'get-height)))
                      2)))
    (gir:invoke (inner 'set-offset) -4 (max 0 shift))))

(defun menu-entry (page popover entry)
  "Return the widget of the menu of POPOVER for ENTRY, one of a menu of
PAGE: a line for :SEPARATOR, a flat button that opens a menu to its right
for (LABEL (:SUBMENU ENTRIES)), or else the button of a (LABEL ACTION)."
  (cond
    ((eq entry :separator)
     (make-separator :orientation +orientation-horizontal+))
    ((and (consp (second entry)) (eq (first (second entry)) :submenu))
     (let ((button (make-menu-button))
           (inner (make-popover))
           (menu (make-box :orientation +orientation-vertical+
                           :spacing 0))
           (row (make-box :orientation +orientation-horizontal+
                          :spacing 6))
           (text (make-label :str (first entry))))
       (setf (label-xalign text) 0.0
             (widget-hexpand-p text) t
             (popover-position inner) +position-type-right+
             (gir:property inner "has-arrow") nil
             (gir:property button "direction") 3
             (gir:property button "has-frame") nil
             (gir:property button "child") row
             (menu-button-popover button) inner)
       (box-append row text)
       (box-append row (make-image :icon-name
                                   "yogi-chevron-right-symbolic"))
       (widget-add-css-class button "flat")
       (widget-add-css-class menu "tight-menu")
       (dolist (sub (second (second entry)))
         (box-append menu (menu-entry page inner sub)))
       (setf (popover-child inner) menu)
       (connect inner "closed"
                (lambda (inner)
                  (declare (ignore inner))
                  (popover-popdown popover)))
       (connect inner "show"
                (lambda (inner)
                  (align-submenu inner button menu)))
       button))
    (t (composer-choice-button page popover entry))))

(defun make-menu-action-button (page icon tooltip choices)
  "Return a flat button with ICON and TOOLTIP, for the header of PAGE,
that opens a menu of CHOICES, a list of (LABEL ACTION), :SEPARATOR, or
(LABEL (:SUBMENU CHOICES))."
  (let ((button (make-menu-button))
        (popover (make-popover))
        (menu (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (menu-button-icon-name button) icon
          (menu-button-popover button) popover
          (widget-tooltip-text button) tooltip)
    (setf (gir:property button "has-frame") nil)
    (widget-add-css-class button "search-action-bar")
    (widget-add-css-class menu "tight-menu")
    (dolist (choice choices)
      (box-append menu (menu-entry page popover choice)))
    (setf (popover-child popover) menu)
    button))

(defun field-button (page spec)
  "Return the button that SPEC, (ICON TOOLTIP ACTION), says for an input
of PAGE. An ACTION that is (:MENU CHOICES) makes a button that opens a
menu of CHOICES, a list of (LABEL ACTION)."
  (destructuring-bind (icon tooltip action) spec
    (if (eq (first action) :menu)
        (make-menu-action-button page icon tooltip (second action))
        (make-icon-button icon tooltip
                          (lambda () (do-action page action))))))

(defun make-text-field (page field)
  "Return the entry of the text input FIELD of PAGE, noted in it. The
basket takes what is typed, and searches again after the pause it asks
for; Enter does it at once for the first line."
  (let ((entry (make-line (field-placeholder field)))
        (key (field-key field))
        (basket (page-basket page)))
    (setf (gethash key (page-fields page)) entry
          (editable-text entry) (or (basket-field-value basket key) ""))
    (connect entry "changed"
             (lambda (entry)
               (let ((text (editable-text entry)))
                 (unless (equal text (basket-field-value basket key))
                   (setf (basket-field-value basket key) text)
                   (schedule-refresh page key)))))
    (connect entry "activate"
             (lambda (entry)
               (declare (ignore entry))
               (when (basket-field-delay basket key)
                 (incf (page-token page))
                 (basket-refresh basket))))
    entry))

(defun make-toggle-field (page field)
  "Return the toggle button of FIELD of PAGE, noted in it."
  (let ((key (field-key field))
        (basket (page-basket page)))
    (setf (gethash key (page-fields page))
          (widget-of
           (make-toggle (field-label field) (field-tooltip field)
                        (basket-field-value basket key)
                        (lambda (on)
                          (unless (eq (and on t)
                                      (and (basket-field-value basket key)
                                           t))
                            (setf (basket-field-value basket key) on)
                            (sync-fields page)
                            (schedule-refresh page key))))))))

(defun make-reveal-field (page field)
  "Return the toggle button of FIELD of PAGE that shows its group."
  (widget-of
   (make-toggle (field-label field) (field-tooltip field) nil
                (lambda (on)
                  (reveal-group page (field-group field) on)))))

(defun make-arrow-field (page field)
  "Return the button of FIELD of PAGE that shows its group, which reaches
over the inputs, as it does in VS Code."
  (let ((arrow (make-button :icon-name "yogi-chevron-right-symbolic"))
        (group (field-group field)))
    (setf (widget-tooltip-text arrow) (field-tooltip field))
    (widget-add-css-class arrow "flat")
    (widget-add-css-class arrow "search-arrow")
    (note-group page group nil arrow)
    (connect arrow "clicked"
             (lambda (button)
               (declare (ignore button))
               (reveal-group page group
                             (not (group-open-p page group)))))
    arrow))

(defun sync-fields (page)
  "Make the widgets of the inputs of PAGE show what the basket holds:
the text of each line, when it differs, and which toggles can be used."
  (let ((basket (page-basket page)))
    (dolist (field (basket-fields basket))
      (let ((widget (gethash (field-key field) (page-fields page))))
        (when widget
          (case (field-kind field)
            (:text (let ((text (or (basket-field-value
                                    basket (field-key field))
                                   "")))
                     (unless (equal text (editable-text widget))
                       (setf (editable-text widget) text))))
            (:toggle (gir:invoke (widget 'set-sensitive)
                                 (and (basket-field-enabled-p basket field)
                                      t)))))))))

(defun fields-where (fields predicate)
  "Return those of FIELDS that PREDICATE, a function of one, is true of."
  (remove-if-not predicate fields))

(defun make-input-block (page fields)
  "Return the lines of the inputs of PAGE, one under the other, as VS Code
has them: each line of text with the toggles that are within it inside
its border, and the lines of a group, which start hidden."
  (let ((inputs (make-box :orientation +orientation-vertical+ :spacing 4)))
    (setf (widget-hexpand-p inputs) t)
    (dolist (field (fields-where fields
                                 (lambda (f) (eq (field-kind f) :text))))
      (unless (eq (field-group field) :details)
        (let* ((entry (make-text-field page field))
               (within (mapcar (lambda (toggle)
                                 (make-toggle-field page toggle))
                               (fields-where
                                fields
                                (lambda (f)
                                  (and (eq (field-kind f) :toggle)
                                       (eq (field-within f)
                                           (field-key field)))))))
               (buttons (mapcar (lambda (spec) (field-button page spec))
                                (field-buttons field)))
               (box (apply #'make-field-box entry
                           (append within buttons))))
          (box-append inputs box)
          (when (field-group field)
            (note-group page (field-group field) box)))))
    inputs))

(defun make-query-row (page fields)
  "Return the row of PAGE with the inputs, and, at their start, the button
that shows the group over them, if there is one."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 2)))
    (setf (widget-margin-start row) 4
          (widget-margin-end row) 8
          (widget-margin-top row) 4)
    (let ((arrow (find :arrow fields :key #'field-kind)))
      (when arrow
        (box-append row (make-arrow-field page arrow))))
    (box-append row (make-input-block page fields))
    row))

(defun make-mode-row (page fields)
  "Return the row of PAGE with the toggles that are no part of a line, and
at its end the buttons that show a group."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 2))
        (spacer (make-box :orientation +orientation-horizontal+
                          :spacing 0)))
    (setf (widget-hexpand-p spacer) t
          (widget-margin-start row) 8
          (widget-margin-end row) 8
          (widget-margin-top row) 4)
    (dolist (field (fields-where fields
                                 (lambda (f)
                                   (and (eq (field-kind f) :toggle)
                                        (null (field-within f))))))
      (box-append row (make-toggle-field page field)))
    (box-append row spacer)
    (dolist (field (fields-where fields
                                 (lambda (f) (eq (field-kind f) :reveal))))
      (box-append row (make-reveal-field page field)))
    row))

(defun make-details (page fields)
  "Return the lines of PAGE that are in the group of details, each under
its caption, which start hidden."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 2)))
    (dolist (field (fields-where
                    fields
                    (lambda (f)
                      (and (eq (field-kind f) :text)
                           (eq (field-group f) :details)))))
      (let* ((entry (make-text-field page field))
             (row (make-box :orientation +orientation-horizontal+
                            :spacing 2))
             (line (make-field-box entry)))
        (setf (widget-margin-start row) 8
              (widget-margin-end row) 8)
        (box-append box (make-caption (field-label field)))
        (box-append row line)
        (dolist (spec (field-buttons field))
          (box-append row (field-button page spec)))
        (box-append box row)))
    (note-group page :details box)
    box))


;;; Pages

(define-setting :basket-scroll-beyond-last-row t
  :type 'boolean
  :documentation "True to leave blank room under the last row of a section
of the sidebar that scrolls, as high as the section, so that the rows keep
their place when the section is made higher or lower, as the text of a
pane does. False to stop the scrolling at the last row, which scrolls the
rows when the section grows.")

(defconstant +row-space-priority+ 100
  "The priority at which the room under the last row is fitted: once the
window has laid out what it shows, and before it draws it.")

(defun fit-row-space (scroller list-box)
  "Give LIST-BOX, in SCROLLER, the blank room under its last row that the
setting :BASKET-SCROLL-BEYOND-LAST-ROW asks for: as high as the section,
less one row, but only for a section that scrolls, and whose rows are more
than it shows. The rows then keep their place when the section changes its
height. None when the setting is false."
  (let* ((adjustment (gir:property scroller "vadjustment"))
         (page (gir:property adjustment "page-size"))
         (upper (gir:property adjustment "upper"))
         (margin (widget-margin-bottom list-box))
         (first (list-box-get-row-at-index list-box 0))
         (scrolls (eql (nth-value 2 (gir:invoke (scroller 'get-policy)))
                       +policy-type-automatic+))
         (overflows (> (- upper margin) page))
         (wanted (if (and scrolls overflows first
                          (setting :basket-scroll-beyond-last-row))
                     (max 0 (round (- page (widget-height first))))
                     0)))
    (unless (eql wanted margin)
      (setf (widget-margin-bottom list-box) wanted))))

(defun watch-row-space (scroller list-box)
  "Fit the room under the last row of LIST-BOX, in SCROLLER, whenever the
height of the section or of its rows changes, once for any number of
changes."
  (let* ((pending nil)
         (fit (lambda (&rest arguments)
                (declare (ignore arguments))
                (unless pending
                  (setf pending t)
                  (glib:idle-add
                   (lambda ()
                     (setf pending nil)
                     (fit-row-space scroller list-box)
                     nil)
                   +row-space-priority+))))
         (adjustment (gir:property scroller "vadjustment")))
    (connect adjustment "notify::page-size" fit)
    (connect adjustment "notify::upper" fit)))

(defun make-rows-list (page)
  "Return the scrolled window of the rows of PAGE, which sets its list."
  (let ((list-box (make-list-box))
        (scroller (make-scrolled-window)))
    (widget-add-css-class list-box "navigation-sidebar")
    (setf (page-list-box page) list-box
          (page-scroller page) scroller
          (scrolled-window-min-content-width scroller) 120
          (scrolled-window-policy scroller)
          (list +policy-type-external+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (watch-row-space scroller list-box)
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let ((index (list-box-row-index row)))
                 (when (< -1 index (length (page-rows page)))
                   (activate-item
                    page (row-item (car (aref (page-rows page)
                                              index))))))))
    (connect list-box "row-selected"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when row
                 (let ((index (list-box-row-index row)))
                   (when (< -1 index (length (page-rows page)))
                     (let ((peek (item-peek
                                  (row-item (car (aref (page-rows page)
                                                       index))))))
                       (when peek
                         (do-action page peek))))))))
    scroller))

(defun composer-choice-button (page popover choice)
  "Return the flat button of the menu of POPOVER for CHOICE, a (LABEL
ACTION) list of a composer of PAGE."
  (destructuring-bind (label action) choice
    (let ((button (make-button))
          (text (make-label :str label)))
      (setf (label-xalign text) 0.0
            (button-child button) text)
      (widget-add-css-class button "flat")
      (connect button "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (popover-popdown popover)
                 (do-action page action)))
      button)))

(defun make-split-button (page main groups &optional (enabled t))
  "Return a button for PAGE that does MAIN, a (LABEL ACTION), with an arrow
beside it that opens a menu of the choices in GROUPS, lists of (LABEL
ACTION), with a separator between the lists. When ENABLED is false the
button is dimmed and does nothing, and the arrow goes on opening its
menu."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 0))
        (button (make-button))
        (content (make-box :orientation +orientation-horizontal+
                           :spacing 6))
        (check (make-image :icon-name "object-select-symbolic"))
        (arrow (make-menu-button))
        (popover (make-popover))
        (menu (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-hexpand-p button) t
          (image-pixel-size check) 14
          (widget-halign content) +align-center+
          (button-child button) content
          (menu-button-icon-name arrow) "yogi-chevron-down-symbolic"
          (menu-button-popover arrow) popover
          (widget-tooltip-text arrow) "More Actions...")
    (box-append content check)
    (let ((text (make-label :str (first main))))
      (setf (gir:property text "ellipsize") 3
            (widget-hexpand-p text) nil)
      (box-append content text))
    (widget-add-css-class button "commit-main")
    (widget-add-css-class arrow "commit-arrow")
    (unless enabled
      (setf (widget-sensitive-p button) nil)
      (widget-add-css-class row "commit-idle"))
    (widget-add-css-class menu "tight-menu")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (do-action page (second main))))
    (loop :for group :in groups
          :for first := t :then nil
          :do (unless first
                (box-append menu (make-separator
                                  :orientation +orientation-horizontal+)))
              (dolist (choice group)
                (box-append menu
                            (composer-choice-button page popover choice))))
    (setf (popover-child popover) menu)
    (box-append row button)
    (box-append row arrow)
    row))

(defun update-split-button (page composer)
  "Draw the button of the box of PAGE as COMPOSER says, when it is not
drawn so already."
  (let ((holder (gethash :composer-button (page-fields page)))
        (shape (list (composer-main composer) (composer-groups composer)
                     (composer-enabled composer))))
    (when (and holder (not (equal shape (gethash :composer-shape
                                                 (page-fields page)))))
      (setf (gethash :composer-shape (page-fields page)) shape)
      (loop :for child := (gir:invoke (holder 'get-first-child))
            :while child
            :do (box-remove holder child))
      (box-append holder (make-split-button
                          page (composer-main composer)
                          (composer-groups composer)
                          (composer-enabled composer))))))

(defconstant +composer-height-limit+ 160
  "The most height, in pixels, the box to write a message in grows to.")

(defun fit-composer (view scroller follow placeholder)
  "Give SCROLLER, which holds the text VIEW of a composer, the height of
the text in it, up to its maximum, so that the box is snug around what
is written, and show the text from its top when all of it fits. When it
does not fit and FOLLOW is true, keep the cursor in sight. While the
PLACEHOLDER shows, the box is as high as it is, wrapped."
  (let ((width (gir:invoke (view 'get-width))))
    (when (plusp width)
      (let* ((wanted (max (nth-value 2 (gir:invoke (view 'measure)
                                                   +orientation-vertical+
                                                   width))
                          (if (widget-visible-p placeholder)
                              (+ 4 (nth-value
                                    2 (gir:invoke (placeholder 'measure)
                                                  +orientation-vertical+
                                                  (max 1 (- width 6)))))
                              0)))
             (height (min wanted +composer-height-limit+)))
        (setf (scrolled-window-policy scroller)
              (list +policy-type-never+
                    (if (> wanted +composer-height-limit+)
                        +policy-type-automatic+
                        +policy-type-external+)))
        (unless (eql height (gir:property scroller "min-content-height"))
          (setf (gir:property scroller "min-content-height") height))
        (let* ((adjustment (gir:property scroller "vadjustment"))
               (value (gir:invoke (adjustment 'get-value)))
               (last (max 0 (- (gir:invoke (adjustment 'get-upper))
                               height)))
               (buffer (text-view-buffer view)))
          (cond ((<= wanted +composer-height-limit+)
                 (unless (zerop value)
                   (gir:invoke (adjustment 'set-value) 0d0)))
                ((and follow
                      (= (gir:property buffer "cursor-position")
                         (length (text-buffer-text buffer))))
                 (gir:invoke (adjustment 'set-value) (float last 1d0)))
                ((> value last)
                 (gir:invoke (adjustment 'set-value)
                             (float last 1d0)))))))))

(defun fit-composer-later (view scroller pending follow placeholder)
  "Fit the composer of VIEW and SCROLLER, as FIT-COMPOSER does for
FOLLOW and PLACEHOLDER, once the layout is done, unless the cell
PENDING says that this is already waiting."
  (unless (car pending)
    (setf (car pending) t)
    (glib:idle-add (lambda ()
                     (setf (car pending) nil)
                     (fit-composer view scroller follow placeholder)
                     nil))))

(defun make-composer-box (page composer)
  "Return the box of PAGE to write a message in, as COMPOSER says, with
the button under it, as the source control view of VS Code has. What is
written is the value of the input of the basket that the composer names,
and Control+Enter does what the button does."
  (let* ((key (composer-key composer))
         (basket (page-basket page))
         (box (make-box :orientation +orientation-vertical+ :spacing 6))
         (view (make-text-view))
         (scroller (make-scrolled-window))
         (overlay (make-overlay))
         (field (make-box :orientation +orientation-horizontal+
                          :spacing 0))
         (placeholder (make-label :str (composer-placeholder composer)))
         (buffer (text-view-buffer view))
         (keys (make-event-controller-key))
         (fit-pending (list nil)))
    (setf (gir:property view "wrap-mode") 3
          (gir:property view "left-margin") 6
          (gir:property view "right-margin") 6
          (gir:property view "top-margin") 4
          (gir:property view "bottom-margin") 4
          (scrolled-window-child scroller) view
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-external+)
          (scrolled-window-min-content-height scroller) 22
          (scrolled-window-max-content-height scroller)
          +composer-height-limit+
          (gir:property scroller "propagate-natural-height") t
          (widget-hexpand-p scroller) t
          (label-xalign placeholder) 0.0
          (label-wrap-p placeholder) t
          (widget-halign placeholder) +align-start+
          (widget-valign placeholder) +align-start+
          (widget-margin-start placeholder) 6
          (widget-margin-top placeholder) 4
          (gir:property placeholder "can-target") nil
          (overlay-child overlay) scroller
          (widget-hexpand-p overlay) t
          (widget-hexpand-p field) t
          (event-controller-propagation-phase keys)
          +propagation-phase-capture+)
    (widget-add-css-class view "commit-text")
    (widget-add-css-class field "search-field")
    (widget-add-css-class placeholder "dim-label")
    (widget-add-css-class placeholder "commit-placeholder")
    (overlay-add-overlay overlay placeholder)
    (box-append field overlay)
    (setf (gethash key (page-fields page)) view
          (text-buffer-text buffer) (or (basket-field-value basket key) "")
          (widget-visible-p placeholder)
          (zerop (length (text-buffer-text buffer))))
    (connect buffer "changed"
             (lambda (buffer)
               (let ((text (text-buffer-text buffer)))
                 (setf (widget-visible-p placeholder) (zerop (length text)))
                 (fit-composer-later view scroller fit-pending nil
                                     placeholder)
                 (unless (equal text (basket-field-value basket key))
                   (setf (basket-field-value basket key) text)))))
    (let ((editing (view-key-handler view)))
      (connect keys "key-pressed"
               (lambda (controller keyval keycode state)
                 (declare (ignore controller keycode))
                 (cond ((equal (chord-string keyval state) "C-Return")
                        (let ((current (basket-composer
                                        (page-basket page))))
                          (when (and current (composer-enabled current))
                            (do-action page
                              (second (composer-main current)))))
                        t)
                       (t (funcall editing keyval state))))))
    (let ((pending fit-pending))
      (loop :for (signal follow) :in '(("changed" t) ("value-changed" nil))
            :do (let ((follow follow))
                  (connect (gir:property scroller "vadjustment") signal
                           (lambda (adjustment)
                             (declare (ignore adjustment))
                             (fit-composer-later view scroller pending
                                                 follow placeholder)))))
      (connect view "map"
               (lambda (widget)
                 (declare (ignore widget))
                 (fit-composer-later view scroller pending t
                                     placeholder))))
    (widget-add-controller field keys)
    (box-append box field)
    (let ((holder (make-box :orientation +orientation-vertical+
                            :spacing 0)))
      (setf (gethash :composer-button (page-fields page)) holder)
      (box-append box holder)
      (update-split-button page composer))
    box))

(defun update-composer (page)
  "Show the box of PAGE to write a message in when its basket has a
composer, making it the first time, and leave it out when it has not."
  (let ((holder (page-composer page)))
    (when holder
      (let ((composer (basket-composer (page-basket page))))
        (cond ((null composer)
               (setf (widget-visible-p holder) nil))
              (t
               (unless (gethash :composer (page-fields page))
                 (box-append holder (make-composer-box page composer))
                 (setf (gethash :composer (page-fields page)) t))
               (setf (widget-visible-p holder) t)))))))

(defun sync-composer (page)
  "Make the box of PAGE to write a message in hold what its basket does."
  (let* ((composer (basket-composer (page-basket page)))
         (view (and composer
                    (gethash (composer-key composer) (page-fields page)))))
    (when composer
      (update-split-button page composer))
    (when (and view (not (eq view t)))
      (let ((text (or (basket-field-value (page-basket page)
                                          (composer-key composer))
                      ""))
            (buffer (text-view-buffer view)))
        (unless (equal text (text-buffer-text buffer))
          (setf (text-buffer-text buffer) text))))))

(defun make-composed-body (page scroller)
  "Return the box that holds SCROLLER, the rows of PAGE, under a box, which
PAGE-COMPOSER of PAGE is, for what to write a message in."
  (let ((body (make-box :orientation +orientation-vertical+ :spacing 0))
        (holder (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (page-composer page) holder
          (widget-visible-p holder) nil
          (widget-margin-start holder) 8
          (widget-margin-end holder) 8
          (widget-margin-top holder) 6
          (widget-margin-bottom holder) 8)
    (box-append body holder)
    (box-append body scroller)
    body))

(defun make-page-content (page)
  "Return what PAGE is drawn in: its list, with the inputs over it for a
basket of fields, and the title, with the buttons of the basket, over
both."
  (let* ((basket (page-basket page))
         (box (make-box :orientation +orientation-vertical+ :spacing 0))
         (scroller (make-rows-list page)))
    (cond
      ((eq (basket-shape basket) :fields)
       (let* ((fields (basket-fields basket))
              (status (make-label :str "")))
         (setf (page-status page) status
               (label-xalign status) 0.0
               (widget-margin-start status) 12
               (widget-margin-top status) 6
               (widget-margin-bottom status) 4
               (widget-margin-end status) 8
               (gir:property status "ellipsize") 3)
         (widget-add-css-class status "dim-label")
         (widget-add-css-class status "caption")
         (widget-add-css-class (page-list-box page) "search-results")
         (let ((body (make-box :orientation +orientation-vertical+
                               :spacing 0)))
           (setf (widget-vexpand-p body) t)
           (box-append body (make-query-row page fields))
           (box-append body (make-mode-row page fields))
           (box-append body (make-details page fields))
           (box-append body status)
           (box-append body scroller)
           (box-append box
                       (make-section
                        (string-upcase (basket-title basket)) body t
                        :grow t
                        :actions (mapcar (lambda (spec)
                                           (field-button page spec))
                                         (basket-actions basket)))))
         ;; The history of searches has no rows yet.
         (box-append box (make-section
                          "HISTORY"
                          (make-box :orientation +orientation-vertical+
                                    :spacing 0)
                          t))))
      ((typep basket 'nested-basket)
       (box-append box scroller))
      (t
       (widget-add-css-class (page-list-box page) "project-tree")
       (multiple-value-bind (section heading show sash)
           (make-section ""
                         scroller t :grow t
                         :on-toggle (lambda (open)
                                      (basket-toggled basket open))
                         :actions
                         (mapcar (lambda (spec)
                                   (destructuring-bind (icon tooltip action)
                                       spec
                                     (make-action-button
                                      icon tooltip
                                      (lambda ()
                                        (do-action page action)))))
                                 (basket-actions basket)))
         (setf (page-section page) section
               (page-heading page) heading
               (page-show page) show
               (page-sash page) sash)
         (box-append box section))))
    (let ((note (make-note-box (basket-title basket)
                               (or (basket-note basket) "")))
          (splash (make-box :orientation +orientation-vertical+
                            :spacing 12)))
      (setf (page-note page) note
            (widget-visible-p note) nil
            (widget-margin-start splash) 12
            (widget-margin-end splash) 12
            (widget-margin-top splash) 12
            (widget-visible-p splash) nil
            (page-splash page) splash)
      (box-append box note)
      (box-append box splash))
    box))

(defun make-footer (frame name basket &optional remember toggled)
  "Return the page of BASKET, one of the footers of the page called NAME
in FRAME, as a section that can be shut. With REMEMBER true the page notes
whether the user has it open, for a basket that has no state of that.
TOGGLED, a function of no arguments, is called after the section is shut or
opened, once the page has noted it."
  (let* ((page (make-instance 'basket-page :frame frame :name name
                                           :basket basket))
         (body (make-rows-list page))
         (list-box (page-list-box page)))
    (declare (ignore body))
    (widget-add-css-class list-box "project-tree")
    (multiple-value-bind (section heading show sash progress badge)
        (make-section (string-upcase (basket-title basket))
                      (if (typep basket 'yogit-section)
                          (make-composed-body page (page-scroller page))
                          (page-scroller page))
                      (basket-open-p basket)
                      :on-toggle (lambda (open)
                                   (when remember
                                     (setf (page-open page) open))
                                   (basket-toggled basket open)
                                   (when toggled
                                     (funcall toggled)))
                      :actions (mapcar (lambda (spec)
                                         (field-button page spec))
                                       (basket-actions basket)))
      (setf (page-heading page) heading
            (page-badge page) badge
            (widget-vexpand-p (page-scroller page)) nil
            (scrolled-window-policy (page-scroller page))
            (list +policy-type-external+ +policy-type-never+)
            (page-widget page) section
            (page-show page) show
            (page-progress page) progress
            (page-sash page) sash))
    (setf (gir:property list-box "activate-on-single-click") t)
    (unless remember
      ;; A footer of its own, as the BASKET of the editor, has room under
      ;; its last row, which is not a section of a nested basket.
      (setf (widget-margin-bottom (page-scroller page)) 24))
    (watch-basket basket (lambda () (schedule-fill page)))
    (when (typep basket 'drives)
      (follow-mounts basket (page-widget page)))
    page))

(defun shares-room-p (basket)
  "True when the sections of BASKET, a nested basket, share the room of
the page, so that the last that is open takes what is left and the shut
ones are at the bottom."
  (or (typep basket 'yogit-basket) (typep basket 'buffers-basket)
      (typep basket 'places-basket) (typep basket 'extensions-basket)))

(defun footer-drawn-open-p (page footer)
  "True when the section of FOOTER, a footer of PAGE, is drawn open. In
the places and the buffers that is whether its body is shown, which an
empty section has not, though it is to be open; elsewhere it is whether it
is to be open."
  (if (and (raising-p (page-basket page))
           (page-scroller footer))
      (widget-visible-p (page-scroller footer))
      (footer-open-p page footer)))

(defun raising-p (basket)
  "True when the sections of BASKET are put in order by how they are
drawn: the places, and the buffers, whose projects drop to the bottom when
they are shut."
  (or (typep basket 'places-basket) (typep basket 'buffers-basket)
      (typep basket 'extensions-basket)))

(defun pinned-count (basket)
  "How many sections of BASKET stay on top, shut or not: the favorites and
the drives of the places, the general buffers, and both sections of the
extensions, which stay in their order, Disabled under Extensions, whether
it is open or shut."
  (if (typep basket 'buffers-basket)
      1
      2))

(defun raise-open-footers (page footers)
  "Return FOOTERS, the footers of PAGE, a page of places or of buffers, in
order: those that stay on top, shut or not (see PINNED-COUNT), and then
those that are drawn open, and then those that are drawn shut, each in the
order that the basket of PAGE has its members in, whatever order they were
in."
  (let* ((members (basket-members (page-basket page)))
         (sorted (stable-sort (copy-list footers) #'<
                              :key (lambda (footer)
                                     (position (page-basket footer)
                                               members))))
         (pinned (pinned-count (page-basket page)))
         (rest (nthcdr pinned sorted)))
    (append (subseq sorted 0 (min pinned (length sorted)))
            (remove-if-not (lambda (footer)
                             (footer-drawn-open-p page footer))
                           rest)
            (remove-if (lambda (footer)
                         (footer-drawn-open-p page footer))
                       rest))))

(defun raise-footers (page)
  "Put the sections of PAGE, a page of places, in the order that
RAISE-OPEN-FOOTERS gives, if they are not in it, after one was shut or
opened, or filled or emptied. The sections stay where they are in their
box, and only move, so the one that was clicked is never taken out while it
handles the click."
  (let ((footers (raise-open-footers page (page-footers page))))
    (unless (equal footers (page-footers page))
      (let ((box (page-footer-box page))
            (before nil))
        (setf (page-footers page) footers)
        (dolist (footer footers)
          (gir:invoke (box 'reorder-child-after) (page-widget footer)
                      before)
          (setf before (page-widget footer)))
        (update-dividers page)))))

(defun sync-footers (page frame name inner)
  "Make the footers of PAGE what its basket says: those of the baskets that
were footers keep their pages, and with them what the user did to them, a
page is made for each other, and the sections are put in INNER in the
order of the baskets. Return the pages that were made, and those that are
gone."
  (let* ((basket (page-basket page))
         (members-p (page-members-p page))
         (old (page-footers page))
         (fresh '())
         (footers
           (mapcar (lambda (member)
                     (or (find member old :key #'page-basket)
                         (let ((sub (make-footer
                                     frame name member members-p
                                     (and members-p
                                          (shares-room-p basket)
                                          (lambda ()
                                            (when (raising-p basket)
                                              (raise-footers page))
                                            (share-room page))))))
                           (push sub fresh)
                           sub)))
                   (if members-p
                       (basket-members basket)
                       (basket-footers basket)))))
    (when (and members-p (raising-p basket))
      (setf footers (raise-open-footers page footers)))
    (dolist (footer old)
      (box-remove inner (page-widget footer)))
    (dolist (footer footers)
      (box-append inner (page-widget footer)))
    (setf (page-footers page) footers
          (page-footer-box page) inner)
    (values (nreverse fresh)
            (remove-if (lambda (footer) (member footer footers)) old))))

(defun rebuild-footers (page frame name inner)
  "Draw the sections of PAGE again, after its basket has others than it
had: the pages of the sections that are gone are let go, and the pages of
the new ones are made and filled."
  (multiple-value-bind (fresh gone) (sync-footers page frame name inner)
    (let ((lists (mapcar #'page-list-box gone)))
      (setf (frame-lists frame)
            (remove-if (lambda (entry) (member (cdr entry) lists))
                       (frame-lists frame))))
    (dolist (footer gone)
      (remhash footer (page-heights page)))
    (dolist (footer fresh)
      (attach-sash page footer)
      (push (cons name (page-list-box footer)) (frame-lists frame)))
    (restore-heights page)
    (fill-page page)
    (when (shares-room-p (page-basket page))
      (share-room page))))

(defun make-basket-page (frame name basket)
  "Return the page called NAME that draws BASKET in FRAME, which the
frame notes, and which is made again whenever the basket changes."
  (let* ((page (make-instance 'basket-page :frame frame :name name
                                           :basket basket))
         (inner (make-page-content page))
         (widget inner))
    (setf (page-members-p page) (typep basket 'nested-basket))
    (when (page-members-p page)
      ;; The sections of the members are as high as their rows, and the
      ;; page scrolls when they are more than the window has room for.
      (let ((outer (make-scrolled-window)))
        (setf (scrolled-window-policy outer)
              (list +policy-type-external+ +policy-type-automatic+)
              (widget-vexpand-p outer) t
              (widget-vexpand-p inner) t
              (scrolled-window-child outer) inner
              widget outer)))
    (setf (page-widget page) widget)
    (sync-footers page frame name inner)
    (dolist (part (section-parts page))
      (attach-sash page part))
    (restore-heights page)
    (when (and (page-members-p page) (shares-room-p basket))
      (connect (gir:property widget "vadjustment") "notify::page-size"
               (lambda (adjustment pspec)
                 (declare (ignore adjustment pspec))
                 (share-room page))))
    (register-page frame page)
    (push (cons name (page-list-box page)) (frame-lists frame))
    (dolist (footer (page-footers page))
      (push (cons name (page-list-box footer)) (frame-lists frame)))
    (push (cons name (lambda () (focus-page frame name)))
          (frame-focusers frame))
    (when (typep basket 'buffers-basket)
      ;; The sections are the projects that have files open, which come
      ;; and go.
      (watch-members basket
                     (lambda ()
                       (glib:idle-add
                        (lambda ()
                          (rebuild-footers page frame name inner)
                          nil)))))
    (watch-basket basket (lambda () (schedule-fill page)))
    (when (typep basket 'scribe-basket)
      (follow-tree basket (page-widget page) #'scribe-watched-directories))
    (when (typep basket 'yogit-basket)
      (follow-repository basket (page-widget page)
                         (lambda () (notify-basket basket))
                         (lambda () (update-yogit-count basket))))
    (fill-page page)
    (after-make-page basket page)
    page))

(defun make-sidebar-view (title widget &optional on-page)
  "Return WIDGET, a page of the sidebar, under a header that says TITLE
in capitals, as the sidebar of VS Code says EXPLORER. With ON-PAGE, a
function with no arguments, the header has a flat button at its end,
always shown, that calls it, to show the page of the view."
  (let ((view (make-box :orientation +orientation-vertical+ :spacing 0))
        (header (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (label (make-label :str (string-upcase title))))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-start header) 12
          (widget-margin-end header) 8
          (widget-margin-top header) 6
          (widget-margin-bottom header) 2
          (widget-vexpand-p widget) t)
    (widget-add-css-class label "caption-heading")
    (widget-add-css-class label "sidebar-title")
    (box-append header label)
    (when on-page
      (let ((button (make-action-button
                     "yogi-page-symbolic" "Show Page (C-x v v)" on-page)))
        (setf (widget-valign button) +align-center+)
        (box-append header button)))
    (box-append view header)
    (box-append view widget)
    view))

(defun make-sidebar (frame entries &optional on-page)
  "Return the stack of the views of the sidebar of FRAME, a page for the
basket of each of ENTRIES, the rail entries of the core, which FRAME
keeps, each under a header of its title. It shows the first. ON-PAGE,
if given, is called with the name of a view when the button of its header
asks for its page."
  (let ((stack (gtk:make-stack)))
    (setf (frame-rail frame) entries)
    (dolist (entry entries)
      (let ((page (make-basket-page frame (rail-entry-name entry)
                                    (rail-entry-basket entry)))
            (name (rail-entry-name entry)))
        (gtk:stack-add-named stack
                             (make-sidebar-view
                              (rail-entry-title entry)
                              (page-widget page)
                              (and on-page
                                   (lambda () (funcall on-page name))))
                             name)))
    (setf (stack-visible-child-name stack)
          (rail-entry-name (first entries)))
    stack))

(defun show-page (frame name)
  "Show the page called NAME in the sidebar of FRAME, which is shown if it
was hidden. Return the page, or NIL when there is no sidebar."
  (let ((sidebar (frame-sidebar frame))
        (page (find-page frame name)))
    (when (and sidebar page)
      (setf (stack-visible-child-name sidebar) name)
      (unless (widget-visible-p sidebar)
        (funcall (frame-toggle frame)))
      page)))


(defun follow-rail (frame name)
  "Show the page NAME in the sidebar of FRAME, if there is one and it is
shown. A hidden sidebar stays hidden."
  (let ((sidebar (frame-sidebar frame)))
    (when (and sidebar
               (widget-visible-p sidebar)
               (find-page frame name))
      (setf (stack-visible-child-name sidebar) name))))

(defun follow-pane (frame)
  "Show in the sidebar of FRAME the view that owns the buffer of its
active pane, as RAIL-VIEW-OF tells. Any other buffer leaves it as it is."
  (let ((name (rail-view-of (pane-buffer (frame-active frame)))))
    (when name
      (follow-rail frame name))))

(pushnew 'follow-pane *pane-selected-functions*)

;;; Focus

(defun selectable-row (list-box index)
  "Return the row of LIST-BOX at INDEX if it can be chosen, or NIL."
  (let ((row (list-box-get-row-at-index list-box index)))
    (and row (list-box-row-selectable-p row) row)))

(defun first-selectable (list-box)
  "Return the first row of LIST-BOX that can be chosen, or NIL."
  (loop :for index :from 0
        :for row := (list-box-get-row-at-index list-box index)
        :while row
        :when (list-box-row-selectable-p row)
          :return row))

(defun shown-buffer-row (page frame)
  "Return the row of the list of PAGE that holds the buffer that the
active pane of FRAME shows, which only the list of the buffers has, or
NIL."
  (let* ((buffer (pane-buffer (frame-active frame)))
         (at (position-if (lambda (pair)
                            (let ((item (row-item (car pair))))
                              (and (typep item 'buffer-item)
                                   (eq buffer (buffer-item-buffer item)))))
                          (page-rows page))))
    (and at (selectable-row (page-list-box page) at))))

(defun shown-footer-row (page frame)
  "Return the row of a section of PAGE that holds the buffer that the
active pane of FRAME shows, and the page of that section, or NIL."
  (dolist (footer (page-footers page))
    (let ((row (shown-buffer-row footer frame)))
      (when row
        (return (values row footer))))))

(defun focus-page (frame name)
  "Give the focus to the page called NAME of FRAME: to the line of a
search, or to the row of the buffer that is shown, or the row chosen, or
the first one. Return true when there was something to give it to."
  (let* ((page (let ((page (find-page frame name)))
                 (when page
                   (fill-scheduled page))
                 page))
         (line (and page (gethash :query (page-fields page))))
         (list-box (and page (page-list-box page)))
         (row (and list-box (or (shown-buffer-row page frame)
                                (list-box-selected-row list-box)
                                (first-selectable list-box)))))
    (cond (line (set-zone frame :sidebar)
                (widget-grab-focus line)
                t)
          (row (set-zone frame :sidebar)
               (list-box-select-row list-box row)
               (widget-grab-focus row)
               t)
          ((and page (shown-footer-row page frame))
           (multiple-value-bind (row footer) (shown-footer-row page frame)
             (set-zone frame :sidebar)
             (list-box-select-row (page-list-box footer) row)
             (widget-grab-focus row)
             t))
          (t (let ((footer (find-if
                            (lambda (footer)
                              (first-selectable (page-list-box footer)))
                            (page-footers page))))
               (when footer
                 (let ((row (first-selectable (page-list-box footer))))
                   (set-zone frame :sidebar)
                   (list-box-select-row (page-list-box footer) row)
                   (widget-grab-focus row)
                   t)))))))

(defun visible-page (frame)
  "Return the page of FRAME that the sidebar shows, or NIL."
  (let ((sidebar (frame-sidebar frame)))
    (and sidebar
         (find-page frame (stack-visible-child-name sidebar)))))

(defun focused-list (frame window)
  "Return the list of the visible page of FRAME that has the focus of
WINDOW inside it, or NIL, with the page as the second value."
  (let ((page (visible-page frame))
        (focus (window-focus window)))
    (when (and page focus)
      (dolist (candidate (cons page (page-footers page)))
        (when (widget-is-ancestor focus (page-list-box candidate))
          (return (values (page-list-box candidate) candidate)))))))

(defun step-row (page step)
  "Choose the row of PAGE STEP rows from the chosen one, which is 1 or
-1, passing over those that cannot be chosen, and give it the focus. With
none chosen, the first is."
  (let* ((list-box (page-list-box page))
         (selected (list-box-selected-row list-box)))
    (loop :for index := (if selected
                            (+ (list-box-row-index selected) step)
                            0)
            :then (+ index step)
          :while (>= index 0)
          :do (let ((row (list-box-get-row-at-index list-box index)))
                (unless row
                  (return))
                (when (list-box-row-selectable-p row)
                  (list-box-select-row list-box row)
                  (widget-grab-focus row)
                  (return))))
    t))

(defun key-page (view)
  "Return the page that the keys of the sidebar are for, and the list in
it that has the focus, for VIEW."
  (let* ((frame (pane-frame view))
         (window (and frame (gtk:widget-root (frame-sidebar frame)))))
    (when window
      (multiple-value-bind (list-box page) (focused-list frame window)
        (declare (ignore list-box))
        page))))

(defmethod view-special-buffer ((view pane))
  "The special buffer of the basket that has the focus in the sidebar of
VIEW, when one has it."
  (let ((page (key-page view)))
    (and page (basket-buffer-for (page-basket page)))))

(defmethod special-next ((buffer basket-buffer) view)
  "Choose the row below the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page 1) :pass)))

(defmethod special-previous ((buffer basket-buffer) view)
  "Choose the row above the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page -1) :pass)))

(defmethod special-leave ((buffer basket-buffer) view)
  "Give the focus back to the pane."
  (let ((frame (pane-frame view)))
    (focus-entries view)
    (when frame
      (set-zone frame :pane)
      (pane-selected frame))
    t))

(defmethod special-open ((buffer basket-buffer) view)
  "Do what the chosen row of the sidebar says, and give the focus back to
the pane when that goes to a place, a file or a buffer."
  (let* ((page (key-page view))
         (item (and page (selected-item page))))
    (cond ((null item) :pass)
          ((member (first (item-action item)) '(:toggle)) :pass)
          (t (activate-item page item)
             (when (member (first (item-action item))
                           '(:visit :open :buffer))
               (focus-entries view)
               (focus-zone view :pane))
             t))))

(defmethod special-refresh ((buffer basket-buffer) view)
  "Make the basket that has the focus in the sidebar work its rows out
again, so that the tree shows what is on disk."
  (let ((page (key-page view)))
    (cond ((null page) :pass)
          (t (basket-refresh (page-basket page))
             t))))

(defun reselect-row (page index)
  "Choose the row of PAGE at INDEX, or the nearest one above it that can
be chosen, and give it the focus, so that the keys go on from where they
were when the rows were made again."
  (let ((list-box (page-list-box page)))
    (loop :for at :from index :downto 0
          :do (let ((row (list-box-get-row-at-index list-box at)))
                (when (and row (list-box-row-selectable-p row))
                  (list-box-select-row list-box row)
                  (widget-grab-focus row)
                  (return))))))

(defun run-item-operation (view operation)
  "Do OPERATION, such as :STAGE, to the chosen row of the sidebar, when it
has such an operation. Return true when it did, and :PASS when not, so
that the key is for something else. The rows are made again by what was
done, and the one at the place of the chosen row is chosen then."
  (let* ((page (key-page view))
         (item (and page (selected-item page)))
         (action (and item (item-operation item operation)))
         (selected (and action
                        (list-box-selected-row (page-list-box page))))
         (index (and selected (list-box-row-index selected))))
    (cond (action
           (do-action page action item)
           (glib:idle-add (lambda ()
                            (reselect-row page index)
                            nil))
           t)
          (t :pass))))

(define-command :yogit-stage (view)
  "Stage the chosen change of the list of changes."
  (run-item-operation view :stage))

(define-command :yogit-unstage (view)
  "Unstage the chosen change of the list of changes."
  (run-item-operation view :unstage))

(define-command :yogit-discard (view)
  "Discard the chosen change of the list of changes, after asking."
  (run-item-operation view :discard))

(define-command :yogit-fetch (view)
  "Fetch from every remote, from a commit of the graph, as Magit does."
  (run-item-operation view :fetch))

(define-command :yogit-pull (view)
  "Pull, from a commit of the graph, as Magit does."
  (run-item-operation view :pull))

(define-command :yogit-push (view)
  "Push, from a commit of the graph, as Magit does."
  (run-item-operation view :push))

(define-command :yogit-current (view)
  "Go to the commit at HEAD, from a commit of the graph."
  (run-item-operation view :current))

(define-command :scribe-rename (view)
  "Type a new name for the chosen row of the project tree, in the row."
  (let* ((page (key-page view))
         (item (and page (selected-item page))))
    (cond ((not (typep item 'file-item)) :pass)
          (t (basket-act (page-basket page) :rename item)
             t))))

(bind-key :yogit-basket "s" :yogit-stage)
(bind-key :yogit-basket "u" :yogit-unstage)
(bind-key :yogit-basket "k" :yogit-discard)
(bind-key :yogit-basket "f" :yogit-fetch)
(bind-key :yogit-basket "F" :yogit-pull)
(bind-key :yogit-basket "P" :yogit-push)
(bind-key :yogit-basket "j" :yogit-current)
(bind-key :scribe-basket "F2" :scribe-rename)
(bind-key :scribe-basket "r" :scribe-rename)
(bind-key :places-basket "F2" :scribe-rename)
(bind-key :places-basket "r" :scribe-rename)

(defun connect-sidebar-keys (source window)
  "Make the keys of the keymap of the basket that has the focus in the
sidebar work in WINDOW, for the view that SOURCE stands for, while a list
of the sidebar has the focus, except after the keys of a prefix, such as
C-x, which the key that goes with it is awaited for."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (pane-frame view))
                         (list-box (and frame
                                        (frame-sidebar frame)
                                        (focused-list frame window))))
                    (and list-box
                         (not *sidebar-typing*)
                         (not (frame-prefix frame))
                         (let ((buffer (view-special-buffer view)))
                           (and buffer
                                (buffer-keymap buffer)
                                (run-key (buffer-keymap buffer)
                                         keyval state view))))))))


;;; Bookmarks

(defun show-star (view)
  "Fill the ribbon of VIEW when its location is among the bookmarks."
  (let ((button (pane-view-bookmark-button view))
        (bookmarks (view-bookmarks view)))
    (when (and button bookmarks)
      (let ((starred (bookmarks-member-p
                      bookmarks (directory-location
                             (pane-directory view)))))
        (setf (button-icon-name button)
              (if starred "yogi-bookmarked-symbolic" "yogi-bookmark-symbolic")
              (widget-tooltip-text button)
              (if starred
                  "Remove this folder from the bookmarks (Ctrl+D)"
                  "Bookmark this folder (Ctrl+D)"))))))

(defun mark-location (page location)
  "Choose the row of the places of PAGE that goes to LOCATION, if there is
one, in whichever of its sections it is, and no row when there is not."
  (let ((found nil))
    (dolist (part (if (page-members-p page)
                      (page-footers page)
                      (list page)))
      (let ((list-box (page-list-box part))
            (at nil))
        (loop :for pair :across (page-rows part)
              :for index :from 0
              :do (let ((action (item-action (row-item (car pair)))))
                    (when (and (null at)
                               (eq (first action) :visit)
                               (string= (second action) location))
                      (setf at index))))
        (if (and at (not found))
            (progn (setf found t)
                   (list-box-select-row
                    list-box (list-box-get-row-at-index list-box at)))
            (list-box-unselect-all list-box))))))

(defun show-baskets (view)
  "Make the places of the window of VIEW list what their baskets hold now,
with the place the browser is at marked, and the star of the minibuffer
filled if that is a bookmark."
  (show-star view)
  (let* ((frame (pane-frame view))
         (page (and frame (find-page frame "places"))))
    (when page
      (fill-page page)
      (mark-location page (directory-location
                           (pane-directory view))))))

(defun make-bookmark-button (view)
  "Return a button, a ribbon, that puts the current place of VIEW among the
bookmarks, or takes it off."
  (let ((button (make-button :icon-name "yogi-bookmark-symbolic")))
    (widget-add-css-class button "flat")
    (setf (pane-view-bookmark-button view) button
          (widget-tooltip-text button) "Bookmark this folder (Ctrl+D)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-bookmark view)))
    button))


(defun make-context-button (view)
  "Return a button, a stack of layers, that puts the current place of VIEW
in the active context, or in one called Default when there is none; the
keys that choose the context are said in its tooltip."
  (let ((button (make-button :icon-name "yogi-context-symbolic")))
    (widget-add-css-class button "flat")
    (setf (widget-tooltip-text button)
          (concatenate 'string "Add this folder to the active context "
                       "(C-x c a); C-x c A chooses one"))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (run-command :context-add (pane-frame view))))
    button))


;;; The generics of the frame

(defmethod rail-show ((frame window-frame) name)
  (and (show-page frame name) t))

(defmethod rail-current ((frame window-frame))
  (let ((sidebar (frame-sidebar frame)))
    (and sidebar
         (widget-visible-p sidebar)
         (stack-visible-child-name sidebar))))

(defmethod rail-focus ((frame window-frame) name)
  (focus-page frame name))

(defmethod rail-focus-hits ((frame window-frame) name)
  (let* ((page (find-page frame name))
         (row (and page
                   (list-box-get-row-at-index (page-list-box page) 0))))
    (when row
      (widget-grab-focus row)
      t)))

(defun page-field (page key)
  "Return the widget of the input KEY of PAGE, or of one of the pages of
its sections, or NIL."
  (let ((field (gethash key (page-fields page))))
    (if (and field (not (eq field t)))
        field
        (some (lambda (footer) (page-field footer key))
              (page-footers page)))))

(defmethod rail-focus-field ((frame window-frame) name key)
  (let* ((page (let ((page (find-page frame name)))
                 (when page
                   (fill-scheduled page))
                 page))
         (field (and page (page-field page key))))
    (when field
      ;; A menu that closed takes the focus back as the command that it
      ;; ran is done.
      (glib:timeout-add 60 (lambda ()
                             (widget-grab-focus field)
                             nil))
      t)))

(defmethod rail-reveal ((frame window-frame) name group)
  (let ((page (find-page frame name)))
    (when page
      (reveal-group page group t))))

(defmethod later ((page basket-page) delay function)
  (if (zerop delay)
      (glib:idle-add (lambda () (funcall function) nil))
      (glib:timeout-add delay (lambda () (funcall function) nil))))


;;; Project View

;;; Making files

(defun make-name-row (frame basket pending depth &optional item)
  "Return the row of the tree in which the name of the new entry that
PENDING says, of the project BASKET, is typed, DEPTH levels in: an icon
and a text entry, where Enter makes it, and Escape, or leaving the entry,
gives up. For a rename, ITEM is the file or directory, and its name is
what the entry holds to begin with."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (entry (make-entry))
         (focus (make-event-controller-focus))
         (icon (make-image
                :icon-name (cond ((null item)
                                  (if (eq (first pending) :directory)
                                      "yogi-chevron-right-symbolic"
                                      "yogi-file-symbolic"))
                                 ((item-directory-p item)
                                  "yogi-chevron-right-symbolic")
                                 (t (file-icon-name (item-name item)))))))
    (flet ((give-up ()
             (when (eq (basket-pending basket) pending)
               (basket-act basket :give-up))))
      (setf (image-pixel-size icon) 14
            (widget-hexpand-p entry) t
            (widget-margin-start box) (+ 6 (* 12 depth))
            (widget-margin-end box) 8
            (widget-margin-top box) 2
            (widget-margin-bottom box) 2)
      (widget-add-css-class entry "tree-name")
      (widget-add-css-class entry "inline-edit")
      (when item
        (setf (editable-text entry) (item-name item)))
      (box-append box icon)
      (box-append box entry)
      (connect entry "activate"
               (lambda (entry)
                 (let ((name (string-trim " " (editable-text entry))))
                   (when (eq (basket-pending basket) pending)
                     (cond ((string= name "")
                            (give-up))
                           ((eq (first pending) :rename)
                            (rename-entry frame basket (second pending)
                                          name))
                           (t
                            (create-entry frame basket (first pending)
                                          (second pending) name)))))))
      (connect-keys entry
                    (lambda (keyval state)
                      (when (cancel-key-p keyval state)
                        (give-up)
                        t)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (give-up)))
      (widget-add-controller entry focus))
    (values box entry)))

(defvar *name-row-watch* nil
  "The function that stops the watch for a click outside the entry of the
row of the tree in which a name is typed, or NIL.")

(defmethod after-fill ((basket scribe-basket) page)
  (let ((pending (basket-pending basket)))
    (when *name-row-watch*
      (funcall *name-row-watch*)
      (setf *name-row-watch* nil))
    (setf *sidebar-typing* (and pending t))
    (when pending
      (let* ((rows (page-rows page))
             (list-box (page-list-box page))
             (rename-p (eq (first pending) :rename))
             (at (position (second pending) rows
                           :key (lambda (pair)
                                  (item-path (row-item (car pair))))
                           :test #'string=))
             (item (and rename-p at (row-item (car (aref rows at)))))
             (depth (cond ((null at) 0)
                          (rename-p (row-depth (car (aref rows at))))
                          (t (1+ (row-depth (car (aref rows at)))))))
             (index (if at (1+ at) 0)))
        (when (or item (not rename-p))
          (multiple-value-bind (box entry)
              (make-name-row (yogi/ui/gtk/basket::page-frame page)
                             basket pending depth item)
            (if rename-p
                (let ((row (list-box-get-row-at-index list-box at)))
                  (setf (list-box-row-child row) box))
                (gir:invoke (list-box 'insert) box index))
            (setf *name-row-watch*
                  (watch-outside-clicks
                   entry
                   (lambda ()
                     (when (eq (basket-pending basket) pending)
                       (basket-act basket :give-up)))))
            (widget-grab-focus entry)
            (when item
              (glib:idle-add
               (lambda ()
                 (widget-grab-focus entry)
                 (select-name entry (item-name item))
                 nil)))))))))

;;; Commands


;;; Rail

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
