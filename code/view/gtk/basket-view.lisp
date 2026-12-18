(defpackage :yogi/view/gtk/basket-view
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:box-append
                #:button-child
                #:button-icon-name
                #:connect
                #:editable-text
                #:image-pixel-size
                #:label-max-width-chars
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
                #:make-button
                #:make-entry
                #:make-image
                #:make-label
                #:make-list-box
                #:make-list-box-row
                #:make-scrolled-window
                #:scrolled-window-child
                #:scrolled-window-min-content-width
                #:scrolled-window-policy
                #:stack-visible-child-name
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-halign
                #:widget-hexpand-p
                #:widget-is-ancestor
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-vexpand-p
                #:widget-visible-p
                #:window-focus)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-actions
                #:basket-editable-p
                #:basket-ejectable-p
                #:basket-field-delay
                #:basket-field-enabled-p
                #:basket-field-value
                #:basket-fields
                #:basket-footers
                #:basket-item-basket
                #:basket-item-open-p
                #:basket-items
                #:basket-note
                #:basket-open-p
                #:basket-collapsible-p
                #:basket-refresh
                #:basket-rows
                #:basket-shape
                #:basket-status
                #:basket-title
                #:basket-toggled
                #:command-item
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
                #:item-branch-p
                #:item-buttons
                #:item-count
                #:item-detail
                #:item-directory-p
                #:item-heading-p
                #:item-icon
                #:item-key
                #:item-name
                #:item-action
                #:item-path
                #:item-peek
                #:notify-basket
                #:make-row
                #:row-depth
                #:row-item
                #:row-open-p
                #:shelf
                #:shelf-add
                #:shelf-member-p
                #:shelf-remove
                #:watch-basket
                #:basket-item)
  (:import-from :yogi/core/rail
                #:buffer-item
                #:find-rail-basket
                #:rail-entry-basket
                #:rail-entry-name)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/files
                #:eject
                #:inside-p
                #:home-directory)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/view/gtk/icons
                #:file-icon-name)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:import-from :yogi/view/gtk/browser-view
                #:*shelf-typing*
                #:act
                #:act-load
                #:browser-view-baskets
                #:browser-view-bookmark-button
                #:browser-view-directory
                #:browser-view-frame
                #:browser-view-status-label
                #:focus-entries
                #:focus-zone
                #:resolve-view)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:frame-focusers
                #:frame-lists
                #:frame-rail
                #:frame-shelf
                #:frame-toggle
                #:pane-selected
                #:set-zone)
  (:import-from :yogi/view/gtk/buffer-view
                #:go-to-buffer
                #:open-text-file
                #:peek-buffer)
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
           #:show-page
           #:focus-page
           #:fill-page
           #:reveal-group
           #:selected-item
           #:perform-action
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
           #:connect-shelf-keys
           #:make-bookmark-button)
  (:documentation "The sidebar: each basket of the rail drawn as a page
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
pane, as the :SHELF-LIST keymap has it."))

(in-package :yogi/view/gtk/basket-view)


;;; Code:

;;; Pages

(defstruct (page (:copier nil))
  "One basket drawn in a window. FRAME is the window, NAME what the rail
calls it, BASKET what it draws and WIDGET what it is drawn in. LIST-BOX
holds the rows, which ROWS stands for, a vector of (ROW . OWNER) pairs,
OWNER being the basket the row's item is of, which is that of its
heading when it is under one. SCROLLER holds the list, SECTION is the
section it is in, if it is in one, and NOTE what says that there is
nothing to show. FIELDS are the widgets of the inputs, by key, GROUPS the
widgets of each group of them, by name, with whether it is shown, and
BUTTONS the buttons of items that wait for a group, as (BUTTON . GROUP).
STATUS says how the search is going. FOOTERS are the pages under this
one, and SHOW the function that opens or shuts the section of the page.
KEEP is the key of the item to choose again when the rows are made again,
and TOKEN counts the changes of an input, so that only the last of a few
starts a search."
  (frame nil :read-only t)
  (name "" :read-only t)
  (basket nil :read-only t)
  (widget nil)
  (list-box nil)
  (rows #() :type vector)
  (scroller nil)
  (section nil)
  (heading nil)
  (show nil)
  (note nil)
  (status nil)
  (fields (make-hash-table :test #'eq) :type hash-table)
  (groups (make-hash-table :test #'eq) :type hash-table)
  (buttons '())
  (footers '())
  (keep nil)
  (token 0)
  (scheduled-p nil))

(defvar *pages* (make-hash-table :test #'eq :weakness :key)
  "The pages of each frame, as a list.")

(defun frame-pages (frame)
  "Return the pages of FRAME, which are those of the rail."
  (gethash frame *pages*))

(defun find-page (frame name)
  "Return the page that the rail of FRAME calls NAME, or NIL."
  (find name (frame-pages frame) :key #'page-name :test #'string=))

(defgeneric perform-action (kind frame &rest arguments)
  (:documentation "Do what an action of the kind KIND means, for the
window FRAME. An item says what it means by ITEM-ACTION, a list of its
kind and ARGUMENTS."))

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

(defmethod perform-action ((kind (eql :visit)) frame &rest arguments)
  (let ((view (frame-active frame))
        (path (first arguments)))
    (act-load view path
              (lambda ()
                (navigate (browser-view-directory view) path)))))

(defmethod perform-action ((kind (eql :open)) frame &rest arguments)
  (open-text-file (frame-active frame) (first arguments)))

(defmethod perform-action ((kind (eql :buffer)) frame &rest arguments)
  (go-to-buffer frame (first arguments)))

(defmethod perform-action ((kind (eql :peek)) frame &rest arguments)
  (peek-buffer frame (first arguments)))

(defmethod perform-action ((kind (eql :command)) frame &rest arguments)
  (run-command (first arguments) frame))

(defmethod perform-action ((kind (eql :call)) frame &rest arguments)
  (funcall (first arguments) frame))

(defun selected-index (page)
  "Return the index of the chosen row of PAGE, or NIL."
  (let ((row (and (page-list-box page)
                  (list-box-selected-row (page-list-box page)))))
    (and row (list-box-row-index row))))

(defun selected-item (page)
  "Return the item of the chosen row of PAGE, or NIL."
  (let ((index (selected-index page)))
    (and index
         (< -1 index (length (page-rows page)))
         (row-item (car (aref (page-rows page) index))))))

(defun toggle-item (page item)
  "Open ITEM of PAGE if it is shut, and shut it if it is open, and choose
it again when the rows are made again."
  (let ((basket (page-basket page)))
    (setf (page-keep page) (item-key item)
          (basket-item-open-p basket item)
          (not (basket-item-open-p basket item)))))

(defun do-action (page action &optional item)
  "Do ACTION, a list of its kind and arguments, for PAGE, as a click on a
row or on a button of it means: ITEM is the row that it is for, if there
is one. A :BASKET action goes to the basket, with the chosen item, and a
:TOGGLE opens or shuts ITEM."
  (case (first action)
    (:basket (apply #'basket-act (page-basket page) (second action)
                    (or item (selected-item page)) (cddr action)))
    (:toggle (when item (toggle-item page item)))
    (t (apply #'perform-action (first action) (page-frame page)
              (rest action)))))

(defun activate-item (page item)
  "Do what ITEM of PAGE says is done when it is chosen."
  (do-action page (item-action item) item))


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
always shown. The label of the header is the second value, and the function
that opens or shuts the section the third."
  (let* ((section (make-box :orientation +orientation-vertical+
                            :spacing 0))
         (header (make-button))
         (row (make-box :orientation +orientation-horizontal+ :spacing 6))
         (down (make-image :icon-name "yogi-chevron-down-symbolic"))
         (right (make-image :icon-name "yogi-chevron-right-symbolic"))
         (label (make-label :str title)))
    (flet ((show (open)
             (setf (widget-visible-p body) open
                   (widget-visible-p down) open
                   (widget-visible-p right) (not open)
                   (widget-vexpand-p section) (and open grow))))
      (setf (image-pixel-size down) 12
            (image-pixel-size right) 12
            (label-xalign label) 0.0
            (widget-margin-start row) 6
            (button-child header) row)
      (widget-add-css-class header "flat")
      (widget-add-css-class header "section-header")
      (widget-add-css-class label "caption-heading")
      (box-append row down)
      (box-append row right)
      (box-append row label)
      (setf (widget-hexpand-p header) t)
      (if actions
          (let ((top (make-box :orientation +orientation-horizontal+
                               :spacing 0)))
            (box-append top header)
            (dolist (action actions)
              (box-append top action))
            (box-append section top))
          (box-append section header))
      (box-append section body)
      (show open)
      (connect header "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (let ((open (not (widget-visible-p body))))
                   (show open)
                   (when on-toggle (funcall on-toggle open)))))
      (values section label #'show))))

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
of PAGE."
  (let ((button (make-button :icon-name "window-close-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (setf (widget-tooltip-text button) "Remove bookmark")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act (frame-active (page-frame page))
                    (lambda ()
                      (shelf-remove owner (item-path item))))))
    button))

(defun finish-eject (view item problem)
  "Say how it went with ejecting ITEM, which PROBLEM tells, in VIEW, and
show the places again. When VIEW was in the drive, it goes home."
  (let ((browser (browser-view-directory view)))
    (act view (lambda ()
                (when (and (null problem)
                           (inside-p (directory-location browser)
                                     (item-path item)))
                  (navigate browser (home-directory)))))
    (setf (label-text (browser-view-status-label view))
          (if problem
              (format nil "Could not eject ~A: ~A" (item-name item) problem)
              (format nil "Ejected ~A" (item-name item))))))

(defun start-eject (view item)
  "Unmount the drive ITEM, in the background, and tell VIEW when done."
  (setf (label-text (browser-view-status-label view))
        (format nil "Ejecting ~A..." (item-name item)))
  (bt2:make-thread
   (lambda ()
     (let ((problem (eject (item-path item))))
       (glib:idle-add (lambda ()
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
basket when the user can, or to eject it when it is a drive."
  (declare (ignore row))
  (let* ((buttons-p (or (basket-editable-p owner)
                        (basket-ejectable-p owner)))
         (box (make-box :orientation +orientation-horizontal+
                        :spacing 10))
         (icon (make-image :icon-name (item-icon item)))
         (label (make-label :str (item-name item))))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-top box) (if buttons-p 0 6)
          (widget-margin-bottom box) (if buttons-p 0 6)
          (widget-margin-start box) 8
          (widget-margin-end box) 4
          (widget-tooltip-text box) (item-path item))
    (box-append box icon)
    (box-append box label)
    (when (basket-editable-p owner)
      (box-append box (remove-button page owner item)))
    (when (basket-ejectable-p owner)
      (box-append box (make-eject-button page item)))
    box))

(defmethod make-item-widget ((item file-item) page owner row)
  "A file of a tree, as in the explorer of VS Code: the arrow of a
directory, which points down when it is open, or the icon of the kind of a
file, in the same place, indented by how deep ROW is, and its name."
  (declare (ignore page owner))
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
    (box-append box icon)
    (box-append box name)
    box))

(defmethod make-item-widget ((item command-item) page owner row)
  "A way to begin: its name, as a flat button has it."
  (declare (ignore page owner row))
  (let ((label (make-label :str (item-name item))))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 12
          (widget-margin-top label) 6
          (widget-margin-bottom label) 6)
    label))

(defmethod make-item-widget ((item buffer-item) page owner row)
  "An open buffer: its name, and under it what it holds."
  (declare (ignore page owner row))
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (name (make-label :str (item-name item)))
        (what (make-label :str (or (item-detail item) ""))))
    (setf (label-xalign name) 0.0
          (label-xalign what) 0.0
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (gir:property what "ellipsize") 1)
    (widget-add-css-class what "dim-label")
    (widget-add-css-class what "caption")
    (box-append box name)
    (box-append box what)
    box))


;;; Rows

(defun heading-rows (rows)
  "Return ROWS as a list of (ROW . OWNER) pairs, OWNER being the basket
of the heading a row is under, or NIL, and without the headings that have
nothing under them. A row under a heading is not indented for it."
  (let ((pairs '())
        (owner nil))
    (loop :for (row . more) :on rows
          :do (let ((item (row-item row)))
                (cond ((item-heading-p item)
                       (setf owner (and (typep item 'basket-item)
                                        (basket-item-basket item)))
                       (when (and more
                                  (> (row-depth (first more))
                                     (row-depth row)))
                         (push (cons row nil) pairs)))
                      (owner
                       (push (cons (make-row :item item
                                             :depth (max 0 (1- (row-depth
                                                                row)))
                                             :open-p (row-open-p row))
                                   owner)
                             pairs))
                      (t (push (cons row nil) pairs)))))
    (nreverse pairs)))

(defun item-row-widget (page pair)
  "Return the widget of a row of PAGE, from PAIR, a (ROW . OWNER)."
  (destructuring-bind (row . owner) pair
    (let ((item (row-item row)))
      (if (item-heading-p item)
          (make-heading-row (item-name item))
          (make-item-widget item page (or owner (page-basket page)) row)))))

(defun fill-rows (page)
  "Make the rows of the list of PAGE again, from its basket."
  (let* ((list-box (page-list-box page))
         (basket (page-basket page))
         (pairs (heading-rows (basket-rows basket)))
         (keep (page-keep page))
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
    (when chosen
      (let ((row (list-box-get-row-at-index list-box chosen)))
        (when row
          (list-box-select-row list-box row)
          (widget-grab-focus row))))
    (after-fill basket page)
    (not (null pairs))))

(defun fill-page (page)
  "Make PAGE show its basket as it is now: the rows, the title, and the
status, and which parts are there."
  (let* ((basket (page-basket page))
         (any (fill-rows page))
         (note (basket-note basket)))
    (when (page-heading page)
      (setf (label-text (page-heading page))
            (string-upcase (basket-title basket))))
    (when (page-status page)
      (let ((status (basket-status basket)))
        (setf (label-text (page-status page)) (or status "")
              (widget-visible-p (page-status page)) (and status t))))
    (when (and (page-section page) (null (page-footers page)))
      (setf (widget-visible-p (page-section page)) (or any (and note t))))
    (when (page-footers page)
      (setf (widget-visible-p (page-scroller page)) any)
      (when (page-section page)
        (setf (widget-visible-p (page-section page)) any)))
    (when (page-note page)
      (setf (widget-visible-p (page-note page)) (and (not any) note t)))
    (sync-fields page)
    (dolist (footer (page-footers page))
      (fill-page footer)
      (when (page-show footer)
        (funcall (page-show footer)
                 (basket-open-p (page-basket footer))))
      (setf (widget-vexpand-p (page-widget footer))
            (and (not any) (basket-open-p (page-basket footer)))))
    (dolist (entry (page-buttons page))
      (setf (widget-visible-p (car entry))
            (and (group-open-p page (cdr entry)) t)))
    any))

(defun schedule-fill (page)
  "Make the rows of PAGE again soon, once for any number of changes that
come before it is done."
  (unless (page-scheduled-p page)
    (setf (page-scheduled-p page) t)
    (glib:idle-add (lambda ()
                     (setf (page-scheduled-p page) nil)
                     (fill-page page)
                     nil))))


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

(defun schedule-refresh (page key)
  "Search again after the pause that the basket of PAGE wants after the
input KEY changed, unless another change comes before it ends."
  (let ((delay (basket-field-delay (page-basket page) key)))
    (when delay
      (let ((token (incf (page-token page))))
        (glib:timeout-add delay
                          (lambda ()
                            (when (= token (page-token page))
                              (basket-refresh (page-basket page)))
                            nil))))))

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

(defun field-button (page spec)
  "Return the button that SPEC, (ICON TOOLTIP ACTION), says for an input
of PAGE."
  (destructuring-bind (icon tooltip action) spec
    (make-icon-button icon tooltip
                      (lambda () (do-action page action)))))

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

(defun make-title-row (page)
  "Return the title of PAGE as VS Code has it, with the buttons of the
basket at its end."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 0))
        (title (make-label :str (string-upcase
                                 (basket-title (page-basket page))))))
    (setf (label-xalign title) 0.0
          (widget-hexpand-p title) t
          (widget-margin-start row) 12
          (widget-margin-end row) 4
          (widget-margin-top row) 4)
    (widget-add-css-class title "caption-heading")
    (box-append row title)
    (dolist (spec (basket-actions (page-basket page)))
      (box-append row (field-button page spec)))
    row))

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

(defun make-rows-list (page)
  "Return the scrolled window of the rows of PAGE, which sets its list."
  (let ((list-box (make-list-box))
        (scroller (make-scrolled-window)))
    (widget-add-css-class list-box "navigation-sidebar")
    (setf (page-list-box page) list-box
          (page-scroller page) scroller
          (scrolled-window-min-content-width scroller) 120
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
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
         (box-append box (make-title-row page))
         (box-append box (make-query-row page fields))
         (box-append box (make-mode-row page fields))
         (box-append box (make-details page fields))
         (box-append box status)
         (box-append box scroller)))
      ((or (basket-collapsible-p basket) (basket-actions basket))
       (widget-add-css-class (page-list-box page) "project-tree")
       (multiple-value-bind (section heading show)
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
               (page-show page) show)
         (box-append box section)))
      (t (box-append box scroller)))
    (let ((note (make-note-box (basket-title basket)
                               (or (basket-note basket) ""))))
      (setf (page-note page) note
            (widget-visible-p note) nil)
      (box-append box note))
    box))

(defun make-footer (frame name basket)
  "Return the page of BASKET, one of the footers of the page called NAME
in FRAME, as a section that can be shut."
  (let* ((page (make-page :frame frame :name name :basket basket))
         (body (make-rows-list page))
         (list-box (page-list-box page)))
    (declare (ignore body))
    (multiple-value-bind (section heading show)
        (make-section (basket-title basket) (page-scroller page)
                      (basket-open-p basket)
                      :on-toggle (lambda (open)
                                   (basket-toggled basket open)))
      (declare (ignore heading))
      (setf (widget-vexpand-p (page-scroller page)) nil
            (scrolled-window-policy (page-scroller page))
            (list +policy-type-never+ +policy-type-never+)
            (page-widget page) section
            (page-show page) show))
    (setf (gir:property list-box "activate-on-single-click") t)
    (watch-basket basket (lambda () (schedule-fill page)))
    page))

(defun make-basket-page (frame name basket)
  "Return the page called NAME that draws BASKET in FRAME, which the
frame notes, and which is made again whenever the basket changes."
  (let* ((page (make-page :frame frame :name name :basket basket))
         (widget (make-page-content page)))
    (setf (page-widget page) widget)
    (dolist (footer (basket-footers basket))
      (let ((sub (make-footer frame name footer)))
        (push sub (page-footers page))
        (box-append widget (page-widget sub))))
    (setf (page-footers page) (nreverse (page-footers page)))
    (push page (gethash frame *pages*))
    (push (cons name (page-list-box page)) (frame-lists frame))
    (dolist (footer (page-footers page))
      (push (cons name (page-list-box footer)) (frame-lists frame)))
    (push (cons name (lambda () (focus-page frame name)))
          (frame-focusers frame))
    (watch-basket basket (lambda () (schedule-fill page)))
    (fill-page page)
    (after-make-page basket page)
    page))

(defun make-sidebar (frame entries)
  "Return the stack of the views of the sidebar of FRAME, a page for the
basket of each of ENTRIES, the rail entries of the core, which FRAME
keeps. It shows the first."
  (let ((stack (gtk:make-stack)))
    (setf (frame-rail frame) entries)
    (dolist (entry entries)
      (let ((page (make-basket-page frame (rail-entry-name entry)
                                    (rail-entry-basket entry))))
        (gtk:stack-add-named stack (page-widget page)
                             (rail-entry-name entry))))
    (setf (stack-visible-child-name stack)
          (rail-entry-name (first entries)))
    stack))

(defun show-page (frame name)
  "Show the page called NAME in the sidebar of FRAME, which is shown if it
was hidden. Return the page, or NIL when there is no sidebar."
  (let ((sidebar (frame-shelf frame))
        (page (find-page frame name)))
    (when (and sidebar page)
      (setf (stack-visible-child-name sidebar) name)
      (unless (widget-visible-p sidebar)
        (funcall (frame-toggle frame)))
      page)))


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

(defun focus-page (frame name)
  "Give the focus to the page called NAME of FRAME: to the line of a
search, or to the row chosen, or the first one. Return true when there
was something to give it to."
  (let* ((page (find-page frame name))
         (line (and page (gethash :query (page-fields page))))
         (list-box (and page (page-list-box page)))
         (row (and list-box (or (list-box-selected-row list-box)
                                (first-selectable list-box)))))
    (cond (line (set-zone frame :shelf)
                (widget-grab-focus line)
                t)
          (row (set-zone frame :shelf)
               (list-box-select-row list-box row)
               (widget-grab-focus row)
               t)
          (t (let ((footer (find-if
                            (lambda (footer)
                              (first-selectable (page-list-box footer)))
                            (page-footers page))))
               (when footer
                 (set-zone frame :shelf)
                 (widget-grab-focus
                  (first-selectable (page-list-box footer)))
                 t))))))

(defun visible-page (frame)
  "Return the page of FRAME that the sidebar shows, or NIL."
  (let ((sidebar (frame-shelf frame)))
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
  (let* ((frame (browser-view-frame view))
         (window (and frame (gtk:widget-root (frame-shelf frame)))))
    (when window
      (multiple-value-bind (list-box page) (focused-list frame window)
        (declare (ignore list-box))
        page))))

(define-command :shelf-next (view)
  "Choose the row below the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page 1) :pass)))

(define-command :shelf-previous (view)
  "Choose the row above the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page -1) :pass)))

(define-command :shelf-leave (view)
  "Give the focus back to the pane."
  (let ((frame (browser-view-frame view)))
    (focus-entries view)
    (when frame
      (set-zone frame :pane)
      (pane-selected frame))
    t))

(define-command :shelf-open (view)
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

(bind-key :shelf-list "n" :shelf-next)
(bind-key :shelf-list "C-n" :shelf-next)
(bind-key :shelf-list "p" :shelf-previous)
(bind-key :shelf-list "C-p" :shelf-previous)
(bind-key :shelf-list "Return" :shelf-open)
(bind-key :shelf-list "Escape" :shelf-leave)
(bind-key :shelf-list "C-g" :shelf-leave)

(defun connect-shelf-keys (source window)
  "Make the keys of the :SHELF-LIST keymap work in WINDOW for the view that
SOURCE stands for, while a list of the sidebar has the focus."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (browser-view-frame view))
                         (list-box (and frame
                                        (frame-shelf frame)
                                        (focused-list frame window))))
                    (and list-box
                         (not *shelf-typing*)
                         (run-key :shelf-list keyval state view))))))


;;; Bookmarks

(defun bookmarks (view)
  "Return the basket of VIEW that holds the bookmarks, if it has one."
  (find-if (lambda (basket) (typep basket 'shelf))
           (browser-view-baskets view)))

(defun toggle-bookmark (view)
  "Put the location of the browser of VIEW among the bookmarks, or take
it off if it is there. Say nothing when there is no basket for them."
  (let ((shelf (bookmarks view))
        (location (directory-location (browser-view-directory view))))
    (when shelf
      (act view (lambda ()
                  (if (shelf-member-p shelf location)
                      (shelf-remove shelf location)
                      (shelf-add shelf location)))))))

(defun show-star (view)
  "Fill the star of VIEW when its location is among the bookmarks."
  (let ((button (browser-view-bookmark-button view))
        (shelf (bookmarks view)))
    (when (and button shelf)
      (let ((starred (shelf-member-p
                      shelf (directory-location
                             (browser-view-directory view)))))
        (setf (button-icon-name button)
              (if starred "starred-symbolic" "non-starred-symbolic")
              (widget-tooltip-text button)
              (if starred
                  "Remove this folder from the bookmarks (Ctrl+D)"
                  "Bookmark this folder (Ctrl+D)"))))))

(defun mark-location (page location)
  "Choose the row of the places of PAGE that goes to LOCATION, if there is
one, and no row when there is not."
  (let ((list-box (page-list-box page))
        (found nil))
    (loop :for pair :across (page-rows page)
          :for index :from 0
          :do (let ((action (item-action (row-item (car pair)))))
                (when (and (null found)
                           (eq (first action) :visit)
                           (string= (second action) location))
                  (setf found index))))
    (if found
        (list-box-select-row list-box
                             (list-box-get-row-at-index list-box found))
        (list-box-unselect-all list-box))))

(defun show-baskets (view)
  "Make the places of the window of VIEW list what their baskets hold now,
with the place the browser is at marked, and the star of the address bar
filled if that is a bookmark."
  (show-star view)
  (let* ((frame (browser-view-frame view))
         (page (and frame (find-page frame "places"))))
    (when page
      (fill-page page)
      (mark-location page (directory-location
                           (browser-view-directory view))))))

(defun make-bookmark-button (view)
  "Return a button, a star, that puts the current place of VIEW among the
bookmarks, or takes it off."
  (let ((button (make-button :icon-name "non-starred-symbolic")))
    (widget-add-css-class button "flat")
    (setf (browser-view-bookmark-button view) button
          (widget-tooltip-text button) "Bookmark this folder (Ctrl+D)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-bookmark view)))
    button))

(define-command :toggle-bookmark (view)
  "Put the current place among the bookmarks, or take it off."
  (toggle-bookmark view))

(bind-key :pane "C-d" :toggle-bookmark)
