(defpackage :yogi/ui/gtk/basket-items
  (:use :cl)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:import-from :gtk
                #:+align-center+
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:image-pixel-size
                #:label-max-width-chars
                #:label-markup
                #:label-text
                #:label-xalign
                #:make-box
                #:make-separator
                #:make-button
                #:make-event-controller-motion
                #:make-gesture-click
                #:make-image
                #:make-label
                #:make-overlay
                #:overlay-add-overlay
                #:overlay-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:widget-parent
                #:widget-pick
                #:+pick-flags-default+
                #:widget-unparent
                #:make-popover
                #:popover-child
                #:gesture-single-button
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-halign
                #:widget-height
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/core/commits
                #:commit-item
                #:commit-item-current-p
                #:commit-item-first-p
                #:commit-item-last-p
                #:more-item)
  (:import-from :yogi/workbench/rows
                #:change-markup)
  (:import-from :yogi/core/yogit
                #:change-code
                #:change-item
                #:change-item-change
                #:change-group
                #:change-path
                #:group-item)
  (:import-from :yogi/core/basket
                #:item-badges
                #:item-card
                #:item-tooltip
                #:basket-editable-p
                #:basket-editing-p
                #:basket-movable-p
                #:basket-ejectable-p
                #:command-item
                #:directory-p
                #:file-item
                #:item-buttons
                #:item-active-p
                #:item-badge-active-p
                #:item-count
                #:item-detail
                #:item-directory-p
                #:item-icon
                #:item-name
                #:item-operation
                #:item-path
                #:row-depth
                #:row-open-p
                #:basket-remove
                #:subsection-item)
  (:import-from :yogi/core/buffer
                #:special-buffer-p
                #:text-buffer-path)
  (:import-from :yogi/core/context
                #:context-item
                #:default-context-item)
  (:import-from :yogi/core/extension
                #:extension-author
                #:extension-description
                #:extension-icon-file
                #:extension-problem
                #:extension-status
                #:extension-version)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/files
                #:eject
                #:home-directory
                #:inside-p)
  (:import-from :yogi/workbench/faces
                #:file-icon-name)
  (:import-from :yogi/workbench/pane
                #:act
                #:pane-directory)
  (:import-from :yogi/workbench/basket
                #:activate-item
                #:context-item-menu
                #:place-item-menu
                #:project-item-menu
                #:do-action
                #:page
                #:page-frame)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view-status-label)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p
                #:close-buffer-asking)
  (:import-from :yogi/ui/gtk/menu
                #:popup-items)
  (:import-from :yogi/workbench/frame
                #:frame-active)
  (:import-from :yogi/core/extensions-basket
                #:extension-item
                #:extension-item-extension)
  (:import-from :yogi/core/scribe-basket
                #:file-buffer-item)
  (:import-from :yogi/core/projects
                #:project-pin-item)
  (:import-from :yogi/core/buffers-basket
                #:buffer-item
                #:buffer-item-buffer)
  (:import-from :yogi/ui/gtk/basket-inputs
                #:make-menu-action-button)
  (:import-from :yogi/ui/gtk/basket-page
                #:page-buttons
                #:page-clicked)
  (:import-from :yogi/ui/gtk/basket-widgets
                #:make-icon-button
                #:group-open-p)
  (:import-from :yogi/ui/gtk/icons
                #:make-icon)
  (:export #:make-item-widget
           #:make-row-button
           #:add-item-buttons
           #:remove-button
           #:finish-eject
           #:start-eject
           #:make-eject-button
           #:connect-item-menu
           #:make-change-button
           #:make-item-actions
           #:make-file-line
           #:make-heading-widget
           #:make-lane
           #:make-ref-badge
           #:connect-item-tooltip
           #:*card-delay*
           #:make-card-label
           #:stats-class
           #:make-card
           #:show-card
           #:close-card
           #:connect-item-card
           #:make-buffer-close-button
           #:make-pin-close-button
           #:extension-menu-items
           #:make-extension-gear
           #:extension-icon-image)
  (:documentation "The widgets of the rows of the baskets, one method of MAKE-
ITEM-WIDGET for each sort of item, with the buttons, the lanes, the badges and
the cards they are made of."))

(in-package :yogi/ui/gtk/basket-items)


;;; Code:

(defgeneric make-item-widget (item page owner row)
  (:documentation "Return the widget that draws ITEM, which is ROW of
PAGE and of the basket OWNER. Define a method to give a sort of item its
own look."))

(defun make-row-button (icon tooltip classes function &key center)
  "Return a button with the icon named ICON and TOOLTIP, of the css CLASSES,
that calls FUNCTION with the button when it is clicked. With CENTER true it
is in the middle of the height of its row."
  (let ((button (make-button :icon-name icon)))
    (dolist (class classes)
      (widget-add-css-class button class))
    (setf (widget-tooltip-text button) tooltip)
    (when center
      (setf (widget-valign button) +align-center+))
    (connect button "clicked" function)
    button))

(defun add-item-buttons (box page item)
  "Put at the end of BOX the buttons that ITEM has, as ITEM-BUTTONS says,
those of a group being shown only while the group is."
  (loop :for (icon tooltip action group) :in (item-buttons item)
        :do (let ((button (make-row-button
                           icon tooltip '("flat" "search-action")
                           (lambda (button)
                             (declare (ignore button))
                             (do-action page action item)))))
              (setf (widget-visible-p button)
                    (or (null group) (group-open-p page group)))
              (when group
                (push (cons button group) (page-buttons page)))
              (box-append box button))))

(defun remove-button (page owner item)
  "Return a button that takes ITEM out of the basket OWNER, in the window
of PAGE. It is seen while its row is passed over, chosen or has the
focus."
  (make-row-button "window-close-symbolic" "Remove"
                   '("flat" "change-action")
                   (lambda (button)
                     (declare (ignore button))
                     (act (frame-active (page-frame page))
                          (lambda ()
                            (basket-remove owner (item-path item)))))
                   :center t))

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
  (make-row-button "media-eject-symbolic" "Eject" '("flat" "circular")
                   (lambda (button)
                     (declare (ignore button))
                     (start-eject (frame-active (page-frame page)) item))))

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
         (icon (make-icon (item-icon item)))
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
  (make-row-button icon tooltip '("flat" "change-action")
                   (lambda (button)
                     (declare (ignore button))
                     (do-action page action item))
                   :center t))

(defun hover-only (button)
  "Make BUTTON, a menu button in the heading of a subsection, be seen only
while its row is passed over, chosen or has the focus, as the other
buttons of a row are. Return BUTTON."
  (widget-add-css-class button "change-action")
  button)

(defun make-item-actions (page item)
  "Return the box of the buttons that ITEM has, as ITEM-BUTTONS says, for
PAGE, which are for what can be done to it."
  (let ((actions (make-box :orientation +orientation-horizontal+
                           :spacing 0)))
    (loop :for (icon tooltip action) :in (item-buttons item)
          :do (box-append actions
                          (if (eq (first action) :menu)
                              (hover-only
                               (make-menu-action-button page icon tooltip
                                                        (second action)))
                              (make-change-button page item icon tooltip
                                                  action))))
    actions))

(defun make-file-line (icon-name markup tooltip &key (start 16) (vertical 1)
                                                  lead)
  "Return the row of a file, as the changes and the open files have it: the
icon named ICON-NAME, small, and the name, a label of MARKUP that is cut
short at its end, and with TOOLTIP. START is the room at its start and
VERTICAL that over and under it. LEAD, a widget, is put before the icon.
The label is the second value, for what is added to it."
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (icon (make-icon icon-name))
         (name (make-label :str "")))
    (setf (image-pixel-size icon) 12
          (label-xalign name) 0.0
          (label-markup name) markup
          (widget-hexpand-p name) t
          (widget-margin-start box) start
          (widget-margin-end box) 8
          (widget-margin-top box) vertical
          (widget-margin-bottom box) vertical
          (widget-tooltip-text box) tooltip
          (gir:property name "ellipsize") 3)
    (widget-add-css-class name "change-name")
    (when lead
      (box-append box lead))
    (box-append box icon)
    (box-append box name)
    (values box name)))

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
    (when (and (typep item 'context-item)
               (not (typep item 'default-context-item)))
      (connect-item-menu page item box #'context-item-menu))
    box))

(defun on-button-p (widget x y)
  "True when the point X, Y of WIDGET is on a button inside it, whose click
is its own."
  (loop :for hit := (widget-pick widget x y +pick-flags-default+)
          :then (widget-parent hit)
        :while (and hit (not (eq hit widget)))
        :thereis (member (gir:property hit "css-name")
                         '("button" "menubutton") :test #'string=)))

(defun connect-heading-click (page item widget)
  "Make a click with the left button on WIDGET, the heading ITEM in PAGE,
shut or open it at once, whether a click on the rows of PAGE only chooses
them or does more. The time is noted in PAGE, for its row to leave alone
the activation that the same click brings."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 1)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture))
               (when (and (= presses 1) (not (on-button-p widget x y)))
                 (setf (page-clicked page) (get-internal-real-time))
                 (activate-item page item))))
    (widget-add-controller widget gesture)))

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
    (box-append box (make-item-actions page item))
    (connect-heading-click page item box)
    box))

(defmethod make-item-widget ((item change-item) page owner row)
  "A change of the working tree, as the source control of VS Code has it:
the icon of the file, its name and the folder it is in, in a lighter color,
the buttons that do something to it, and at the end the letter of what was
done to it. The name and the folder are one label that is cut short at its
end, so it never takes more room than the sidebar has. A file of a commit
that is open has the line of the graph in front of it, which goes on
through the rows of the files."
  (declare (ignore owner row))
  (let* ((change (change-item-change item))
         (code (make-label :str (string (change-code change))))
         (lane-p (eq (change-group change) :commit)))
    (multiple-value-bind (box name)
        (make-file-line (file-icon-name (item-name item))
                        (change-markup (item-name item)
                                       (or (item-detail item) "")
                                       (char= #\D (change-code change)))
                        (change-path change)
                        :start (if lane-p 6 16)
                        :vertical (if lane-p 0 1)
                        :lead (and lane-p (make-lane nil nil)))
      (declare (ignore name))
      (widget-add-css-class code "change-code")
      (widget-add-css-class code (format nil "change-~A"
                                         (char-code (change-code change))))
      (box-append box (make-item-actions page item))
      (box-append box code)
      (when lane-p
        (mark-graph-row box))
      box)))

(defmethod make-item-widget ((item file-buffer-item) page owner row)
  "An open file, as a change is in Yogit: the icon of the file, its name
and, in a lighter color, the folder it is in, which is cut short before
the name is. A button that closes the file is at the end of the row, seen
while the row is passed over, as in the list of the buffers."
  (declare (ignore owner row))
  (let ((box (make-file-line (file-icon-name (item-name item))
                             (change-markup (item-name item)
                                            (or (item-detail item) ""))
                             (text-buffer-path (buffer-item-buffer item)))))
    (when (buffer-closable-p (buffer-item-buffer item))
      (box-append box (make-buffer-close-button page
                                                (buffer-item-buffer item))))
    box))

(defun mark-graph-row (box)
  "Once BOX is in a row of a list, give the row the class of the rows of
the graph, whose lines run into those of the rows next to them."
  (connect box "realize"
           (lambda (widget)
             (let ((row (widget-parent widget)))
               (when row
                 (widget-add-css-class row "graph-row"))))))

(defun make-lane (current-p &optional (dot-p t) first-p last-p)
  "Return the part of a row of the graph that draws the line of the
history, with a dot on it, hollow for the commit at HEAD (CURRENT-P). With
DOT-P false it is the line alone, for the rows under an open commit, so
that the line goes on through them. The line is two halves, so that there
is none above the dot of the first commit (FIRST-P) and none under the dot
of the last (LAST-P)."
  (let ((overlay (make-overlay))
        (line (make-box :orientation +orientation-vertical+ :spacing 0))
        (above (make-box :orientation +orientation-vertical+ :spacing 0))
        (below (make-box :orientation +orientation-vertical+ :spacing 0))
        (dot (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-halign line) +align-center+
          (widget-vexpand-p line) t
          (gir:property line "homogeneous") t
          (widget-halign dot) +align-center+
          (widget-valign dot) +align-center+
          (gir:property overlay "width-request") 16
          (overlay-child overlay) line)
    (dolist (half (list above below))
      (setf (widget-vexpand-p half) t
            (widget-halign half) +align-center+)
      (widget-add-css-class half "graph-line")
      (box-append line half))
    (when first-p
      (widget-add-css-class above "graph-line-gone"))
    (when last-p
      (widget-add-css-class below "graph-line-gone"))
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
                           :spacing 3)))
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
    (box-append box (make-lane (commit-item-current-p item) t
                               (commit-item-first-p item)
                               (commit-item-last-p item)))
    (box-append box name)
    (box-append box (make-item-actions page item))
    (box-append box badges)
    (connect-item-card box item)
    (mark-graph-row box)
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
  (make-row-button "window-close-symbolic" "Close buffer"
                   '("flat" "circular" "buffer-close")
                   (lambda (button)
                     (declare (ignore button))
                     (glib:idle-add (lambda ()
                                      (close-buffer-asking
                                       (page-frame page) buffer)
                                      nil)))
                   :center t))

(defun make-pin-close-button (page item)
  "Return a button that takes the pinned project ITEM off, in the window of
PAGE. It is seen while its row is passed over, chosen or has the focus."
  (make-row-button "window-close-symbolic" "Remove Project"
                   '("flat" "circular" "buffer-close")
                   (lambda (button)
                     (declare (ignore button))
                     (do-action page (item-operation item :discard) item))
                   :center t))

(defmethod make-item-widget ((item project-pin-item) page owner row)
  "A pinned project, drawn as an open file is: the icon of a folder and
the name of the project, with a button at the end of the row that takes it
off, seen while the row is passed over. The project that is open is marked."
  (declare (ignore owner row))
  (multiple-value-bind (box name)
      (make-file-line (item-icon item) (change-markup (item-name item) "")
                      (item-path item))
    (when (item-active-p item)
      (widget-add-css-class name "context-active"))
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
  (make-row-button "yogi-settings-symbolic" "Manage" '("flat" "circular")
                   (lambda (button)
                     (let ((view (frame-active (page-frame page))))
                       (when view
                         (popup-items view (extension-menu-items page item)
                                      button 0d0
                                      (float (widget-height button) 1d0)))))
                   :center t))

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
