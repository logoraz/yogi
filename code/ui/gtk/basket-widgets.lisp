(defpackage :yogi/ui/gtk/basket-widgets
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:box-remove
                #:button-child
                #:connect
                #:image-pixel-size
                #:label-max-width-chars
                #:label-wrap-p
                #:label-xalign
                #:list-box-row-activatable-p
                #:list-box-row-child
                #:list-box-row-selectable-p
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-list-box-row
                #:widget-add-css-class
                #:widget-cursor-from-name
                #:widget-first-child
                #:widget-halign
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/workbench/basket
                #:do-action
                #:page)
  (:import-from :yogi/ui/gtk/basket-page
                #:page-widget
                #:page-splash
                #:page-groups
                #:page-footers
                #:page-members-p)
  (:export #:widget-of
           #:make-toggle
           #:make-icon-button
           #:make-action-button
           #:make-section
           #:make-heading-row
           #:update-splash
           #:make-note-box
           #:group-open-p)
  (:documentation "The small widgets that the pages of the baskets are made
of: the toggle, the icon buttons, the header of a section, the note and the
splash."))

(in-package :yogi/ui/gtk/basket-widgets)


;;; Code:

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

(defun make-section (title body open &key grow on-toggle actions
                                     hover-actions)
  "Return a section of a view of the sidebar, as the explorer of VS Code
has them: a header that is TITLE, in capitals, with an arrow that points
down when the section is open and right when it is shut, over BODY, a
widget, which is shown while it is open. It starts open when OPEN is true,
and fills the room that is left while it is open when GROW is. ON-TOGGLE,
a function of whether it is open now, is called when the header is
clicked. ACTIONS, a list of buttons, are put at the end of the header,
always shown, or with HOVER-ACTIONS true only while the header is passed
over or has the focus. The label of the header is the second value, the
function that opens or shuts the section the third, and the line over it,
which is hidden and which the caller shows and lets be dragged, the fourth,
and the line that moves while work is going on, which is hidden, the fifth, and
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
            (when hover-actions
              (widget-add-css-class top "hover-actions"))
            (dolist (action actions)
              (when hover-actions
                (widget-add-css-class action "hover-action"))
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
