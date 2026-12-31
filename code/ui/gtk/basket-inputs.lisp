(defpackage :yogi/ui/gtk/basket-inputs
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+position-type-right+
                #:box-append
                #:connect
                #:editable-text
                #:label-xalign
                #:make-box
                #:make-separator
                #:make-button
                #:make-entry
                #:make-image
                #:make-label
                #:make-menu-button
                #:popover-popdown
                #:make-popover
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-position
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-visible-p)
  (:import-from :yogi/core/basket
                #:basket-field-delay
                #:basket-field-enabled-p
                #:basket-field-value
                #:basket-fields
                #:basket-refresh
                #:field-buttons
                #:field-group
                #:field-key
                #:field-kind
                #:field-label
                #:field-placeholder
                #:field-tooltip
                #:field-within)
  (:import-from :yogi/workbench/basket
                #:do-action
                #:page
                #:page-basket
                #:page-token
                #:schedule-refresh)
  (:import-from :yogi/ui/gtk/basket-page
                #:page-fields
                #:page-groups
                #:page-buttons)
  (:import-from :yogi/ui/gtk/basket-widgets
                #:widget-of
                #:make-toggle
                #:make-icon-button
                #:group-open-p)
  (:import-from :yogi/ui/gtk/basket-composer
                #:composer-choice-button)
  (:export #:reveal-group
           #:note-group
           #:make-line
           #:make-field-box
           #:make-caption
           #:align-submenu
           #:menu-entry
           #:make-menu-action-button
           #:field-button
           #:make-text-field
           #:make-toggle-field
           #:make-reveal-field
           #:make-arrow-field
           #:sync-fields
           #:fields-where
           #:make-input-block
           #:make-query-row
           #:make-mode-row
           #:make-details)
  (:documentation "The inputs of a basket that has fields, as the search has:
the lines to type in, the toggles, the menus and the rows of them."))

(in-package :yogi/ui/gtk/basket-inputs)


;;; Code:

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
