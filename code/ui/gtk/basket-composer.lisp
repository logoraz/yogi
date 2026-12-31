(defpackage :yogi/ui/gtk/basket-composer
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-external+
                #:+policy-type-never+
                #:+propagation-phase-capture+
                #:box-append
                #:box-remove
                #:button-child
                #:connect
                #:event-controller-propagation-phase
                #:image-pixel-size
                #:label-wrap-p
                #:label-xalign
                #:make-box
                #:make-separator
                #:make-button
                #:make-image
                #:make-label
                #:make-event-controller-key
                #:make-menu-button
                #:make-overlay
                #:make-text-view
                #:overlay-add-overlay
                #:overlay-child
                #:popover-popdown
                #:scrolled-window-max-content-height
                #:scrolled-window-min-content-height
                #:text-buffer-text
                #:text-view-buffer
                #:make-popover
                #:make-scrolled-window
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:scrolled-window-child
                #:scrolled-window-policy
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-halign
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-valign
                #:widget-sensitive-p
                #:widget-visible-p)
  (:import-from :yogi/core/basket
                #:basket-composer
                #:composer-main
                #:composer-groups
                #:composer-enabled
                #:composer-key
                #:composer-placeholder
                #:basket-field-value)
  (:import-from :yogi/core/keymap
                #:chord-string)
  (:import-from :yogi/workbench/basket
                #:do-action
                #:page
                #:page-basket)
  (:import-from :yogi/ui/gtk/field-keys
                #:view-key-handler)
  (:import-from :yogi/ui/gtk/basket-page
                #:page-fields
                #:page-composer)
  (:export #:composer-choice-button
           #:make-split-button
           #:update-split-button
           #:+composer-height-limit+
           #:fit-composer
           #:fit-composer-later
           #:make-composer-box
           #:update-composer
           #:sync-composer
           #:make-composed-body)
  (:documentation "The box over the rows to write a message in, with the split
button that does what the message is for, as the commit of Yogit has."))

(in-package :yogi/ui/gtk/basket-composer)


;;; Code:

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
