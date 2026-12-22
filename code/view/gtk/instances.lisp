(defpackage :yogi/view/gtk/instances
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:box-append
                #:box-remove
                #:connect
                #:make-box
                #:make-button
                #:make-menu-button
                #:make-popover
                #:make-gesture-click
                #:make-label
                #:make-scrolled-window
                #:make-stack
                #:menu-button-icon-name
                #:menu-button-popover
                #:popover-child
                #:popover-popdown
                #:scrolled-window-child
                #:scrolled-window-policy
                #:stack-add-named
                #:stack-remove
                #:stack-visible-child-name
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-halign
                #:widget-hexpand-p
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-vexpand-p)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/view/gtk/dock
                #:page-actions)
  (:import-from :yogi/view/instances
                #:add-instance
                #:instance-group
                #:instance-groups
                #:instance-id
                #:instance-payload
                #:instance-set-current
                #:instance-set-shown
                #:instance-set-instances
                #:instance-title
                #:make-instance-set
                #:remove-instance
                #:select-instance)
  (:export #:make-instances)
  (:documentation "A page that holds several of a kind, as the terminals
of VS Code are held: the page of the current instance, and on its right a
list of them, by group, each with a button that closes it, over a button
that adds another.

What an instance is comes from a maker function, which the page calls with
the frame and the name of the group to add to, or NIL, each time it adds
one. It returns the widget of the instance, the name of its group, a
function that ends it, and the widget to give the keyboard to, or NIL when
it cannot make one.

The buttons that add an instance, with a menu of the groups to add it to,
and a menu of what else can be done, are not in the page but are its
actions, which the dock shows on the right of its tabs. Each row of the
list shows, when the pointer is over it, a button that splits, which adds
an instance beside it, and one that closes it."))

(in-package :yogi/view/gtk/instances)

;;; Code:

(defstruct (pane (:copier nil))
  "The widgets and the state of a page of instances: the SET of them, the
CONTENT box that holds the pages that are shown, the LIST box that names
the instances, the FRAME, the MAKER, the PREFIX of their titles, the
GROUPS that are always offered, the CHILDREN that the list holds now, and
the pages DISPLAYED now."
  set content stack list frame maker prefix groups
  (children '())
  (displayed '()))

(defun log-problem (control &rest arguments)
  "Say what went wrong in the messages."
  (log-message (the-messages-buffer)
               (apply #'format nil control arguments)))

(defun focus-current (pane)
  "Give the keyboard to the widget of the current instance of PANE."
  (let ((instance (instance-set-current (pane-set pane))))
    (when instance
      (let ((focus (third (instance-payload instance))))
        (when focus
          (glib:idle-add (lambda ()
                           (ignore-errors (widget-grab-focus focus))
                           nil)))))))

(defun show-pages (pane)
  "Show the pages of the instances that are shown, side by side, or the
note when there are none."
  (let ((content (pane-content pane))
        (shown (instance-set-shown (pane-set pane))))
    (dolist (page (pane-displayed pane))
      (box-remove content page)
      (widget-remove-css-class page "instance-split"))
    (setf (pane-displayed pane)
          (mapcar (lambda (instance) (first (instance-payload instance)))
                  shown))
    (loop :for page :in (pane-displayed pane)
          :for first := t :then nil
          :do (unless first
                (widget-add-css-class page "instance-split"))
              (box-append content page))
    (setf (stack-visible-child-name (pane-stack pane))
          (if shown "pages" "empty"))))

(defun make-hover-button (icon tooltip function)
  "Return a flat button with ICON and TOOLTIP that calls FUNCTION, which is
only seen while the pointer is over its row."
  (let ((button (make-button :icon-name icon)))
    (setf (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "flat")
    (widget-add-css-class button "instance-action")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun make-row (pane instance)
  "Return the row of INSTANCE in the list of PANE: its title, and, while
the pointer is over it, buttons that split and close it. A click on the row
chooses the instance."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 0))
        (label (make-label :str (instance-title instance)))
        (click (make-gesture-click))
        (set (pane-set pane)))
    (setf (widget-hexpand-p label) t
          (gir:property label "xalign") 0.0
          (gir:property label "ellipsize") 3)
    (widget-add-css-class row "instance-row")
    (cond ((eq instance (instance-set-current set))
           (widget-add-css-class row "instance-active"))
          ((member instance (instance-set-shown set))
           (widget-add-css-class row "instance-shown")))
    (connect click "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x y))
               (choose-instance pane instance)))
    (widget-add-controller row click)
    (box-append row label)
    (box-append row (make-hover-button
                     "view-dual-symbolic" "Split"
                     (lambda ()
                       (add-page pane :group (instance-group instance)
                                      :split t))))
    (box-append row (make-hover-button
                     "user-trash-symbolic" "Close"
                     (lambda () (close-instance pane instance))))
    row))

(defun fill-list (pane)
  "Make the list of PANE again: a heading for each group, then a row for
each of its instances."
  (dolist (child (pane-children pane))
    (box-remove (pane-list pane) child))
  (setf (pane-children pane) '())
  (dolist (group (instance-groups (pane-set pane)))
    (let ((heading (make-label :str (string-upcase (car group)))))
      (setf (gir:property heading "xalign") 0.0
            (gir:property heading "ellipsize") 3)
      (widget-add-css-class heading "instance-group")
      (box-append (pane-list pane) heading)
      (push heading (pane-children pane))
      (dolist (instance (cdr group))
        (let ((row (make-row pane instance)))
          (box-append (pane-list pane) row)
          (push row (pane-children pane)))))))

(defun refresh (pane)
  "Draw the list and the pages of PANE again after the instances changed."
  (fill-list pane)
  (show-pages pane)
  (focus-current pane))

(defun choose-instance (pane instance)
  "Make INSTANCE the one that PANE shows."
  (when (select-instance (pane-set pane) instance)
    (refresh pane)))

(defun close-instance (pane instance)
  "End INSTANCE and take its page out of PANE."
  (let ((payload (instance-payload instance)))
    (handler-case (when (second payload) (funcall (second payload)))
      (error (condition)
        (log-problem "~A: ~A" (instance-title instance) condition)))
    (remove-instance (pane-set pane) instance)
    (refresh pane)))

(defun add-page (pane &key group split)
  "Make an instance with the maker of PANE, in GROUP, which is that of the
current instance when it is NIL, and show it, beside the ones that are
shown when SPLIT is true. Return true when there was one made."
  (handler-case
      (let ((current (instance-set-current (pane-set pane))))
        (multiple-value-bind (page made close focus)
            (funcall (pane-maker pane) (pane-frame pane)
                     (or group (and current (instance-group current))))
          (when page
            (add-instance (pane-set pane) made (pane-prefix pane)
                          (list page close focus) :split split)
            (refresh pane)
            t)))
    (error (condition)
      (log-problem "~A: ~A" (pane-prefix pane) condition)
      nil)))


;;; The actions

(defun make-popover-menu (pane fill)
  "Return a menu button, with the icon of a menu, whose popover is filled by
calling FILL with PANE and the box of the popover each time it is shown."
  (let ((button (make-menu-button))
        (popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (popover-child popover) box
          (menu-button-popover button) popover)
    (setf (gir:property button "has-frame") nil)
    (connect popover "show"
             (lambda (widget)
               (declare (ignore widget))
               (loop :for child := (gtk:widget-first-child box)
                     :while child
                     :do (box-remove box child))
               (funcall fill pane box popover)))
    button))

(defun menu-item (box popover text function)
  "Add an entry to BOX, the content of POPOVER, that says TEXT and calls
FUNCTION, after the menu is closed."
  (let ((item (make-button :label text)))
    (widget-add-css-class item "flat")
    (connect item "clicked"
             (lambda (item)
               (declare (ignore item))
               (popover-popdown popover)
               (funcall function)))
    (box-append box item)))

(defun fill-groups (pane box popover)
  "Fill BOX with an entry for each group that an instance can be added to:
those that are always offered, then those that the list has."
  (let ((names (copy-list (pane-groups pane))))
    (dolist (group (instance-groups (pane-set pane)))
      (pushnew (car group) names :test #'string=))
    (dolist (name (sort names (lambda (a b)
                                (< (or (position a (pane-groups pane)
                                                 :test #'string=)
                                       most-positive-fixnum)
                                   (or (position b (pane-groups pane)
                                                  :test #'string=)
                                       most-positive-fixnum)))))
      (menu-item box popover (format nil "New in ~A" name)
                 (lambda () (add-page pane :group name))))))

(defun fill-more (pane box popover)
  "Fill BOX with the entries of the menu of the other things to do."
  (menu-item box popover "Close all"
             (lambda ()
               (dolist (instance (copy-list
                                  (instance-set-instances (pane-set pane))))
                 (close-instance pane instance)))))

(defun make-actions (pane)
  "Return the buttons that go on the right of the tabs for PANE: one that
adds an instance to the group of the current one, a menu of the groups to
add one to, which are drawn as one button, and a menu of what else
there is."
  (let ((actions (make-box :orientation +orientation-horizontal+
                           :spacing 0))
        (joined (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (add (make-button :icon-name "list-add-symbolic"))
        (groups (make-popover-menu pane #'fill-groups))
        (more (make-popover-menu pane #'fill-more)))
    (setf (widget-tooltip-text add) "New"
          (menu-button-icon-name groups) "yogi-chevron-down-symbolic"
          (widget-tooltip-text groups) "Where to add"
          (menu-button-icon-name more) "yogi-more-symbolic"
          (widget-tooltip-text more) "More")
    (widget-add-css-class add "flat")
    (connect add "clicked"
             (lambda (button)
               (declare (ignore button))
               (add-page pane)))
    (widget-add-css-class joined "add-split")
    (box-append joined add)
    (box-append joined groups)
    (box-append actions joined)
    (box-append actions more)
    actions))


;;; The page

(defun make-instances (frame maker prefix empty groups)
  "Return a page for FRAME that holds instances made by MAKER, titled with
PREFIX and a number, with one made already, or NIL when that cannot be.
When none is left it says EMPTY. GROUPS are the names of the groups that
can always be added to."
  (let* ((outer (make-box :orientation +orientation-horizontal+ :spacing 0))
         (side (make-box :orientation +orientation-vertical+ :spacing 0))
         (list (make-box :orientation +orientation-vertical+ :spacing 0))
         (scroller (make-scrolled-window))
         (content (make-box :orientation +orientation-horizontal+
                            :spacing 0))
         (stack (make-stack))
         (note (make-label :str empty))
         (pane (make-pane :set (make-instance-set) :content content
                          :stack stack :list list :frame frame
                          :maker maker :prefix prefix :groups groups)))
    (setf (gir:property content "homogeneous") t
          (widget-hexpand-p stack) t
          (widget-vexpand-p stack) t
          (widget-hexpand-p content) t
          (widget-vexpand-p content) t
          (widget-hexpand-p outer) t
          (widget-vexpand-p outer) t
          (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) nil
          (widget-hexpand-p side) nil
          (widget-halign note) +align-center+
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-automatic+)
          (scrolled-window-child scroller) list)
    (gir:invoke (side 'set-size-request) 170 -1)
    (widget-add-css-class note "dim-label")
    (widget-add-css-class side "instances")
    (stack-add-named stack note "empty")
    (stack-add-named stack content "pages")
    (box-append side scroller)
    (box-append outer stack)
    (box-append outer side)
    (setf (page-actions outer) (make-actions pane))
    (and (add-page pane) outer)))
