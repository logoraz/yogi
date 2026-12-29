(defpackage :yogi/ui/gtk/instances
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:box-append
                #:box-remove
                #:button-child
                #:connect
                #:make-box
                #:make-button
                #:make-menu-button
                #:make-popover
                #:make-gesture-click
                #:make-image
                #:make-label
                #:make-scrolled-window
                #:make-separator
                #:make-stack
                #:image-pixel-size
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
                #:widget-margin-start
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/ui/gtk/dock
                #:dock-page
                #:page-actions)
  (:import-from :yogi/workbench/dock
                #:*dock-tabs*
                #:dock-tab-name
                #:show-dock)
  (:import-from :yogi/workbench/window
                #:say)
  (:import-from :yogi/workbench/instances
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
  (:export #:*close-instance*
           #:*instance-changed*
           #:close-all-instances
           #:make-instances
           #:pane
           #:pane-frame
           #:add-page
           #:set-target
           #:log-problem)
  (:documentation "A page that holds several of a kind, as the terminals
of VS Code are held: the page of the current instance, and on its right a
list of them, by group, each with a button that closes it, over a button
that adds another.

What an instance is comes from a maker function, which the page calls with
the frame and the name of the group to add to, or NIL, each time it adds
one. It returns the widget of the instance, the name of its group, a
function that ends it, and the widget to give the keyboard to, or NIL when
it cannot make one.

The buttons that add an instance, with a menu of the groups to add it to
and of what else can be added, and a menu of what else can be done, are
not in the page but are its actions, which the dock shows on the right of
its tabs. The button adds to the group that was chosen in the menu, its
target. A group of the list can be shut, as the sections of the sidebar
can, by a click on its heading. Each row of the list shows, when the
pointer is over it, a button that splits, which adds an instance beside
it, and one that closes it.

The groups that the menu offers come from a function of the frame, the
ones that can always be added to and the connections that are made; the
extras of the menu are entries that do something else, which are a label
and a function of the pane, or a label, :FORM and a function that fills
the menu with a form."))

(in-package :yogi/ui/gtk/instances)

;;; Code:

(defvar *close-instance* nil
  "While the maker of a page of instances is called, the function that
ends the instance that is being made and takes its page out, as a page
that has nothing more to show does when its program is done, or NIL.")

(defvar *instance-changed* nil
  "While the maker of a page of instances is called, a function that the
page calls when what it is called, or where it is, changed, so that its row
in the list says so at once, or NIL.")

(defvar *panes* (make-hash-table :test 'eq :weakness :key)
  "The pane of instances that each page is the page of.")

(defstruct (pane (:copier nil))
  "The widgets and the state of a page of instances: the SET of them, the
CONTENT box that holds the pages that are shown, the LIST box that names
the instances, the FRAME, the MAKER, the PREFIX of their titles, the
function GROUPS that says which can be added to, the EXTRAS of the menu,
the TARGET group that the button adds to, the groups that are SHUT, the
ADD button, the CHILDREN that the list holds now, the LABELS of the
rows, and the pages DISPLAYED now."
  set content stack list frame maker prefix groups extras target add
  (shut (make-hash-table :test 'equal))
  (labels (make-hash-table :test 'eq))
  (children '())
  (displayed '()))

(defun log-problem (control &rest arguments)
  "Say what went wrong in the messages."
  (log-message (the-messages-buffer)
               (apply #'format nil control arguments)))

(defun offered (pane)
  "Return the names of the groups that can be added to in PANE: the ones
that its function says, then the others that the list has."
  (let ((names (copy-list (funcall (pane-groups pane) (pane-frame pane)))))
    (dolist (group (instance-groups (pane-set pane)))
      (unless (member (car group) names :test #'string=)
        (setf names (append names (list (car group))))))
    names))

(defun target (pane)
  "Return the group that the button of PANE adds to: the one that was
chosen, if it is still there, else the first that is offered."
  (let ((names (offered pane)))
    (if (and (pane-target pane)
             (member (pane-target pane) names :test #'string=))
        (pane-target pane)
        (first names))))

(defun set-target (pane name)
  "Make the button of PANE add to the group NAME."
  (setf (pane-target pane) name)
  (show-target pane))

(defun show-target (pane)
  "Say on the button of PANE where it adds."
  (when (pane-add pane)
    (setf (widget-tooltip-text (pane-add pane))
          (format nil "New in ~A" (or (target pane) "the list")))))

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

(defun describe-instance (instance)
  "Return what INSTANCE is called and where it is, from the function that
its page gave, or its title and NIL when it gave none or it failed."
  (let ((describer (fourth (instance-payload instance))))
    (or (and describer
             (multiple-value-bind (name place)
                 (ignore-errors (funcall describer))
               (and (stringp name) (list name place))))
        (list (instance-title instance) nil))))

(defun show-row-text (pane instance)
  "Say on the row of INSTANCE what it is called and where it is."
  (let ((labels (gethash instance (pane-labels pane))))
    (when labels
      (destructuring-bind (name place) (describe-instance instance)
        (setf (gir:property (first labels) "label") name
              (gir:property (second labels) "label") (or place "")
              (widget-visible-p (second labels)) (and place t))))))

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
chooses the instance, which is taken from the title, so that the list is
not made again under a button that is being pressed."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 0))
        (label (make-label :str (instance-title instance)))
        (place (make-label :str ""))
        (click (make-gesture-click))
        (set (pane-set pane)))
    (setf (gir:property label "xalign") 0.0
          (gir:property label "ellipsize") 3
          (widget-hexpand-p place) t
          (gir:property place "xalign") 0.0
          (gir:property place "ellipsize") 3)
    (widget-add-css-class place "instance-place")
    (setf (gethash instance (pane-labels pane)) (list label place))
    (show-row-text pane instance)
    (widget-add-css-class row "instance-row")
    (cond ((eq instance (instance-set-current set))
           (widget-add-css-class row "instance-active"))
          ((member instance (instance-set-shown set))
           (widget-add-css-class row "instance-shown")))
    (let ((click-place (make-gesture-click)))
      (dolist (gesture (list click click-place))
        (connect gesture "pressed"
                 (lambda (gesture presses x y)
                   (declare (ignore gesture presses x y))
                   (choose-instance pane instance))))
      (widget-add-controller label click)
      (widget-add-controller place click-place))
    (box-append row label)
    (box-append row place)
    (box-append row (make-hover-button
                     "view-dual-symbolic" "Split"
                     (lambda ()
                       (add-page pane :group (instance-group instance)
                                      :split t))))
    (box-append row (make-hover-button
                     "user-trash-symbolic" "Close"
                     (lambda () (close-instance pane instance))))
    row))

(defun make-heading (pane name)
  "Return the heading of the group NAME in the list of PANE, as that of a
section of the sidebar: its name in capitals with an arrow that points
down while the group is open and right while it is shut. A click shuts it
or opens it."
  (let* ((header (make-button))
         (row (make-box :orientation +orientation-horizontal+ :spacing 6))
         (shut (gethash name (pane-shut pane)))
         (down (make-image :icon-name "yogi-chevron-down-symbolic"))
         (right (make-image :icon-name "yogi-chevron-right-symbolic"))
         (label (make-label :str (string-upcase name))))
    (setf (image-pixel-size down) 12
          (image-pixel-size right) 12
          (widget-visible-p down) (not shut)
          (widget-visible-p right) (and shut t)
          (gir:property label "xalign") 0.0
          (gir:property label "ellipsize") 3
          (widget-margin-start row) 6
          (button-child header) row)
    (widget-add-css-class header "flat")
    (widget-add-css-class header "section-header")
    (widget-add-css-class label "caption-heading")
    (box-append row down)
    (box-append row right)
    (box-append row label)
    (connect header "clicked"
             (lambda (button)
               (declare (ignore button))
               (if (gethash name (pane-shut pane))
                   (remhash name (pane-shut pane))
                   (setf (gethash name (pane-shut pane)) t))
               (fill-list pane)))
    header))

(defun fill-list (pane)
  "Make the list of PANE again: a heading for each group, then, unless the
group is shut, a row for each of its instances."
  (dolist (child (pane-children pane))
    (box-remove (pane-list pane) child))
  (setf (pane-children pane) '())
  (dolist (group (instance-groups (pane-set pane)))
    (let ((heading (make-heading pane (car group))))
      (box-append (pane-list pane) heading)
      (push heading (pane-children pane))
      (unless (gethash (car group) (pane-shut pane))
        (dolist (instance (cdr group))
          (let ((row (make-row pane instance)))
            (box-append (pane-list pane) row)
            (push row (pane-children pane))))))))

(defun refresh (pane &optional (grab t))
  "Draw the list and the pages of PANE again after the instances changed,
and give the keyboard to the current one, unless GRAB is false."
  (fill-list pane)
  (show-pages pane)
  (show-target pane)
  (when grab
    (focus-current pane)))

(defun choose-instance (pane instance)
  "Make INSTANCE the one that PANE shows."
  (when (select-instance (pane-set pane) instance)
    (refresh pane)))

(defvar *closers* '()
  "The functions that end the instances that are open, in every window,
the one that was made last first.")

(defun close-all-instances ()
  "End every instance that is open, as a terminal's shell and a REPL's
reader thread and Lisp, which nothing else ends when the last window is
closed. Errors are ignored."
  (dolist (closer (shiftf *closers* '()))
    (ignore-errors (funcall closer))))

(defun close-instance (pane instance)
  "End INSTANCE and take its page out of PANE."
  (let ((payload (instance-payload instance)))
    (setf *closers* (remove (second payload) *closers*))
    (handler-case (when (second payload) (funcall (second payload)))
      (error (condition)
        (log-problem "~A: ~A" (instance-title instance) condition)))
    (remhash instance (pane-labels pane))
    (remove-instance (pane-set pane) instance)
    (refresh pane)))

(defun add-page (pane &key group split (grab t))
  "Make an instance with the maker of PANE, in GROUP, which is the target
of PANE when it is NIL, and show it, beside the ones that are shown when
SPLIT is true. The keyboard goes to it, unless GRAB is false. Return true
when there was one made."
  (handler-case
      (let* ((group (or group (target pane)))
             (cell (list nil))
             (*instance-changed*
               (lambda ()
                 (let ((instance (car cell)))
                   (when instance
                     (show-row-text pane instance)))))
             (*close-instance*
               (lambda ()
                 (let ((instance (car cell)))
                   (when (and instance
                              (member instance
                                      (instance-set-instances
                                       (pane-set pane))))
                     (close-instance pane instance))))))
        (multiple-value-bind (page made close focus describer)
            (funcall (pane-maker pane) (pane-frame pane) group)
          (when page
            (when close
              (push close *closers*))
            (remhash made (pane-shut pane))
            (setf (car cell)
                  (add-instance (pane-set pane) made (pane-prefix pane)
                                (list page close focus describer)
                                :split split))
            (refresh pane grab)
            t)))
    (error (condition)
      (log-problem "~A: ~A" (pane-prefix pane) condition)
      nil)))


;;; The actions

(defun clear-box (box)
  "Take everything out of BOX."
  (loop :for child := (gtk:widget-first-child box)
        :while child
        :do (box-remove box child)))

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
               (clear-box box)
               (funcall fill pane box popover)))
    button))

(defun menu-item (box popover text function &optional (mark nil))
  "Add an entry to BOX, the content of POPOVER, that says TEXT and calls
FUNCTION, after the menu is closed. It has a check when MARK is true."
  (let* ((item (make-button))
         (row (make-box :orientation +orientation-horizontal+ :spacing 6))
         (check (make-image :icon-name "object-select-symbolic"))
         (label (make-label :str text)))
    (setf (gir:property check "opacity") (if mark 1.0 0.0)
          (gir:property label "xalign") 0.0
          (widget-hexpand-p label) t
          (button-child item) row)
    (widget-add-css-class item "flat")
    (box-append row check)
    (box-append row label)
    (connect item "clicked"
             (lambda (item)
               (declare (ignore item))
               (popover-popdown popover)
               (funcall function)))
    (box-append box item)))

(defun fill-groups (pane box popover)
  "Fill BOX with an entry for each group that can be added to, the one
that the button adds to marked, choosing which sets it, and then the
extras, which are what else can be added."
  (let ((target (target pane)))
    (dolist (name (offered pane))
      (menu-item box popover name
                 (let ((name name)) (lambda () (set-target pane name)))
                 (string= name target))))
  (when (pane-extras pane)
    (box-append box (make-separator :orientation +orientation-horizontal+))
    (dolist (extra (pane-extras pane))
      (destructuring-bind (label kind &optional form) extra
        (if (eq kind :form)
            (let ((item (make-button :label label)))
              (setf (gir:property (button-child item) "xalign") 0.0)
              (widget-add-css-class item "flat")
              (connect item "clicked"
                       (lambda (item)
                         (declare (ignore item))
                         (clear-box box)
                         (funcall form pane box popover)))
              (box-append box item))
            (menu-item box popover label
                       (let ((function kind))
                         (lambda () (funcall function pane)))))))))

(defun fill-more (pane box popover)
  "Fill BOX with the entries of the menu of the other things to do."
  (menu-item box popover "Close all"
             (lambda ()
               (dolist (instance (copy-list
                                  (instance-set-instances (pane-set pane))))
                 (close-instance pane instance)))))

(defun make-actions (pane)
  "Return the buttons that go on the right of the tabs for PANE: one that
adds an instance to the target group, a menu of the groups and of what
else can be added, which are drawn as one button, and a menu of what else
there is to do."
  (let ((actions (make-box :orientation +orientation-horizontal+
                           :spacing 0))
        (joined (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (add (make-button :icon-name "list-add-symbolic"))
        (groups (make-popover-menu pane #'fill-groups))
        (more (make-popover-menu pane #'fill-more)))
    (setf (pane-add pane) add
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

(defun make-instances (frame maker prefix empty &key (groups
                                                      (constantly '()))
                                                     extras)
  "Return a page for FRAME that holds instances made by MAKER, titled with
PREFIX and a number, with one made already, or NIL when that cannot be.
When none is left it says EMPTY. GROUPS is a function of the frame that
returns the names of the groups that can be added to, and EXTRAS are the
other entries of the menu: each a label and a function of the pane, or a
label, :FORM and a function of the pane, the box of the menu and its
popover that fills the box with a form."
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
                          :maker maker :prefix prefix :groups groups
                          :extras extras)))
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
    (setf (gethash outer *panes*) pane)
    (and (add-page pane :grab nil) outer)))


;;; The ring

(defun ring-entries (frame)
  "Return the instances of FRAME that the ring goes round, as lists of the
name of their tab, their pane and themselves: those of the tabs of the
dock in the order of the tabs, and in each the order they were made. A tab
that has not been shown has none."
  (loop :for tab :in *dock-tabs*
        :for name := (dock-tab-name tab)
        :for pane := (let ((page (dock-page frame name)))
                       (and page (gethash page *panes*)))
        :when pane
          :append (loop :for instance
                          :in (instance-set-instances (pane-set pane))
                        :collect (list name pane instance))))

(defun ring-position (entries)
  "Return the place in ENTRIES of the instance that is on show in the tab
that the dock has chosen, or NIL when there is none."
  (position-if (lambda (entry)
                 (and (eq (first entry) (setting :dock-tab))
                      (eq (third entry)
                          (instance-set-current
                           (pane-set (second entry))))))
               entries))

(defun cycle-ring (frame step)
  "Go STEP instances on round the terminals and REPLs of FRAME, which is
back when STEP is negative, to the tab of the one that comes, showing the
dock if it is hidden, and give it the keyboard. From a tab that is not
one of them it goes to the first, or to the last when going back. Return
true, or NIL when there are none."
  (let* ((entries (ring-entries frame))
         (count (length entries))
         (here (and entries (ring-position entries))))
    (cond ((null entries)
           (say frame "No terminal or REPL is open")
           nil)
          (t
           (destructuring-bind (name pane instance)
               (nth (cond (here (mod (+ here step) count))
                          ((plusp step) 0)
                          (t (1- count)))
                    entries)
             (show-dock frame name)
             (choose-instance pane instance)
             t)))))

(define-command :next-terminal (frame)
  "Go to the next terminal or REPL of the dock, round all of them."
  (or (cycle-ring frame 1) :pass))

(define-command :previous-terminal (frame)
  "Go to the previous terminal or REPL of the dock, round all of them."
  (or (cycle-ring frame -1) :pass))

(bind-key :window "C-PageDown" :next-terminal)
(bind-key :window "C-PageUp" :previous-terminal)
