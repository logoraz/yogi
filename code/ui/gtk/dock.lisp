(defpackage :yogi/ui/gtk/dock
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+propagation-phase-capture+
                #:adjustment-upper
                #:adjustment-value
                #:box-append
                #:box-remove
                #:button-icon-name
                #:connect
                #:event-controller-propagation-phase
                #:make-box
                #:make-button
                #:make-event-controller-motion
                #:make-gesture-click
                #:make-label
                #:make-scrolled-window
                #:make-stack
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-policy
                #:scrolled-window-vadjustment
                #:stack-add-named
                #:stack-remove
                #:stack-visible-child-name
                #:text-buffer-text
                #:text-view-buffer
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-cursor-from-name
                #:widget-grab-focus
                #:widget-halign
                #:widget-height
                #:widget-hexpand-p
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-is-ancestor
                #:widget-root
                #:widget-valign
                #:widget-vexpand-p
                #:widget-visible-p
                #:window-focus)
  (:import-from :yogi/core/buffer
                #:messages-buffer
                #:messages-lines
                #:watch-messages)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:import-from :yogi/core/undo
                #:add-hook
                #:remove-hook)
  (:import-from :yogi/workbench/dock
                #:*dock-tabs*
                #:*dock-watchers*
                #:dock-tab-buffer-function
                #:dock-tab-name
                #:dock-tab-note
                #:dock-tab-title
                #:dock-tab-widget-function
                #:dock-focused-p
                #:dock-visible-p
                #:find-dock-tab
                #:focus-dock
                #:hide-dock
                #:show-dock)
  (:import-from :yogi/ui/gtk/frame
                #:frame-dock
                #:window-frame)
  (:import-from :yogi/workbench/frame
                #:set-zone)
  (:export #:wrap-dock
           #:dock-page
           #:apply-dock-settings
           #:page-actions)
  (:documentation "The dock drawn with GTK: under the panes of the window
a line to drag, with a row of tabs, in capitals, and a button to close it,
over the page of the tab that is chosen.

The page of a tab is made the first time the tab is shown. A tab with a
buffer of messages shows its lines, the oldest first, and follows them as
they are said; a tab that has a widget function shows what it makes; any
other says what its note says.

A page may have actions, which are shown on the right of the row of tabs
for as long as its tab is chosen, as the buttons of the terminals of VS
Code are; they are kept with PAGE-ACTIONS. On their right the dock has a
button that makes it as high as the window allows, and the one that closes
it."))

(in-package :yogi/ui/gtk/dock)


;;; Code:

(defstruct (dock-view (:copier nil))
  "The widgets of the dock of one window: BOX, which holds the SASH, the
line that is dragged, and the PANEL, whose height is the height of the
dock; the BAR of the buttons of the tabs, as an alist of the name of a tab
and its button, in BUTTONS; the STACK of the pages, which PAGES has as an
alist of the name of a tab, the tab that the page was made for and the
page; DRAGGING, which is the distance from the top of the line to the
pointer while it is dragged, or NIL; the OUTER box that holds the panes
over the dock; the SLOT that holds the actions of the page that is shown,
which are ACTIONS; and the button that MAXIMIZES the dock, with whether
it is MAXIMIZED; and the HOLDER of the panes over the dock."
  (box nil)
  (outer nil)
  (holder nil)
  (slot nil)
  (actions nil)
  (maximize nil)
  (maximized nil)
  (sash nil)
  (panel nil)
  (bar nil)
  (stack nil)
  (buttons '())
  (pages '())
  (dragging nil))

(defconstant +dock-minimum-height+ 80
  "The least height, in pixels, that the dock can be dragged to.")

(defvar *page-actions* (make-hash-table :test 'eq :weakness :key)
  "The actions of pages, a widget for each page that has them.")

(defun page-actions (page)
  "Return the widget that holds the actions of PAGE, which the dock shows
on the right of its tabs while the page is shown, or NIL."
  (gethash page *page-actions*))

(defun (setf page-actions) (widget page)
  "Keep WIDGET as the actions of PAGE."
  (setf (gethash page *page-actions*) widget))

(defun page-name (tab)
  "Return the name that the stack of the dock calls the page of TAB by."
  (string-downcase (symbol-name (dock-tab-name tab))))


;;; Pages

(defun make-note-page (text)
  "Return a page that says TEXT, in the middle of it."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (label (make-label :str text)))
    (setf (widget-halign label) +align-center+
          (widget-valign label) +align-center+
          (widget-hexpand-p label) t
          (widget-vexpand-p label) t)
    (widget-add-css-class label "dim-label")
    (box-append box label)
    box))

(defun make-messages-page (buffer)
  "Return a page that shows the lines of the messages BUFFER, the oldest
first, and has them again, scrolled to the last, when one is said."
  (let ((view (make-text-view))
        (scroller (make-scrolled-window))
        (pending nil))
    (setf (gir:property view "editable") nil
          (gir:property view "cursor-visible") nil
          (gir:property view "monospace") t
          (gir:property view "left-margin") 4
          (gir:property view "right-margin") 4
          (gir:property view "top-margin") 0
          (gir:property view "bottom-margin") 0
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-policy scroller)
          (list +policy-type-automatic+ +policy-type-automatic+)
          (scrolled-window-child scroller) view)
    (widget-add-css-class view "dock-text")
    (widget-add-css-class scroller "dock-page")
    (labels ((to-end ()
               (let ((adjustment (scrolled-window-vadjustment scroller)))
                 (setf (adjustment-value adjustment)
                       (adjustment-upper adjustment)))
               nil)
             (refill ()
               (setf pending nil
                     (text-buffer-text (text-view-buffer view))
                     (format nil "~{~A~^~%~}" (messages-lines buffer)))
               ;; The size of the text is known after it is laid out.
               (glib:idle-add (lambda () (glib:idle-add #'to-end) nil))
               nil))
      (refill)
      (watch-messages buffer
                      (lambda (line)
                        (declare (ignore line))
                        ;; Said from any thread; the view is for the main.
                        (unless pending
                          (setf pending t)
                          (run-on-main
                           (lambda ()
                             (glib:idle-add #'refill)
                             nil))))))
    scroller))

(defun make-tab-page (frame tab)
  "Return the page of TAB for FRAME: what its widget function makes, else
the lines of its messages buffer, else its note."
  (let* ((buffer-function (dock-tab-buffer-function tab))
         (buffer (and buffer-function (funcall buffer-function)))
         (widget-function (dock-tab-widget-function tab)))
    (cond ((and widget-function (funcall widget-function frame)))
          ((typep buffer 'messages-buffer) (make-messages-page buffer))
          (t (make-note-page (or (dock-tab-note tab) "Nothing to show."))))))

(defun ensure-page (frame dock tab)
  "Make the page of TAB in the stack of DOCK, if it has none that is of
this tab, and return it."
  (let ((entry (assoc (dock-tab-name tab) (dock-view-pages dock))))
    (if (and entry (eq (second entry) tab))
        (third entry)
        (progn
          (when entry
            (stack-remove (dock-view-stack dock) (third entry))
            (setf (dock-view-pages dock)
                  (remove entry (dock-view-pages dock))))
          (let ((page (make-tab-page frame tab)))
            (stack-add-named (dock-view-stack dock) page (page-name tab))
            (push (list (dock-tab-name tab) tab page)
                  (dock-view-pages dock))
            page)))))

(defun dock-page (frame name)
  "Return the page of the tab NAME in the dock of FRAME, or NIL when the
tab has not been shown yet, so that it has none."
  (let ((dock (frame-dock frame)))
    (and dock (third (assoc name (dock-view-pages dock))))))

(defun drop-stale-pages (dock)
  "Take the pages out of the stack of DOCK that are of tabs that are no
longer there or that were defined again."
  (dolist (entry (copy-list (dock-view-pages dock)))
    (unless (eq (second entry) (find-dock-tab (first entry)))
      (stack-remove (dock-view-stack dock) (third entry))
      (setf (dock-view-pages dock)
            (remove entry (dock-view-pages dock))))))


;;; Tabs

(defun current-tab ()
  "Return the tab that the setting :DOCK-TAB names, or the first one when
there is no such tab, or NIL when there are none."
  (or (find-dock-tab (setting :dock-tab))
      (first *dock-tabs*)))

(defun mark-buttons (dock)
  "Give the button of the tab that is shown the class of the one that is
chosen, and the others lose it."
  (let ((tab (current-tab)))
    (loop :for (name . button) :in (dock-view-buttons dock)
          :do (if (and tab (eq name (dock-tab-name tab)))
                  (widget-add-css-class button "dock-tab-active")
                  (widget-remove-css-class button "dock-tab-active")))))

(defun show-actions (dock widget)
  "Show WIDGET, or nothing, in the slot for actions of DOCK."
  (let ((old (dock-view-actions dock)))
    (unless (eq old widget)
      (when old
        (box-remove (dock-view-slot dock) old))
      (when widget
        (box-append (dock-view-slot dock) widget))
      (setf (dock-view-actions dock) widget))))

(defun show-tab (frame dock)
  "Show the page of the current tab in DOCK, which is made if need be, and
its actions."
  (let ((tab (current-tab)))
    (if tab
        (let ((page (ensure-page frame dock tab)))
          (setf (stack-visible-child-name (dock-view-stack dock))
                (page-name tab))
          (show-actions dock (page-actions page)))
        (show-actions dock nil))
    (mark-buttons dock)))

(defun choose-tab (frame name)
  "Choose the tab NAME in the dock of FRAME, and keep it for next time."
  (let ((dock (frame-dock frame)))
    (when (and dock (find-dock-tab name))
      (setf (setting :dock-tab) name)
      (show-tab frame dock))))

(defun fill-bar (frame dock)
  "Make the buttons of the tabs again, one for each, with its title in
capitals."
  (dolist (entry (dock-view-buttons dock))
    (box-remove (dock-view-bar dock) (cdr entry)))
  (setf (dock-view-buttons dock) '())
  (dolist (tab *dock-tabs*)
    (let ((name (dock-tab-name tab))
          (button (make-button :label (string-upcase (dock-tab-title tab)))))
      (widget-add-css-class button "flat")
      (widget-add-css-class button "dock-tab")
      (connect button "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (choose-tab frame name)))
      (box-append (dock-view-bar dock) button)
      (push (cons name button) (dock-view-buttons dock))))
  (setf (dock-view-buttons dock) (nreverse (dock-view-buttons dock))))

(defun refresh-dock (frame)
  "Draw the dock of FRAME again after its tabs changed."
  (let ((dock (frame-dock frame)))
    (when dock
      (drop-stale-pages dock)
      (fill-bar frame dock)
      (show-tab frame dock))))


;;; Size

(defun most-height (outer)
  "Return the greatest height that the dock can have in OUTER, which holds
it."
  (max +dock-minimum-height+ (- (widget-height outer) 120)))

(defun apply-height (dock)
  "Give the panel of DOCK the height that the setting :DOCK-HEIGHT says.
While it is maximized the panes over it are hidden, and it has all the
room there is."
  (let* ((full (and (dock-view-maximized dock) (dock-view-outer dock) t))
         (panel (dock-view-panel dock)))
    (setf (widget-visible-p (dock-view-holder dock)) (not full)
          (widget-vexpand-p (dock-view-box dock)) full
          (widget-vexpand-p panel) full)
    (gir:invoke (panel 'set-size-request)
                -1 (if full -1 (setting :dock-height)))))

(defun set-maximized (dock flag)
  "Make the dock as high as it can be when FLAG is true, else as high as
the setting says, and show it on the button."
  (setf (dock-view-maximized dock) (and flag t))
  (setf (button-icon-name (dock-view-maximize dock))
        (if flag "yogi-restore-symbolic" "yogi-maximize-symbolic")
        (widget-tooltip-text (dock-view-maximize dock))
        (if flag "Restore the panel size" "Maximize the panel"))
  (apply-height dock))

(defun apply-dock-settings (frame)
  "Show or hide the dock of FRAME, give it its height and its tab, as the
settings say."
  (let ((dock (frame-dock frame)))
    (when dock
      (apply-height dock)
      (refresh-dock frame)
      (setf (widget-visible-p (dock-view-box dock))
            (and (setting :dock-visible) t)))))

(defun drag-height (outer dock y)
  "Return the height of the dock that puts the top of its line at Y, a
distance from the top of OUTER, which holds it, less the distance that the
pointer was from that top when it took hold of it."
  (let* ((line (widget-height (dock-view-sash dock)))
         (wanted (- (widget-height outer)
                    (- y (dock-view-dragging dock))
                    line))
         (most (most-height outer)))
    (max +dock-minimum-height+ (min most (round wanted)))))

(defun connect-sash (outer dock)
  "Let the line of DOCK be dragged with the mouse, which sets the height
in the settings. The motion is taken from OUTER, which does not move
while the dock grows, so that the line follows the pointer."
  (let ((sash (dock-view-sash dock))
        (click (make-gesture-click))
        (motion (make-event-controller-motion)))
    (connect click "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x))
               (when (dock-view-maximized dock)
                 (setf (setting :dock-height)
                       (min (widget-height (dock-view-panel dock))
                            (most-height outer)))
                 (set-maximized dock nil))
               (setf (dock-view-dragging dock) y)))
    (connect click "released"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x y))
               (setf (dock-view-dragging dock) nil)))
    (widget-add-controller sash click)
    (setf (event-controller-propagation-phase motion)
          +propagation-phase-capture+)
    (connect motion "motion"
             (lambda (controller x y)
               (declare (ignore controller x))
               (when (dock-view-dragging dock)
                 (setf (setting :dock-height) (drag-height outer dock y))
                 (apply-height dock))))
    (widget-add-controller outer motion)))


;;; The dock

(defun make-close-button (frame)
  "Return the button that hides the dock of FRAME."
  (let ((button (make-button :icon-name "window-close-symbolic")))
    (setf (widget-tooltip-text button) "Close the panel (C-`)")
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (hide-dock frame)))
    button))

(defun make-maximize-button (dock)
  "Return the button that makes the dock as high as the window allows, and
back."
  (let ((button (make-button :icon-name "yogi-maximize-symbolic")))
    (setf (widget-tooltip-text button) "Maximize the panel")
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (set-maximized dock (not (dock-view-maximized dock)))))
    button))

(defun make-grip ()
  "Return the three dots, centered, that show the line above the dock is
one to drag."
  (let ((grip (make-box :orientation +orientation-horizontal+
                        :spacing 4)))
    (setf (widget-halign grip) +align-center+
          (widget-valign grip) +align-center+
          (widget-vexpand-p grip) t)
    (dotimes (count 3)
      (let ((dot (make-box :orientation +orientation-vertical+
                           :spacing 0)))
        (widget-add-css-class dot "dock-grip-dot")
        (box-append grip dot)))
    grip))

(defun wrap-dock (frame holder)
  "Return what holds HOLDER, the panes of FRAME, with the dock under it,
and keep the widgets of the dock in FRAME. The dock starts as the settings
say, and follows the tabs as they change."
  (let* ((outer (make-box :orientation +orientation-vertical+ :spacing 0))
         (box (make-box :orientation +orientation-vertical+ :spacing 0))
         (sash (make-box :orientation +orientation-vertical+ :spacing 0))
         (panel (make-box :orientation +orientation-vertical+ :spacing 0))
         (header (make-box :orientation +orientation-horizontal+
                           :spacing 0))
         (bar (make-box :orientation +orientation-horizontal+ :spacing 0))
         (slot (make-box :orientation +orientation-horizontal+ :spacing 0))
         (stack (make-stack))
         (dock (make-dock-view :box box :outer outer :holder holder
                               :sash sash
                               :panel panel :bar bar :slot slot
                               :stack stack)))
    (setf (widget-hexpand-p outer) t
          (widget-vexpand-p outer) t
          (widget-hexpand-p bar) t
          (widget-vexpand-p stack) t
          (widget-hexpand-p stack) t
          (widget-vexpand-p box) nil
          (widget-cursor-from-name sash) "ns-resize")
    (widget-add-css-class sash "section-sash")
    (widget-add-css-class sash "dock-sash")
    (box-append sash (make-grip))
    (widget-add-css-class panel "dock")
    (widget-add-css-class header "dock-header")
    (setf (dock-view-maximize dock) (make-maximize-button dock))
    (box-append header bar)
    (box-append header slot)
    (box-append header (dock-view-maximize dock))
    (box-append header (make-close-button frame))
    (box-append panel header)
    (box-append panel stack)
    (box-append box sash)
    (box-append box panel)
    (box-append outer holder)
    (box-append outer box)
    (setf (frame-dock frame) dock)
    (let ((gesture (make-gesture-click)))
      (setf (event-controller-propagation-phase gesture)
            +propagation-phase-capture+)
      (connect gesture "pressed"
               (lambda (gesture presses x y)
                 (declare (ignore gesture presses x y))
                 (set-zone frame :dock)))
      (widget-add-controller panel gesture))
    (connect-sash outer dock)
    (let ((watcher (lambda () (refresh-dock frame))))
      (add-hook *dock-watchers* watcher)
      ;; A window that is gone is not drawn again when the tabs change.
      (connect outer "destroy"
               (lambda (widget)
                 (declare (ignore widget))
                 (remove-hook *dock-watchers* watcher))))
    (apply-dock-settings frame)
    outer))

(defmethod dock-visible-p ((frame window-frame))
  (let ((dock (frame-dock frame)))
    (and dock (widget-visible-p (dock-view-box dock)) t)))

(defmethod show-dock ((frame window-frame) &optional tab)
  (let ((dock (frame-dock frame)))
    (when dock
      (when (and tab (find-dock-tab tab))
        (setf (setting :dock-tab) tab))
      (setf (setting :dock-visible) t)
      (apply-dock-settings frame)
      t)))

(defmethod hide-dock ((frame window-frame))
  (let ((dock (frame-dock frame)))
    (when dock
      (setf (setting :dock-visible) nil)
      (apply-dock-settings frame)
      t)))

(defmethod dock-focused-p ((frame window-frame))
  (let* ((dock (frame-dock frame))
         (panel (and dock (dock-view-panel dock)))
         (root (and panel (widget-root panel)))
         (focus (and root (window-focus root))))
    (and focus (widget-is-ancestor focus panel) t)))

(defmethod focus-dock ((frame window-frame))
  (let ((dock (frame-dock frame)))
    (when dock
      (unless (dock-visible-p frame)
        (show-dock frame))
      (set-zone frame :dock)
      (let ((tab (current-tab)))
        (when tab
          (let ((page (ensure-page frame dock tab)))
            (glib:idle-add
             (lambda ()
               (unless (ignore-errors
                        (gir:invoke (page 'child-focus) 0))
                 (ignore-errors (widget-grab-focus page)))
               nil)))))
      t)))
