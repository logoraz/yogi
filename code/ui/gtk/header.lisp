(defpackage :yogi/ui/gtk/header
  (:use :cl)
  (:import-from :gtk
                #:+selection-mode-single+
                #:connect
                #:label-xalign
                #:make-box
                #:box-append
                #:list-box-row-index
                #:list-box-selection-mode
                #:button-child
                #:make-button
                #:make-image
                #:make-label
                #:make-list-box
                #:make-popover
                #:make-separator
                #:make-scrolled-window
                #:popover-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:scrolled-window-child
                #:scrolled-window-max-content-height
                #:scrolled-window-min-content-height
                #:scrolled-window-propagate-natural-height-p
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-parent
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:+align-center+
                #:+pack-type-end+
                #:+propagation-phase-capture+
                #:event-controller-propagation-phase
                #:make-gesture-click
                #:make-center-box
                #:center-box-start-widget
                #:center-box-center-widget
                #:center-box-end-widget
                #:make-window-controls
                #:make-window-handle
                #:widget-add-controller
                #:window-handle-child
                #:widget-sensitive-p
                #:widget-valign
                #:make-menu-button
                #:menu-button-icon-name
                #:menu-button-popover)
  (:import-from :yogi/core/dired
                #:refresh)
  (:import-from :yogi/core/keymap
                #:run-command
                #:bind-key
                #:define-command)
  (:import-from :yogi/workbench/startup
                #:commands-text-p)
  (:import-from :yogi/workbench/pane
                #:act
                #:focus-zone
                #:pane-buffer
                #:pane-directory
                #:toggle-view-mode)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view-minibuffer-list
                #:pane-view-minibuffer-entry
                #:pane-view-pill
                #:pane-view-back-button
                #:pane-view-forward-button
                #:pane-view-up-button)
  (:import-from :yogi/ui/gtk/dired
                #:make-icon-size-controls)
  (:import-from :yogi/workbench/minibuffer
                #:minibuffer-task-p
                #:setting-minibuffer-p
                #:start-typing)
  (:import-from :yogi/workbench/providers
                #:provider-for-text)
  (:import-from :yogi/ui/gtk/minibuffer-list
                #:minibuffer-list
                #:mlist-open-p
                #:mlist-text
                #:mlist-places
                #:mlist-section
                #:make-minibuffer-list
                #:refresh-minibuffer-list
                #:open-minibuffer-list
                #:close-minibuffer-list
                #:go-to-row)
  (:import-from :yogi/workbench/preview
                #:preview-items
                #:preview-state)
  (:import-from :yogi/workbench/menu
                #:settings-items
                #:menu-bar-menus)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/ui/gtk/basket
                #:make-bookmark-button
                #:make-context-button)
  (:import-from :yogi/ui/gtk/frame
                #:frame-header
                #:frame-nav)
  (:import-from :yogi/ui/gtk/minibuffer
                #:make-minibuffer)
  (:import-from :yogi/ui/gtk/menu
                #:make-items-button
                #:fill-menu)
  (:import-from :yogi/workbench/basket
                #:context-switcher-items
                #:contexts-of)
  (:import-from :yogi/workbench/frame
                #:say
                #:toggle-split
                #:frame-active
                #:frame-status-line)
  (:import-from :yogi/ui/gtk/basket-rail
                #:make-logo)
  (:export #:make-header-minibuffer
           #:make-tool-button
           #:connect-zone-click
           #:make-nav
           #:make-titlebar
           #:make-menu-bar
           #:make-settings-button
           #:make-switcher-button)
  (:documentation "The header of the window: the title bar with the logo,
the menus and the buttons of the active pane, the Command Palette in a pill
in the middle, with the controls that list favorites, history and files, and
the buttons that switch and set."))

(in-package :yogi/ui/gtk/header)


;;; Code:

;;; Menu Bar

(defun make-menu-title (title items-function)
  "Return the button of a menu called TITLE, which opens the items that
ITEMS-FUNCTION, a function with no arguments, returns."
  (let ((button (make-menu-button))
        (popover (make-popover)))
    (setf (gir:property button "child") (make-label :str title)
          (menu-button-popover button) popover
          (popover-has-arrow-p popover) nil)
    (widget-add-css-class button "menu-title")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))

(defun make-menu-bar (frame)
  "Return the menu bar of the window of FRAME: its menus, one after the
other."
  (let ((bar (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class bar "menu-bar")
    (loop :for (title . items-function) :in (menu-bar-menus frame)
          :do (box-append bar (make-menu-title title items-function)))
    bar))


(defun make-settings-button (items-function)
  "Return the button, three dots, that opens the menu of the items that
ITEMS-FUNCTION returns, as MAKE-ITEMS-BUTTON takes them."
  (make-items-button "yogi-more-symbolic" "Settings" items-function))

;;; The Switcher

(defun make-switcher-button (icon tooltip items-function)
  "Return a button, with only the ICON, that opens a menu of the items that
ITEMS-FUNCTION, a function with no arguments, returns, as MAKE-ITEMS-BUTTON
takes them. They are asked for each time the menu opens."
  (let* ((button (make-menu-button))
         (popover (make-popover)))
    (setf (menu-button-icon-name button) icon
          (menu-button-popover button) popover
          (widget-tooltip-text button) tooltip)
    (widget-add-css-class button "flat")
    (widget-add-css-class button "context-switcher")
    (connect popover "show"
             (lambda (popover)
               (let ((box (make-box :orientation +orientation-vertical+
                                    :spacing 0)))
                 (widget-add-css-class box "tight-menu")
                 (fill-menu box (funcall items-function) popover)
                 (setf (popover-child popover) box))))
    button))

(defun make-tool-button (view icon tooltip function)
  "Return a button with the icon named ICON and a TOOLTIP that calls
FUNCTION on the directory of VIEW when it is clicked, then shows the
result."
  (let ((button (make-button :icon-name icon)))
    (setf (widget-tooltip-text button) tooltip)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act view (lambda ()
                           (funcall function
                                    (pane-directory view))))))
    button))

(defun connect-zone-click (widget function)
  "Call FUNCTION when WIDGET is clicked anywhere, whatever the click
goes on to do inside it."
  (let ((gesture (make-gesture-click)))
    (setf (event-controller-propagation-phase gesture)
          +propagation-phase-capture+)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses x y))
               (funcall function)))
    (widget-add-controller widget gesture)))

(defun make-header-minibuffer (view)
  "Return what goes in the middle of the header while VIEW is the active
pane: the minibuffer, a pill of the width that the setting
:ADDRESS-BAR-WIDTH says, with the location in it and, at its end, the
button of the controls, whose panel has the star that bookmarks the place."
  (let ((pill (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (setf (widget-valign pill) +align-center+
          (widget-margin-top pill) 2
          (widget-margin-bottom pill) 2
          (pane-view-pill view) pill)
    (gir:invoke (pill 'set-size-request) (setting :address-bar-width) -1)
    (widget-add-css-class pill "location-pill")
    (connect-zone-click pill (lambda () (focus-zone view :bar)))
    (box-append pill (make-minibuffer view))
    (box-append pill (make-controls-button
                      view (list (make-bookmark-button view)
                                (make-context-button view))))
    pill))

(defun make-nav (view)
  "Return the buttons to move about that go after the menus while VIEW is
the active pane: back and forward, up, and reload."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class box "nav-buttons")
    (box-append box (pane-view-back-button view))
    (box-append box (pane-view-forward-button view))
    (box-append box (pane-view-up-button view))
    (box-append box (make-tool-button view "view-refresh-symbolic"
                                      "Reload" #'refresh))
    box))

(defun make-split-button (frame)
  "Return a button that splits the window of FRAME in two, or closes the
other pane when it is split."
  (let ((button (make-button :icon-name "view-dual-symbolic")))
    (setf (widget-tooltip-text button) "Split or join the panes (C-x 3)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-split frame)))
    button))

(defun make-view-button (frame)
  "Return a button that shows the entries of the active pane of FRAME as a
grid if they are a list, and as a list if they are a grid."
  (let ((button (make-button :icon-name "yogi-grid-symbolic")))
    (setf (widget-tooltip-text button)
          "Switch between list and grid (the ( key)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-view-mode (frame-active frame))))
    button))

(defun update-preview-button (button frame)
  "Tell BUTTON, the preview button of FRAME, what the active pane shows:
it is dim when the text has no preview, as the text of a program has none,
and it has the color of the accent while the pane shows a preview."
  (let ((state (preview-state (pane-buffer (frame-active frame)))))
    (setf (widget-sensitive-p button) (and state t))
    (if (eq state :preview)
        (widget-add-css-class button "yogi-previewing")
        (widget-remove-css-class button "yogi-previewing"))))

(defun make-preview-button (frame)
  "Return the button that opens the menu to edit, preview or print the
text of the active pane of FRAME, and is dim when there is nothing to
preview. It is brought up to date by the status line of FRAME, which is told
whenever the pane shows something else."
  (let ((button (make-items-button
                 "view-reveal-symbolic"
                 "Edit, preview or print to PDF (C-c C-p)"
                 (lambda () (preview-items frame))))
        (say (frame-status-line frame)))
    (update-preview-button button frame)
    (setf (frame-status-line frame)
          (lambda ()
            (when say
              (funcall say))
            (update-preview-button button frame)))
    button))

(define-command :command-palette (frame)
  "Type a command in the minibuffer of the active pane, as in M-x: the
commands that what is typed fuzzy matches are listed under it, and Enter
runs the chosen one."
  (start-typing (frame-active frame) ">"))

(bind-key :window "M-x" :command-palette)

(defun make-titlebar (frame toggle reset)
  "Return the title bar of the window of FRAME: the logo of yogi, which
is over the rail, the menu bar, the buttons to move about
of the active pane, the minibuffer of the active pane, in the middle of
the window, the buttons to preview, to split and to switch between list
and grid, the settings menu, which RESET is for, and the buttons to close
the window. It is made of a center box, which keeps the minibuffer in the
middle of the window whatever is at its sides, not a header bar."
  (let ((handle (make-window-handle))
        (box (make-center-box))
        (start (make-box :orientation +orientation-horizontal+ :spacing 0))
        (end (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (setf (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (widget-margin-start box) 6
          (widget-margin-end box) 4
          (window-handle-child handle) box)
    (widget-add-css-class box "yogi-titlebar")
    (widget-add-css-class handle "yogi-header")
    (let ((logo (make-logo)))
      (when logo
        (box-append start logo)))
    (box-append start (make-menu-bar frame))
    (box-append start (frame-nav frame))
    (let ((preview (make-preview-button frame)))
      (setf (widget-margin-start preview) 10)
      (box-append end preview))
    (when (contexts-of frame)
      (box-append end (make-switcher-button
                       "yogi-context-symbolic" "Switch Context"
                       (lambda () (context-switcher-items frame)))))
    (box-append end (make-split-button frame))
    (box-append end (make-view-button frame))
    (box-append end (make-settings-button
                     (lambda () (settings-items frame toggle reset))))
    (box-append end (make-window-controls :side +pack-type-end+))
    (setf (center-box-start-widget box) start
          (center-box-center-widget box) (frame-header frame)
          (center-box-end-widget box) end)
    handle))

(defun make-section-row (icon title hint function menu)
  "Return a row of the panel of the controls: a flat button with the
icon named ICON, TITLE, and HINT, which says how else to get there, in a
lighter colour. A click closes the popover MENU and calls FUNCTION."
  (let ((button (make-button))
        (box (make-box :orientation +orientation-horizontal+
                       :spacing 12))
        (name (make-label :str title))
        (keys (make-label :str hint)))
    (setf (label-xalign name) 0.0
          (widget-hexpand-p name) t
          (widget-margin-start box) 4
          (widget-margin-end box) 4
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2)
    (widget-add-css-class keys "dim-label")
    (widget-add-css-class button "flat")
    (box-append box (make-image :icon-name icon))
    (box-append box name)
    (box-append box keys)
    (setf (button-child button) box)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (popover-popdown menu)
               (funcall function)))
    button))

(defun make-controls-menu (view button actions)
  "Return the panel that BUTTON opens, as the icon of a site opens one in
a browser: a row of the buttons ACTIONS, as the one that bookmarks, then a
row for each thing the minibuffer can list. Favorites and History list
their places under the minibuffer, and Commands starts the palette. The
panel belongs to BUTTON, of VIEW."
  (let ((popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 2)))
    (when actions
      (let ((strip (make-box :orientation +orientation-horizontal+
                             :spacing 6)))
        (widget-add-css-class strip "controls-actions")
        (dolist (action actions)
          (widget-add-css-class action "controls-action")
          (box-append strip action))
        (box-append box strip)
        (box-append box (make-separator :orientation
                                        +orientation-horizontal+))))
    (flet ((row (icon title hint command)
             (box-append box
                         (make-section-row
                          icon title hint
                          (lambda ()
                            (if (eq command :command-palette)
                                (start-typing view ">")
                                (run-command command view)))
                          popover))))
      (row "starred-symbolic" "Favorites" "" :show-favorites)
      (row "yogi-history-symbolic" "History" "Tab" :show-history)
      (row "yogi-search-symbolic" "Commands" "M-x" :command-palette))
    (box-append box (make-separator :orientation
                                    +orientation-horizontal+))
    (box-append box (make-icon-size-controls))
    (setf (widget-margin-start box) 4
          (widget-margin-end box) 4
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (popover-child popover) box
          (popover-has-arrow-p popover) nil
          (widget-parent popover) button)
    (widget-add-css-class popover "controls-panel")
    popover))

(defun make-controls-button (view &optional actions)
  "Return the button at the start of the minibuffer of VIEW, which opens
a panel with the buttons ACTIONS on top, to choose what to list under the
bar: the favorites, the history of its browser, or the commands. The list
is made again each time it is shown, with the current place chosen in the
history, and a click on a place goes there. Tab or Control+L, in the bar,
show the history at once."
  (let* ((button (make-button :icon-name "yogi-controls-symbolic"))
         (menu nil)
         (popover (make-popover))
         (list-box (make-list-box))
         (scroller (make-scrolled-window))
         (mlist (make-minibuffer-list :view view :button button
                                      :popover popover :scroller scroller
                                      :list-box list-box)))
    (widget-add-css-class list-box "history-list")
    (widget-add-css-class popover "history-panel")
    (widget-add-css-class button "flat")
    (widget-add-css-class button "controls-button")
    (setf (widget-tooltip-text button)
          "Favorites, history and commands"
          (list-box-selection-mode list-box) +selection-mode-single+
          (scrolled-window-min-content-height scroller) 200
          (scrolled-window-max-content-height scroller) 360
          (scrolled-window-propagate-natural-height-p scroller) t
          (scrolled-window-child scroller) list-box
          (popover-child popover) scroller
          (popover-has-arrow-p popover) nil
          (widget-parent popover) (pane-view-pill view)
          (pane-view-minibuffer-list view) mlist
          menu (make-controls-menu view button actions))
    (setf (gir:property popover "autohide") nil)
    (connect popover "closed"
             (lambda (popover)
               (declare (ignore popover))
               (setf (mlist-section mlist) :history)
               (widget-remove-css-class button "controls-active")))
    (connect menu "show"
             (lambda (menu)
               (declare (ignore menu))
               (widget-add-css-class button "controls-active")))
    (connect menu "closed"
             (lambda (menu)
               (declare (ignore menu))
               (unless (mlist-open-p mlist)
                 (widget-remove-css-class button "controls-active"))))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when (< (list-box-row-index row)
                        (length (mlist-places mlist)))
                 (go-to-row mlist (list-box-row-index row)))))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (if (mlist-open-p mlist)
                   (close-minibuffer-list mlist)
                   (popover-popup menu))))
    (connect (pane-view-minibuffer-entry view) "changed"
             (lambda (entry)
               (declare (ignore entry))
               (cond ((setting-minibuffer-p)
                      nil)
                     ((mlist-open-p mlist)
                      (refresh-minibuffer-list mlist))
                     ((or (commands-text-p (mlist-text mlist))
                          (and (provider-for-text (mlist-text mlist))
                               (not (minibuffer-task-p view))))
                      (open-minibuffer-list mlist)))))
    button))
