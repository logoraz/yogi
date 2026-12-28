(defpackage :yogi/ui/gtk/window
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+pack-type-end+
                #:+orientation-vertical+
                #:+propagation-phase-capture+
                #:box-append
                #:connect
                #:event-controller-propagation-phase
                #:make-gesture-click
                #:label-text
                #:label-xalign
                #:make-application-window
                #:make-center-box
                #:center-box-start-widget
                #:center-box-center-widget
                #:center-box-end-widget
                #:make-box
                #:make-window-controls
                #:make-window-handle
                #:make-button
                #:make-label
                #:make-paned
                #:make-scrolled-window
                #:make-stack
                #:paned-end-child
                #:paned-position
                #:paned-resize-start-child-p
                #:paned-shrink-start-child-p
                #:paned-start-child
                #:scrolled-window-child
                #:stack-add-named
                #:stack-visible-child-name
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-remove-css-class
                #:window-handle-child
                #:widget-hexpand-p
                #:widget-visible-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-sensitive-p
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:window-child
                #:window-default-size
                #:window-title
                #:window-titlebar)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-show-hidden-p
                #:can-go-back-p
                #:can-go-forward-p
                #:can-go-up-p
                #:go-back
                #:go-forward
                #:go-up
                #:refresh
                #:toggle-hidden)
  (:import-from :yogi/core/process
                #:doas-active-p)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/landing
                #:enter-rail-view
                #:show-rail-page)
  (:import-from :yogi/workbench/preview
                #:preview-items
                #:preview-state)
  (:import-from :yogi/workbench/menu
                #:rail-settings-items
                #:rail-user-items
                #:settings-items)
  (:import-from :yogi/core/custom
                #:reset-settings
                #:setting)
  (:import-from :yogi/workbench/window
                #:act
                #:focus-entries
                #:focus-zone
                #:frame-active
                #:frame-echelon
                #:frame-reset
                #:frame-toggle
                #:show-home
                #:frame-views
                #:pane-active-p
                #:pane-baskets
                #:pane-buffer
                #:pane-directory
                #:pane-mode
                #:refresh-echelon
                #:say
                #:set-zone
                #:show-browser
                #:show-status
                #:toggle-hidden-listing
                #:toggle-split
                #:toggle-view-mode)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-back-button
                #:browser-view-bar
                #:browser-view-nav
                #:browser-view-entry-stack
                #:browser-view-forward-button
                #:browser-view-grid-view
                #:browser-view-list-view
                #:browser-view-pane
                #:browser-view-pill
                #:browser-view-status-label
                #:browser-view-up-button
                #:make-browser-view)
  (:import-from :yogi/ui/gtk/dock
                #:apply-dock-settings
                #:wrap-dock)
  (:import-from :yogi/ui/gtk/basket
                #:connect-shelf-keys
                #:focus-page
                #:make-bookmark-button
                #:make-context-button
                #:make-logo
                #:make-rail
                #:make-sidebar
                #:reset-sections
                #:show-baskets)
  (:import-from :yogi/workbench/dired
                #:toggle-doas)
  (:import-from :yogi/ui/gtk/dired
                #:connect-dired-keys
                #:make-create-row
                #:make-entry-grid
                #:make-entry-list
                #:set-view-mode
                #:show-entries)
  (:import-from :yogi/ui/gtk/find
                #:connect-find-keys
                #:make-find-panel)
  (:import-from :yogi/ui/gtk/echelon
                #:connect-minibuffer-keys
                #:make-echelon
                #:make-minibuffer)
  (:import-from :yogi/ui/gtk/frame
                #:connect-frame-keys
                #:frame-holder
                #:frame-focusers
                #:frame-shelf
                #:frame-header
                #:frame-nav
                #:make-frame
                #:reset-split
                #:start-frame)
  (:import-from :yogi/ui/gtk/faces
                #:install-icons
                #:install-style)
  (:import-from :yogi/ui/gtk/history-view
                #:connect-history-keys
                #:make-controls-button)
  (:import-from :yogi/workbench/location
                #:start-typing)
  (:import-from :yogi/ui/gtk/location
                #:connect-keys
                #:connect-pane-keys
                #:make-location-bar
                #:show-crumbs)
  (:import-from :yogi/core/buffer
                #:notify-buffers
                #:register-buffer)
  (:import-from :yogi/ui/gtk/buffer)
  (:import-from :yogi/ui/gtk/editor
                #:connect-editor-keys)
  (:import-from :yogi/ui/gtk/viewer
                #:connect-viewer-keys)
  (:import-from :yogi/ui/gtk/basket)
  (:import-from :yogi/ui/gtk/search-panel)
  (:import-from :yogi/core/rail
                #:make-rail-entries)
  (:import-from :yogi/ui/gtk/menu
                #:make-items-button
                #:make-menu-bar
                #:make-settings-button
                #:make-switcher-button)
  (:import-from :yogi/workbench/basket
                #:context-switcher-items
                #:contexts-of)
  (:import-from :yogi/core/basket
                #:watch-basket)
  (:export #:make-browser-window)
  (:documentation "The file manager window: a bar to move about with, the
entries of a directory in a list and a line to say what happened, once
or, split in two, twice.

What is shown comes from a YOGI/CORE/DIRED:BROWSER, and every click
goes through it. Nothing here keeps a copy of a place, a history or a
setting."))

(in-package :yogi/ui/gtk/window)


;;; Code:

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

(defmethod show-status ((view browser-view))
  (setf (label-text (browser-view-status-label view)) "")
  (refresh-echelon view))

(defmethod show-browser ((view browser-view))
  (let ((browser (pane-directory view)))
    (notify-buffers)
    (show-entries view)
    (show-status view)
    (setf (widget-sensitive-p (browser-view-back-button view))
          (can-go-back-p browser)
          (widget-sensitive-p (browser-view-forward-button view))
          (can-go-forward-p browser)
          (widget-sensitive-p (browser-view-up-button view))
          (can-go-up-p browser))
    (show-crumbs view)
    (when (pane-active-p view)
      (show-baskets view))))

(defun make-main-area (view)
  "Return the pane of VIEW: the entries, as a list or as a grid, and under
them the minibuffer."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (stack (make-stack))
        (status (browser-view-status-label view)))
    ;; The pages of the buffers that the pane has shown are in this stack
    ;; as well, and a stack is as wide as its widest page unless it is
    ;; told that only the one that is shown counts.
    (setf (gir:property stack "hhomogeneous") nil
          (gir:property stack "vhomogeneous") nil)
    (flet ((scrolled (child)
             (let ((scroller (make-scrolled-window)))
               (setf (widget-vexpand-p scroller) t
                     (scrolled-window-child scroller) child)
               scroller)))
      (stack-add-named stack (scrolled (browser-view-list-view view))
                       "list")
      (stack-add-named stack (scrolled (browser-view-grid-view view))
                       "grid"))
    (setf (label-xalign status) 0.0
          (widget-margin-start status) 12
          (widget-margin-end status) 12
          (widget-margin-top status) 6
          (widget-margin-bottom status) 6
          (widget-hexpand-p box) t
          (widget-vexpand-p stack) t
          (stack-visible-child-name stack)
          (string-downcase (symbol-name (pane-mode view)))
          (browser-view-entry-stack view) stack)
    (widget-add-css-class status "dim-label")
    (widget-add-css-class box "pane")
    (box-append box (make-create-row view))
    (box-append box stack)
    (box-append box (make-find-panel view))
    (box-append box (make-minibuffer view))
    box))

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

(defun make-bar (view)
  "Return what goes in the middle of the header while VIEW is the active
pane: the address bar, a pill of the width that the setting
:ADDRESS-BAR-WIDTH says, with the location in it and, at its end, the
button of the controls, whose panel has the star that bookmarks the place."
  (let ((pill (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (setf (widget-valign pill) +align-center+
          (widget-margin-top pill) 2
          (widget-margin-bottom pill) 2
          (browser-view-pill view) pill)
    (gir:invoke (pill 'set-size-request) (setting :address-bar-width) -1)
    (widget-add-css-class pill "location-pill")
    (connect-zone-click pill (lambda () (focus-zone view :bar)))
    (box-append pill (make-location-bar view))
    (box-append pill (make-controls-button
                      view (list (make-bookmark-button view)
                                (make-context-button view))))
    pill))

(defun make-nav (view)
  "Return the buttons to move about that go after the menus while VIEW is
the active pane: back and forward, up, and reload."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class box "nav-buttons")
    (box-append box (browser-view-back-button view))
    (box-append box (browser-view-forward-button view))
    (box-append box (browser-view-up-button view))
    (box-append box (make-tool-button view "view-refresh-symbolic"
                                      "Reload" #'refresh))
    box))

(defun make-pane-view (browser baskets mode)
  "Return a view of BROWSER, with its widgets made: the bar for the
header and the pane for the window. BASKETS are what the sidebar lists,
and MODE, :LIST or :GRID, how the entries are shown to begin with."
  (let ((view (make-browser-view :directory browser :buffer browser
                                 :baskets baskets :mode mode)))
    (setf (browser-view-back-button view)
          (make-tool-button view "yogi-arrow-left-symbolic" "Back" #'go-back)
          (browser-view-forward-button view)
          (make-tool-button view "yogi-arrow-right-symbolic" "Forward"
                            #'go-forward)
          (browser-view-up-button view)
          (make-tool-button view "yogi-arrow-up-symbolic" "Up" #'go-up)
          (browser-view-list-view view) (make-entry-list view)
          (browser-view-grid-view view) (make-entry-grid view)
          (browser-view-status-label view) (make-label :str ""))
    (setf (browser-view-bar view) (make-bar view)
          (browser-view-nav view) (make-nav view)
          (browser-view-pane view) (make-main-area view))
    (register-buffer browser)
    view))

(defun apply-sidebar-settings (sidebar paned)
  "Show or hide SIDEBAR, the start of PANED, and give it the width, as
the settings say."
  (setf (paned-position paned) (setting :sidebar-width)
        (widget-visible-p sidebar) (setting :sidebar-visible)))

(defun make-body (frame baskets)
  "Return what goes in the window under the header: the rail and the
sidebar beside the panes of FRAME, or the panes alone when there are no
BASKETS. The sidebar, the stack of its views, is the second value, and
the paned that holds it and the panes the third, or NIL for both. The
sidebar is as the settings say, and the width the user gives it with the
mouse is put in them."
  (let ((holder (wrap-dock frame (frame-holder frame))))
    (if baskets
        (let* ((paned (make-paned :orientation +orientation-horizontal+))
               (body (make-box :orientation +orientation-horizontal+
                               :spacing 0))
               (entries (make-rail-entries
                         baskets
                         :directory-function
                         (lambda ()
                           (directory-location
                            (pane-directory
                             (frame-active frame))))))
               (sidebar (make-sidebar
                         frame entries
                         (lambda (name)
                           (show-rail-page frame name)))))
          (widget-add-css-class sidebar "shelf")
          (setf (frame-shelf frame) sidebar)
          (connect-zone-click sidebar (lambda () (set-zone frame :shelf)))
          (setf (paned-start-child paned) sidebar
                (paned-end-child paned) holder
                (paned-shrink-start-child-p paned) nil
                (paned-resize-start-child-p paned) nil
                (widget-hexpand-p paned) t)
          (apply-sidebar-settings sidebar paned)
          (connect paned "notify::position"
                   (lambda (paned pspec)
                     (declare (ignore pspec))
                     (let ((width (paned-position paned)))
                       (when (and (widget-visible-p sidebar)
                                  (typep width '(integer 100 1000)))
                         (setf (setting :sidebar-width) width)))))
          (box-append body
                      (make-rail sidebar entries
                                 (lambda ()
                                   (funcall (frame-toggle frame)))
                                 (lambda () (widget-visible-p sidebar))
                                 (lambda () (rail-user-items frame))
                                 (lambda () (rail-settings-items frame))
                                 (lambda (name)
                                   (enter-rail-view frame name))
                                 (lambda (name)
                                   (rail-page-wanted-p frame name))))
          (box-append body paned)
          (values body sidebar paned))
        (values holder nil nil))))

(defun rail-page-wanted-p (frame name)
  "Bring back the directory of the active pane of FRAME, when the view NAME
is Dired and the pane shows something else, a file, say, and return true.
Otherwise return NIL: the button of the view that is shown hides the
sidebar when there is nothing to bring back."
  (let ((view (frame-active frame)))
    (when (and (string= name "places")
               (not (eq (pane-buffer view) (pane-directory view))))
      (show-home view)
      (focus-entries view)
      t)))

(defun toggle-sidebar (frame sidebar paned)
  "Show SIDEBAR, the start of PANED, if it is hidden, and hide it if it
is shown, and remember which in the settings. Give the focus to the
entries of the active pane of FRAME."
  (setf (setting :sidebar-visible) (not (widget-visible-p sidebar)))
  (apply-sidebar-settings sidebar paned)
  (focus-entries (frame-active frame)))

(defun reset-layout (frame sidebar paned)
  "Put everything that is kept about how the window was left back to its
default, and show the window so: the sidebar, if there is one, and how
each pane shows its entries."
  (reset-settings :state)
  (when sidebar
    (apply-sidebar-settings sidebar paned))
  (apply-dock-settings frame)
  (reset-sections frame)
  (reset-split frame)
  (loop :for view :in (frame-views frame)
        :for name :in '(:left-view-mode :right-view-mode)
        :do (set-view-mode view (setting name)))
  (focus-entries (frame-active frame))
  (say frame "Layout reset"))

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
preview. It is brought up to date by the echelon of FRAME, which is told
whenever the pane shows something else."
  (let ((button (make-items-button
                 "view-reveal-symbolic"
                 "Edit, preview or print to PDF (C-c C-p)"
                 (lambda () (preview-items frame))))
        (say (frame-echelon frame)))
    (update-preview-button button frame)
    (setf (frame-echelon frame)
          (lambda ()
            (when say
              (funcall say))
            (update-preview-button button frame)))
    button))

(define-command :toggle-sidebar (frame)
  "Show the sidebar, or hide it, if the window has one."
  (let ((toggle (frame-toggle frame)))
    (if toggle
        (funcall toggle)
        :pass)))

(bind-key :window "F9" :toggle-sidebar)

(define-command :focus-sidebar (frame)
  "Give the focus to the sidebar, showing it first if it is hidden, on
the view that is shown in it."
  (let ((shelf (frame-shelf frame)))
    (cond ((null shelf) (say frame "There is no sidebar"))
          (t
           (unless (widget-visible-p shelf)
             (funcall (frame-toggle frame)))
           (unless (focus-page frame (stack-visible-child-name shelf))
             (say frame "Nothing to focus here"))))))

(bind-key :frame "C-x b" :focus-sidebar)

(define-command :command-palette (frame)
  "Type a command in the address bar of the active pane, as in M-x: the
commands that what is typed fuzzy matches are listed under it, and Enter
runs the chosen one."
  (start-typing (frame-active frame) ">"))

(bind-key :window "M-x" :command-palette)

(defun make-titlebar (frame toggle reset)
  "Return the title bar of the window of FRAME: the logo of yogi, which
is over the rail, the menu bar, the buttons to move about
of the active pane, the address bar of the active pane, in the middle of
the window, the buttons to preview, to split and to switch between list
and grid, the settings menu, which RESET is for, and the buttons to close
the window. It is made of a center box, which keeps the address bar in the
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

(defun make-shell (body echelon)
  "Return what fills the window: BODY, which takes the room there is,
above ECHELON, the echelon."
  (let ((shell (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-vexpand-p body) t)
    (box-append shell body)
    (box-append shell echelon)
    shell))

(defun make-browser-window (app browser &key baskets)
  "Return a new window on the application APP that shows BROWSER and
follows it as the user moves about. BASKETS are what the sidebar lists;
with none there is no sidebar. The caller presents the window. Return the
frame of its panes as a second value, which tells what to keep of the
history."
  (install-icons)
  (let* ((window (make-application-window :application app))
         (frame (make-frame (lambda (browser mode)
                              (make-pane-view browser baskets mode))))
         (view (start-frame frame browser))
         (source (lambda () (frame-active frame))))
    (multiple-value-bind (body sidebar paned) (make-body frame baskets)
      (let ((toggle (and sidebar
                         (lambda () (toggle-sidebar frame sidebar paned))))
            (reset (and sidebar
                        (lambda () (reset-layout frame sidebar paned)))))
        (setf (frame-reset frame)
              (lambda () (reset-layout frame sidebar paned)))
        (setf (frame-toggle frame) toggle)
        (connect-keys window
                      (lambda (keyval state)
                        (run-key :window keyval state frame))
                      :owned nil)
        (multiple-value-bind (echelon say) (make-echelon source)
          (setf (frame-echelon frame) say
                (window-child window) (make-shell body echelon)
                (window-titlebar window) (make-titlebar frame toggle
                                                        reset)))))
    (setf (window-title window) "Yogi"
          (window-default-size window) '(960 640))
    ;; The key controllers of a window see a key last one first, and the
    ;; panes have to see it before the keys of dired do, as Control+X
    ;; takes the key after it.
    (connect-minibuffer-keys source window)
    (connect-pane-keys source window)
    (connect-dired-keys source window)
    (connect-frame-keys frame window)
    (connect-history-keys source window)
    (connect-editor-keys source window)
    (connect-viewer-keys source window)
    (connect-shelf-keys source window)
    (connect-find-keys source window)
    (install-style)
    (show-browser view)
    (focus-entries view)
    (values window frame)))
