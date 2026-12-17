(defpackage :yogi/view/gtk/window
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
                #:browser-show-hidden-p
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
  (:import-from :yogi/core/custom
                #:define-setting
                #:reset-settings
                #:setting)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:toggle-hidden-listing
                #:browser-view
                #:browser-view-active-p
                #:browser-view-back-button
                #:browser-view-baskets
                #:browser-view-browser
                #:browser-view-buffer
                #:browser-view-bar
                #:browser-view-home
                #:browser-view-entry-stack
                #:browser-view-forward-button
                #:browser-view-grid-view
                #:browser-view-list-view
                #:browser-view-mode
                #:browser-view-pane
                #:browser-view-pill
                #:focus-zone
                #:browser-view-status-label
                #:browser-view-up-button
                #:focus-entries
                #:make-browser-view
                #:refresh-echo
                #:show-browser
                #:show-status)
  (:import-from :yogi/view/gtk/basket-view
                #:make-basket-sidebar
                #:connect-basket-keys
                #:focus-baskets
                #:show-baskets)
  (:import-from :yogi/view/gtk/dired
                #:connect-dired-keys
                #:toggle-doas)
  (:import-from :yogi/view/gtk/echo
                #:make-echo-area)
  (:import-from :yogi/view/gtk/frame
                #:connect-frame-keys
                #:frame-active
                #:frame-echo
                #:frame-reset
                #:frame-toggle
                #:frame-views
                #:frame-holder
                #:frame-focusers
                #:frame-shelf
                #:set-zone
                #:frame-header
                #:make-frame
                #:say
                #:start-frame
                #:toggle-split)
  (:import-from :yogi/view/gtk/icons
                #:install-icons)
  (:import-from :yogi/view/gtk/history-view
                #:connect-history-keys
                #:make-controls-button)
  (:import-from :yogi/view/gtk/listing
                #:make-entry-grid
                #:make-entry-list
                #:show-entries
                #:set-view-mode
                #:toggle-view-mode)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:connect-pane-keys
                #:make-location-bar
                #:show-crumbs
                #:start-typing)
  (:import-from :yogi/view/gtk/minibuffer
                #:connect-minibuffer-keys
                #:make-minibuffer)
  (:import-from :yogi/core/buffer
                #:make-directory-buffer
                #:notify-buffers
                #:register-buffer)
  (:import-from :yogi/view/gtk/buffer-view
                #:buffer-group
                #:make-buffers-page
                #:show-group
                #:watch-status)
  (:import-from :yogi/view/gtk/editor
                #:connect-editor-keys)
  (:import-from :yogi/view/gtk/shelf-view
                #:connect-shelf-keys)
  (:import-from :yogi/view/gtk/project-view
                #:make-project-page)
  (:import-from :yogi/view/gtk/search-panel
                #:make-search-panel)
  (:import-from :yogi/view/gtk/rail
                #:make-logo
                #:make-rail
                #:make-sidebar-stack)
  (:import-from :yogi/view/gtk/settings-menu
                #:make-settings-button)
  (:import-from :yogi/view/gtk/style
                #:install-style)
  (:export #:make-browser-window)
  (:documentation "The file manager window: a bar to move about with, the
entries of a directory in a list and a line to say what happened, once
or, split in two, twice.

What is shown comes from a YOGI/CORE/DIRED:BROWSER, and every click
goes through it. Nothing here keeps a copy of a place, a history or a
setting."))

(in-package :yogi/view/gtk/window)


;;; Code:

(define-setting :sidebar-visible t
  :type 'boolean
  :documentation "True when the sidebar is shown.")

(define-setting :sidebar-width 220
  :type '(integer 100 1000)
  :documentation "The width, in pixels, of the sidebar when it is shown.")

(defun make-tool-button (view icon tooltip function)
  "Return a button with the icon named ICON and a TOOLTIP that calls
FUNCTION on the browser of VIEW when it is clicked, then shows the
result."
  (let ((button (make-button :icon-name icon))
        (browser (browser-view-browser view)))
    (setf (widget-tooltip-text button) tooltip)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act view (lambda () (funcall function browser)))))
    button))

(defmethod show-status ((view browser-view))
  (setf (label-text (browser-view-status-label view)) "")
  (refresh-echo view))

(defmethod show-browser ((view browser-view))
  (let ((browser (browser-view-browser view)))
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
    (when (browser-view-active-p view)
      (show-baskets view))))

(defun make-main-area (view)
  "Return the pane of VIEW: the entries, as a list or as a grid, and under
them the minibuffer."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (stack (make-stack))
        (status (browser-view-status-label view)))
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
          (string-downcase (symbol-name (browser-view-mode view)))
          (browser-view-entry-stack view) stack)
    (widget-add-css-class status "dim-label")
    (widget-add-css-class box "pane")
    (box-append box stack)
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
  "Return what goes in the header while VIEW is the active pane: the
buttons to move about, and the address bar, a pill with the location in
it and, at its end, the button of the controls."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 0))
        (pill (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (setf (widget-hexpand-p box) t
          (widget-hexpand-p pill) t
          (widget-valign pill) +align-center+
          (browser-view-pill view) pill)
    (widget-add-css-class pill "location-pill")
    (connect-zone-click pill (lambda () (focus-zone view :bar)))
    (box-append box (browser-view-back-button view))
    (box-append box (browser-view-forward-button view))
    (box-append box (browser-view-up-button view))
    (box-append box (make-tool-button view "view-refresh-symbolic"
                                      "Reload" #'refresh))
    (box-append pill (make-location-bar view))
    (box-append pill (make-controls-button view))
    (box-append box pill)
    box))

(defun make-pane-view (browser baskets mode)
  "Return a view of BROWSER, with its widgets made: the bar for the
header and the pane for the window. BASKETS are what the sidebar lists,
and MODE, :LIST or :GRID, how the entries are shown to begin with."
  (let ((view (make-browser-view :browser browser :baskets baskets
                                 :mode mode)))
    (setf (browser-view-back-button view)
          (make-tool-button view "go-previous-symbolic" "Back" #'go-back)
          (browser-view-forward-button view)
          (make-tool-button view "go-next-symbolic" "Forward" #'go-forward)
          (browser-view-up-button view)
          (make-tool-button view "go-up-symbolic" "Up" #'go-up)
          (browser-view-list-view view) (make-entry-list view)
          (browser-view-grid-view view) (make-entry-grid view)
          (browser-view-status-label view) (make-label :str ""))
    (setf (browser-view-bar view) (make-bar view)
          (browser-view-pane view) (make-main-area view)
          (browser-view-home view)
          (register-buffer (make-directory-buffer "dired" browser)))
    (watch-status view)
    view))

(defun apply-sidebar-settings (sidebar paned)
  "Show or hide SIDEBAR, the start of PANED, and give it the width, as
the settings say."
  (setf (paned-position paned) (setting :sidebar-width)
        (widget-visible-p sidebar) (setting :sidebar-visible)))

(defun rail-user-items (frame)
  "Return the items of the menu of the user button of the rail: the user
the window runs as, and doas, which turns the file operations of dired
into ones done as root, and back. FRAME says so."
  (let ((user (or (uiop:getenv "USER") "user")))
    (list (cons (format nil "~A (current)" user)
                (lambda () (say frame (format nil "Running as ~A" user))))
          (cons (if (doas-active-p) "Stop doas" "doas")
                (lambda ()
                  (let ((view (frame-active frame)))
                    (toggle-doas view)))))))

(defun rail-settings-items (frame)
  "Return the items of the menu of the settings button of the rail, which
has an item for the window of FRAME that reloads the config, one that
puts the layout of the window back to the default, all of it, and one
that says what yogi is and runs on."
  (list (cons "Reload config"
              (lambda () (run-command :reload-config frame)))
        (cons "Reset layout"
              (lambda ()
                (when (frame-reset frame)
                  (funcall (frame-reset frame)))))
        (cons nil nil)
        (cons "About Yogi"
              (lambda () (run-command :show-about frame)))))

(defun make-body (frame baskets)
  "Return what goes in the window under the header: the rail and the
sidebar beside the panes of FRAME, or the panes alone when there are no
BASKETS. The sidebar, the stack of its views, is the second value, and
the paned that holds it and the panes the third, or NIL for both. The
sidebar is as the settings say, and the width the user gives it with the
mouse is put in them."
  (let ((holder (frame-holder frame)))
    (if baskets
        (let* ((paned (make-paned :orientation +orientation-horizontal+))
               (body (make-box :orientation +orientation-horizontal+
                               :spacing 0))
               (sidebar (make-sidebar-stack
                         (make-basket-sidebar
                          (lambda () (frame-active frame)))
                         (make-buffers-page frame)
                         (make-project-page frame)
                         (make-search-panel frame))))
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
                      (make-rail sidebar
                                 (lambda ()
                                   (funcall (frame-toggle frame)))
                                 (lambda () (widget-visible-p sidebar))
                                 (lambda () (rail-user-items frame))
                                 (lambda () (rail-settings-items frame))
                                 (lambda (name)
                                   (show-group frame name))))
          (box-append body paned)
          (values body sidebar paned))
        (values holder nil nil))))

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
  (loop :for view :in (frame-views frame)
        :for name :in '(:left-view-mode :right-view-mode)
        :do (set-view-mode view (setting name)))
  (focus-entries (frame-active frame))
  (say frame "Layout reset"))

(defun make-sidebar-button (toggle)
  "Return a button that calls TOGGLE, a function with no arguments, to
show or hide the sidebar."
  (let ((button (make-button :icon-name "sidebar-show-symbolic")))
    (setf (widget-tooltip-text button) "Show or hide the sidebar (F9)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall toggle)))
    button))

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

(defun settings-items (frame toggle reset)
  "Return the items of the settings menu of FRAME, in the form of the
context menu. TOGGLE and RESET are the functions that show or hide the
sidebar and that put the layout back to its default, or NIL when the
window has no sidebar."
  (let* ((view (frame-active frame))
         (browser (browser-view-browser view)))
    (append
     (list (cons (if (eq (browser-view-mode view) :grid)
                     "Show as list"
                     "Show as grid")
                 (lambda () (toggle-view-mode view)))
           (cons (if (browser-show-hidden-p browser)
                     "Hide hidden files"
                     "Show hidden files")
                 (lambda ()
                   (toggle-hidden-listing view))))
     (when toggle
       (list (cons (if (setting :sidebar-visible)
                       "Hide sidebar"
                       "Show sidebar")
                   toggle)
             (cons nil nil)
             (cons "Reset layout" reset))))))

(define-command :toggle-sidebar (frame)
  "Show the sidebar, or hide it, if the window has one."
  (let ((toggle (frame-toggle frame)))
    (if toggle
        (funcall toggle)
        :pass)))

(bind-key :window "F9" :toggle-sidebar)

(define-command :focus-sidebar (frame)
  "Give the focus to the sidebar, showing it first if it is hidden, on
the page of the group of the active pane: the places for a directory, the
tree for a text. When the Buffers page is the one shown, as when buffers
are being looked at, it stays."
  (let* ((view (frame-active frame))
         (shelf (frame-shelf frame))
         (page (and shelf
                    (if (string= (stack-visible-child-name shelf)
                                 "buffers")
                        "buffers"
                        (buffer-group (browser-view-buffer view)))))
         (focuser (cdr (assoc page (frame-focusers frame)
                              :test #'equal))))
    (cond ((null shelf) (say frame "There is no sidebar"))
          (t
           (unless (widget-visible-p shelf)
             (funcall (frame-toggle frame)))
           (setf (stack-visible-child-name shelf) page)
           (cond ((string= page "favorites")
                  (unless (focus-baskets view)
                    (say frame "The sidebar has no places")))
                 ((null focuser)
                  (say frame "This page has nothing to focus yet"))
                 ((not (funcall focuser))
                  (say frame "Nothing to focus here")))))))

(bind-key :frame "C-c o" :focus-sidebar)

(define-command :command-palette (frame)
  "Type a command in the address bar of the active pane, as in M-x: the
commands that what is typed fuzzy matches are listed under it, and Enter
runs the chosen one."
  (start-typing (frame-active frame) ">"))

(bind-key :window "M-x" :command-palette)

(defun make-titlebar (frame toggle reset)
  "Return the title bar of the window of FRAME: the logo of yogi, which
is over the rail, the button that calls TOGGLE to show or hide the
sidebar, if there is one, the bar of the active pane, which takes all
the room there is, the buttons to split and to switch between list and
grid, the settings menu, which RESET is for, and the buttons to close
the window. It is made of plain boxes, not a header bar, since that
keeps the bar of a pane from the left."
  (let ((handle (make-window-handle))
        (box (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (setf (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (widget-margin-start box) 6
          (widget-margin-end box) 4
          (window-handle-child handle) box)
    (widget-add-css-class box "yogi-titlebar")
    (widget-add-css-class handle "yogi-header")
    (let ((logo (make-logo)))
      (when logo
        (box-append box logo)))
    (when toggle
      (box-append box (make-sidebar-button toggle)))
    (box-append box (frame-header frame))
    (let ((split (make-split-button frame)))
      (setf (widget-margin-start split) 10)
      (box-append box split))
    (box-append box (make-view-button frame))
    (box-append box (make-settings-button
                     (lambda () (settings-items frame toggle reset))))
    (box-append box (make-window-controls :side +pack-type-end+))
    handle))

(defun make-shell (body echo)
  "Return what fills the window: BODY, which takes the room there is,
above ECHO, the echo area."
  (let ((shell (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-vexpand-p body) t)
    (box-append shell body)
    (box-append shell echo)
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
                        (run-key :window keyval state frame)))
        (multiple-value-bind (echo say) (make-echo-area source)
          (setf (frame-echo frame) say
                (window-child window) (make-shell body echo)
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
    (connect-basket-keys source window)
    (connect-editor-keys source window)
    (connect-shelf-keys source window)
    (install-style)
    (show-browser view)
    (focus-entries view)
    (values window frame)))
