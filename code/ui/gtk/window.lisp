(defpackage :yogi/ui/gtk/window
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:label-text
                #:label-xalign
                #:make-application-window
                #:make-box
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
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-visible-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-sensitive-p
                #:widget-vexpand-p
                #:window-child
                #:window-default-size
                #:window-title
                #:window-titlebar)
  (:import-from :yogi/core/dired
                #:directory-location
                #:can-go-back-p
                #:can-go-forward-p
                #:can-go-up-p
                #:go-back
                #:go-forward
                #:go-up)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/workbench/landing
                #:enter-rail-view
                #:show-rail-page)
  (:import-from :yogi/workbench/menu
                #:rail-settings-items
                #:rail-user-items)
  (:import-from :yogi/core/custom
                #:reset-settings
                #:setting)
  (:import-from :yogi/workbench/pane
                #:focus-entries
                #:show-home
                #:pane-active-p
                #:pane-buffer
                #:pane-directory
                #:pane-mode
                #:refresh-status-line
                #:show-browser
                #:show-status)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-back-button
                #:pane-view-bar
                #:pane-view-nav
                #:pane-view-entry-stack
                #:pane-view-forward-button
                #:pane-view-grid-view
                #:pane-view-list-view
                #:pane-view-pane
                #:pane-view-status-label
                #:pane-view-up-button
                #:make-pane-view)
  (:import-from :yogi/ui/gtk/dock
                #:apply-dock-settings
                #:wrap-dock)
  (:import-from :yogi/ui/gtk/basket
                #:make-sidebar
                #:show-baskets)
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
  (:import-from :yogi/ui/gtk/status-line
                #:make-status-line)
  (:import-from :yogi/ui/gtk/frame
                #:connect-frame-keys
                #:frame-holder
                #:frame-sidebar
                #:make-frame
                #:reset-split
                #:start-frame)
  (:import-from :yogi/ui/gtk/faces
                #:install-icons
                #:install-style)
  (:import-from :yogi/ui/gtk/minibuffer-list
                #:connect-minibuffer-list-keys)
  (:import-from :yogi/ui/gtk/minibuffer
                #:connect-pane-keys
                #:show-crumbs)
  (:import-from :yogi/core/buffer
                #:notify-buffers
                #:register-buffer)
  (:import-from :yogi/ui/gtk/editor
                #:connect-editor-keys)
  (:import-from :yogi/ui/gtk/viewer
                #:connect-viewer-keys)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/ui/gtk/prompt
                #:connect-prompt-keys
                #:make-prompt-bar)
  (:import-from :yogi/workbench/frame
                #:say
                #:set-zone
                #:frame-active
                #:frame-status-line
                #:frame-reset
                #:frame-toggle
                #:frame-views)
  (:import-from :yogi/ui/gtk/header
                #:make-header-minibuffer
                #:make-tool-button
                #:connect-zone-click
                #:make-nav
                #:make-titlebar)
  (:import-from :yogi/core/rail
                #:make-rail-entries)
  (:import-from :yogi/ui/gtk/basket-sections
                #:reset-sections)
  (:import-from :yogi/ui/gtk/basket-focus
                #:connect-sidebar-keys
                #:focus-page)
  (:import-from :yogi/ui/gtk/basket-rail
                #:make-rail)
  (:export #:make-browser-window)
  (:documentation "The window of yogi in GTK: its shell, the body with the
sidebar and the main area, and the panes of the active view."))

(in-package :yogi/ui/gtk/window)


;;; Code:

(defmethod show-status ((view pane-view))
  (setf (label-text (pane-view-status-label view)) "")
  (refresh-status-line view))

(defmethod show-browser ((view pane-view))
  (let ((browser (pane-directory view)))
    (notify-buffers)
    (show-entries view)
    (show-status view)
    (setf (widget-sensitive-p (pane-view-back-button view))
          (can-go-back-p browser)
          (widget-sensitive-p (pane-view-forward-button view))
          (can-go-forward-p browser)
          (widget-sensitive-p (pane-view-up-button view))
          (can-go-up-p browser))
    (show-crumbs view)
    (when (pane-active-p view)
      (show-baskets view))))

(defun make-main-area (view)
  "Return the pane of VIEW: the entries, as a list or as a grid, and under
them the minibuffer."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (stack (make-stack))
        (status (pane-view-status-label view)))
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
      (stack-add-named stack (scrolled (pane-view-list-view view))
                       "list")
      (stack-add-named stack (scrolled (pane-view-grid-view view))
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
          (pane-view-entry-stack view) stack)
    (widget-add-css-class status "dim-label")
    (widget-add-css-class box "pane")
    (box-append box (make-create-row view))
    (box-append box stack)
    (box-append box (make-find-panel view))
    (box-append box (make-prompt-bar view))
    box))

(defun build-pane-view (browser baskets mode)
  "Return a view of BROWSER, with its widgets made: the bar for the
header and the pane for the window. BASKETS are what the sidebar lists,
and MODE, :LIST or :GRID, how the entries are shown to begin with."
  (let ((view (make-pane-view :directory browser :buffer browser
                                 :baskets baskets :mode mode)))
    (setf (pane-view-back-button view)
          (make-tool-button view "yogi-arrow-left-symbolic" "Back" #'go-back)
          (pane-view-forward-button view)
          (make-tool-button view "yogi-arrow-right-symbolic" "Forward"
                            #'go-forward)
          (pane-view-up-button view)
          (make-tool-button view "yogi-arrow-up-symbolic" "Up" #'go-up)
          (pane-view-list-view view) (make-entry-list view)
          (pane-view-grid-view view) (make-entry-grid view)
          (pane-view-status-label view) (make-label :str ""))
    (setf (pane-view-bar view) (make-header-minibuffer view)
          (pane-view-nav view) (make-nav view)
          (pane-view-pane view) (make-main-area view))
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
          (widget-add-css-class sidebar "basket-sidebar")
          (setf (frame-sidebar frame) sidebar)
          (connect-zone-click sidebar (lambda () (set-zone frame :sidebar)))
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
  (let ((sidebar (frame-sidebar frame)))
    (cond ((null sidebar) (say frame "There is no sidebar"))
          (t
           (unless (widget-visible-p sidebar)
             (funcall (frame-toggle frame)))
           (unless (focus-page frame (stack-visible-child-name sidebar))
             (say frame "Nothing to focus here"))))))

(bind-key :frame-base "C-x b" :focus-sidebar)

(defun make-shell (body status-line)
  "Return what fills the window: BODY, which takes the room there is,
above STATUS-LINE, the status line."
  (let ((shell (make-box :orientation +orientation-vertical+ :spacing 0)))
    (setf (widget-vexpand-p body) t)
    (box-append shell body)
    (box-append shell status-line)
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
                              (build-pane-view browser baskets mode))))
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
        (multiple-value-bind (status-line say) (make-status-line source)
          (setf (frame-status-line frame) say
                (window-child window) (make-shell body status-line)
                (window-titlebar window) (make-titlebar frame toggle
                                                        reset)))))
    (setf (window-title window) "Yogi"
          (window-default-size window) '(960 640))
    ;; The key controllers of a window see a key last one first, and the
    ;; panes have to see it before the keys of dired do, as Control+X
    ;; takes the key after it.
    (connect-prompt-keys source window)
    (connect-pane-keys source window)
    (connect-dired-keys source window)
    (connect-frame-keys frame window)
    (connect-minibuffer-list-keys source window)
    (connect-editor-keys source window)
    (connect-viewer-keys source window)
    (connect-sidebar-keys source window)
    (connect-find-keys source window)
    (install-style)
    (show-browser view)
    (focus-entries view)
    (values window frame)))
