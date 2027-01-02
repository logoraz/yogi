(defpackage :yogi/ui/gtk/faces
  (:use :cl)
  (:import-from :gtk
                #:+style-provider-priority-application+
                #:css-provider-load-from-string
                #:icon-theme-get-for-display
                #:icon-theme-search-path
                #:make-css-provider
                #:style-context-add-provider-for-display)
  (:import-from :yogi/core/files
                #:cache-directory
                #:join-path)
  (:import-from :yogi/workbench/fonts
                #:*fonts-changed-functions*
                #:*system-font-function*
                #:font-css)
  (:import-from :yogi/workbench/startup
                #:*config-loaded-functions*)
  (:import-from :yogi/workbench/faces
                #:nord-color
                #:theme-color
                #:theme-css
                #:theme-error
                #:theme-roles
                #:write-icons)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:export #:install-icons
           #:css-text
           #:expand-roles
           #:window-translucent-p
           #:install-style
           #:apply-theme)
  (:documentation "The look of the window in GTK: its CSS and its icons.

Makes the icon theme of GTK look for the icons that
yogi draws, which are in YOGI/WORKBENCH/FACES, in a directory of the cache.

The style of the window, on top of the icon and color
theme the user has chosen for GTK."))

(in-package :yogi/ui/gtk/faces)


;;; Code:

(defun install-icons ()
  "Write the icons to the cache and make the icon theme of the display
look there, once however many windows open."
  (let ((directory (join-path (cache-directory) "icons"))
        (theme (icon-theme-get-for-display (gdk:display-default))))
    (write-icons directory)
    (let ((path (icon-theme-search-path theme)))
      (unless (member directory path :test #'string=)
        (setf (icon-theme-search-path theme)
              (append path (list directory)))))))


;;; Style

(define-setting :window-opacity 1
  :type '(real 0.1 1)
  :kind :config
  :documentation "How opaque the background of the window is, from 0.1
to 1. Below 1 the desktop shows through, if the compositor allows it; the
text and the icons stay as they are.")

(defun window-translucent-p ()
  "True when the background of the window is see-through, as the setting
:WINDOW-OPACITY says."
  (< (setting :window-opacity) 1))

(defun opacity-css ()
  "Return the CSS that makes the background of the window see-through, as
the setting :WINDOW-OPACITY says, or an empty text when it is 1. Only the
window paints a background, as every part on top of it is clear, so that
the layers do not add up to more than what was asked for."
  (let ((opacity (setting :window-opacity)))
    (if (not (window-translucent-p))
        ""
        (format nil "window.background {
  background-color: alpha(~A, ~,2F);
}
.view,
listview,
list,
scrolledwindow,
textview > border,
.pane,
.basket-sidebar {
  background-color: transparent;
}
textview.view,
textview.view > text,
textview.view > gutter {
  background-color: transparent;
}
textview.view.dock-text,
textview.view.dock-text > text {
  background-color: transparent;
}
" (theme-color :window-bg) (float opacity 1d0)))))

(defun expand-roles (text)
  "Return TEXT, CSS, with each ${ROLE}, a role of a color written as in
THEME-ROLES, but in lower case, replaced by the color the current theme
has for it. Signal a THEME-ERROR for a role that there is none of."
  (with-output-to-string (out)
    (loop :with start := 0
          :for open := (search "${" text :start2 start)
          :do (write-string text out :start start
                                     :end (or open (length text)))
          :while open
          :do (let* ((close (position #\} text :start open))
                     (role (and close
                                (find-symbol
                                 (string-upcase
                                  (subseq text (+ open 2) close))
                                 :keyword))))
                (unless (member role (theme-roles))
                  (theme-error "There is no role of a color ~A, which ~
                                are ~{~S~^, ~}."
                               (subseq text open (if close
                                                     (1+ close)
                                                     (length text)))
                               (theme-roles)))
                (write-string (theme-color role) out)
                (setf start (1+ close))))))

(defun area-css ()
  "Return the CSS that gives the rail, the basket and the dock the
backgrounds that the theme gives them, when it gives one that is not the
color of the window, which they have when it does not. The color is
see-through as the window is."
  (let ((window (theme-color :window-bg)))
    (with-output-to-string (out)
      (loop :for (selector role) :in '((".rail" :rail-bg)
                                       (".basket-sidebar" :basket-bg)
                                       (".dock" :dock-bg))
            :for color := (theme-color role)
            :unless (string= color window)
              :do (format out "~A {
  background-color: ~A;
}
" selector
                          (if (window-translucent-p)
                              (format nil "alpha(~A, ~,2F)" color
                                      (float (setting :window-opacity)
                                             1d0))
                              color))))))

(defun hex-channels (color)
  "Return the red, green and blue, from 0 to 255, of COLOR, CSS text of
the form #rrggbb."
  (loop :for start :in '(1 3 5)
        :collect (parse-integer color :start start :end (+ start 2)
                                      :radix 16)))

(defun lift (color base)
  "Return the CSS of the white, with the alpha that makes BASE as light as
COLOR, both hex text, when it is laid over BASE."
  (let ((alpha (/ (loop :for c :in (hex-channels color)
                        :for b :in (hex-channels base)
                        :sum (- c b))
                  (max 1 (loop :for b :in (hex-channels base)
                               :sum (- 255 b))))))
    (format nil "rgba(255, 255, 255, ~,4F)" (max 0 (float alpha 1d0)))))

(defun surface-css ()
  "Return the CSS of the surfaces: the window, the header, the sidebar and
the dock in the color :WINDOW-BG of the theme, the text of an editor a
shade lighter, and the listings lighter still. The lighter ones are laid
over the window as white of some alpha, so they follow it when the window
is see-through."
  (let ((window (theme-color :window-bg))
        (editor (theme-color :editor-bg))
        (pane (theme-color :pane-bg)))
    (format nil "@define-color window_bg_color ~A;
@define-color theme_bg_color ~A;
@define-color headerbar_bg_color ~A;
@define-color view_bg_color ~A;
@define-color sidebar_bg_color ~A;
textview.view.yogi-editor,
textview.view.yogi-editor > text,
textview.view.yogi-editor > gutter,
.pane listview,
.pane gridview,
.pane scrolledwindow,
.pane .view,
.basket-sidebar list,
.basket-sidebar listview,
.basket-sidebar scrolledwindow,
.basket-sidebar .view,
.dock-page,
textview.view.dock-text,
textview.view.dock-text > text {
  background-color: transparent;
}
.yogi-editor-scroller {
  background-color: ~A;
}
.pane {
  background-color: ~A;
}
~A" window window window window window (lift editor window)
            (lift pane window)
            (if (window-translucent-p)
                ""
                (format nil "window.background,
headerbar {
  background-color: ~A;
}
" window)))))

(defun gtk-has-css-variables-p ()
  "True when the GTK in use reads CSS custom properties, as 4.16 and later
do, and libadwaita uses them for its accent."
  (ignore-errors
   (let ((library (gir:require-namespace "Gtk" "4.0")))
     (or (> (gir:invoke (library 'get-major-version)) 4)
         (>= (gir:invoke (library 'get-minor-version)) 16)))))

(defun highlight-css ()
  "Return the base of every highlight, as CSS with roles in it: the accent
that libadwaita draws with is the accent of the theme, selected text is the
accent, softer while its widget has not the focus, and what has the focus
from the keyboard has a ring in the color of the focus. The rules that name
a widget come after this and are the exceptions."
  (format nil "~:[~;window, popover, tooltip {
  --accent-color: ${accent-text};
  --accent-standalone-color: ${accent-text};
  --accent-bg-color: ${accent};
  --accent-fg-color: ${on-accent};
}
~]selection {
  background-color: alpha(${accent}, 0.25);
}
selection:focus-within {
  background-color: alpha(${accent}, 0.4);
}
*:focus-visible {
  outline-color: alpha(${focus}, 0.8);
}
" (gtk-has-css-variables-p)))

(defun css-text ()
  "Return the style of the window, on top of the theme, as CSS. The
accent of the theme is Nord blue, folder icons are Nord yellow, and
marked rows are tinted Nord yellow, the ones flagged for deletion Nord
red, and the ones just moved or copied Nord green, each with a round
badge on its icon. The selected row is the
soft gray of a row under the pointer, in the basket as in the panes, and
fainter in the pane the keys are not for. The panes and the sidebar are set
apart by thin, soft lines, as in a code editor; the selected row, or cell,
of the one that has the focus has a Nord blue border, which shows where the
keys are for. The minibuffer is a rounded pill whose border turns Nord
blue when it has the focus. A thin line sets the header apart from them
too, and another the status line. The header has no frames: its buttons
show a soft highlight under the pointer. No row shows a focus ring of
its own, since the selected row is the one that counts. The circle
behind the close icon turns red when the pointer is over it and a darker
red when it is pressed, while the button around it stays clear. The colors
are those of the current theme, by role (see YOGI/WORKBENCH/FACES), and the CSS
the theme adds comes last."
  (expand-roles
   (format nil "~A@define-color accent_bg_color ~A;
@define-color accent_fg_color ~A;
@define-color accent_color ~A;
@define-color selected_bg_color ~A;
@define-color selected_fg_color ~A;
@define-color theme_selected_bg_color ~A;
@define-color theme_selected_fg_color ~A;
listview > row:selected {
  background-color: alpha(currentColor, 0.07);
}
.folder-icon {
  color: ~A;
}
.marked {
  background-color: alpha(${marked}, 0.13);
  border-radius: 6px;
}
.flagged {
  background-color: alpha(${flagged}, 0.16);
  border-radius: 6px;
}
.arrived {
  background-color: alpha(${arrived}, 0.13);
  border-radius: 6px;
}
.mark-badge {
  opacity: 0;
  min-width: 10px;
  min-height: 10px;
  padding: 3px;
  border-radius: 100%;
  background-color: ${marked};
  color: ${window-bg};
}
.marked .mark-badge,
.flagged .mark-badge,
.arrived .mark-badge {
  opacity: 1;
}
.arrived .mark-badge {
  background-color: ${arrived};
}
.flagged .mark-badge {
  background-color: ${flagged};
}
windowcontrols button.close:hover,
windowcontrols button.close:active {
  background: transparent;
}
.crumb-current {
  font-weight: bold;
}
windowcontrols button.close:hover > image {
  background: ~A;
  color: ~A;
  border-radius: 100%;
}
windowcontrols button.close:active > image {
  background: ~A;
  color: ~A;
  border-radius: 100%;
}
paned > separator {
  min-width: 1px;
  min-height: 1px;
  background-image: none;
  background-clip: content-box;
  background-color: alpha(currentColor, 0.12);
}
listview > row {
  border: 1px solid transparent;
  border-radius: 6px;
  margin: 1px 4px;
}
gridview > child,
.basket-sidebar row {
  border: 1px solid transparent;
}
.pane.focused listview > row:selected,
.pane.focused gridview > child:selected,
.basket-sidebar.focused row:selected {
  border-color: ~A;
}
.status-line {
  border-top: 1px solid alpha(currentColor, 0.12);
  padding: 0 4px;
  min-height: 24px;
}
.status-line-segment {
  font-size: 0.85em;
  padding: 0 4px;
}
button.status-line-segment {
  background: none;
  border: none;
  box-shadow: none;
  border-radius: 4px;
  min-height: 20px;
  min-width: 0;
  padding: 0 4px;
}
button.status-line-segment:hover {
  background-color: alpha(currentColor, 0.1);
}
.status-line-segment image {
  opacity: 0.85;
}
.status-line-silver, .status-line-silver label, .status-line-silver image {
  color: #c0c0c0;
  opacity: 1;
}
.special-buffer {
  color: #c0c0c0;
}
.status-line-warning, .status-line-warning label, .status-line-warning image {
  color: #ebcb8b;
  opacity: 1;
}
.menu-bar menubutton > button {
  padding: 0 7px;
  min-height: 24px;
  font-size: 0.85em;
}
.nav-buttons button image {
  opacity: 0.85;
}
.menu-keys {
  font-size: 0.85em;
}
.notice-list {
  padding: 6px 8px;
}
popover.notice-toast contents {
  padding: 6px 12px;
}
.yogi-header {
  min-height: 0;
  border-bottom: 1px solid alpha(currentColor, 0.12);
}
.pane.inactive listview > row:selected {
  background-color: alpha(currentColor, 0.04);
}
.basket-sidebar list row:hover,
.basket-sidebar list row:selected,
.basket-sidebar list row:selected:hover {
  background-color: alpha(currentColor, 0.07);
}
listview > row:focus,
listview > row:focus-visible {
  outline: none;
}
gridview > child {
  border-radius: 8px;
  margin: 2px;
}
gridview > child:selected {
  background-color: alpha(currentColor, 0.07);
}
.pane.inactive gridview > child:selected {
  background-color: alpha(currentColor, 0.04);
}
.pane:not(.focused) listview > row:selected,
.pane:not(.focused) gridview > child:selected {
  background-color: alpha(currentColor, 0.04);
}
gridview > child:focus,
gridview > child:focus-visible {
  outline: none;
}
.rail {
  border-right: 1px solid alpha(currentColor, 0.12);
  padding: 0;
}
.rail button {
  min-width: 42px;
  min-height: 40px;
  padding: 0;
  border-radius: 0;
  border: none;
  border-left: 2px solid transparent;
  box-shadow: none;
  background: none;
  opacity: 0.6;
}
.rail button:hover {
  background: none;
  opacity: 1;
}
.rail button image {
  -gtk-icon-size: 22px;
}
.rail button.rail-active {
  border-left-color: @accent_color;
  opacity: 1;
}
.yogi-titlebar {
  background: none;
  border: none;
  box-shadow: none;
}
.yogi-titlebar button {
  background: none;
  border: none;
  box-shadow: none;
  border-radius: 8px;
  min-height: 24px;
  min-width: 26px;
  margin: 0;
  padding: 0 4px;
}
.yogi-titlebar windowcontrols {
  margin: 0;
}
.yogi-titlebar windowcontrols button {
  min-height: 22px;
  min-width: 22px;
  margin: 0 1px;
  padding: 0 4px;
}
.yogi-titlebar button:hover {
  background-color: alpha(currentColor, 0.1);
}
.yogi-titlebar button:active {
  background-color: alpha(currentColor, 0.18);
}
.yogi-titlebar popover button {
  min-height: 0;
  min-width: 0;
  padding: 6px 12px;
}
popover > contents {
  background-color: ${editor-bg};
  border: 1px solid alpha(${muted-text}, 0.2);
  border-radius: 8px;
  padding: 4px;
  box-shadow: 0 8px 24px alpha(black, 0.45), 0 1px 3px alpha(black, 0.3);
}
.tight-menu button,
.yogi-titlebar popover .tight-menu button {
  min-height: 0;
  padding: 5px 12px;
  border-radius: 5px;
  background-image: none;
}
.tight-menu button:hover,
.yogi-titlebar popover .tight-menu button:hover {
  background-color: ${accent};
  color: ${on-accent};
}
.tight-menu button:hover label,
.tight-menu button:hover .menu-keys {
  color: ${on-accent};
}
.tight-menu separator {
  margin: 4px 8px;
  min-height: 1px;
  background-color: alpha(${muted-text}, 0.22);
}
.tight-menu .menu-keys {
  color: ${muted-text};
  opacity: 0.85;
}
popover.commit-card > contents {
  padding: 10px 14px;
  min-width: 260px;
}
.commit-card-who {
  color: ${subsection-title};
  font-weight: 600;
}
.commit-card-when {
  color: ${muted-text};
}
.commit-card-subject {
  margin: 6px 0;
}
.commit-card separator {
  margin: 6px 0;
  min-height: 1px;
  background-color: alpha(${muted-text}, 0.22);
}
.commit-card-files {
  color: ${muted-text};
}
.commit-card-added {
  color: ${arrived};
}
.commit-card-removed {
  color: ${danger};
}
.commit-card-hash {
  color: ${ref-branch};
  font-family: monospace;
  font-size: 0.9em;
  margin-top: 4px;
}
.yogi-titlebar button:disabled {
  opacity: 0.35;
}
.location-pill {
  background-color: alpha(currentColor, 0.07);
  border: 1px solid transparent;
  border-radius: 8px;
  min-height: 25px;
  padding: 0 2px 0 10px;
}
.location-pill.focused {
  border-color: ~A;
}
.location-pill button {
  min-height: 20px;
  min-width: 0;
  padding: 0 6px;
}
.location-pill entry {
  background: none;
  border: none;
  box-shadow: none;
  outline: none;
  min-height: 20px;
  padding-top: 0;
  padding-bottom: 0;
}
.crumb-separator {
  opacity: 0.45;
}
paned > separator {
  background-image: linear-gradient(~A, ~A);
  background-size: 0 100%;
  background-repeat: no-repeat;
  background-position: 0 0;
  transition: background-size 120ms ease 350ms;
}
paned > separator:hover {
  background-color: transparent;
  background-clip: padding-box;
  background-size: 3px 100%;
}
.section-sash {
  min-height: 4px;
  border-top: 1px solid alpha(currentColor, 0.12);
  transition: background-color 120ms ease 350ms,
              box-shadow 120ms ease 350ms;
}
.section-sash:hover {
  border-top-color: ~A;
  background-image: linear-gradient(~A, ~A);
  background-size: 100% 2px;
  background-repeat: no-repeat;
  background-position: 0 0;
}
scrollbar,
scrollbar trough {
  background: none;
  border: none;
  box-shadow: none;
  outline: none;
}
scrollbar.overlay-indicator:hover trough {
  background-color: alpha(currentColor, 0.05);
}
scrollbar.slice-bar {
  transition: opacity 250ms ease-out;
}
scrollbar.cell-bar {
  opacity: 0;
  transition: opacity 400ms ease-out;
}
scrollbar.cell-bar.shown {
  opacity: 1;
  transition: opacity 100ms ease-out;
}
.location-pill button.controls-button image {
  opacity: 0.55;
}
.location-pill button.controls-button:hover image,
.location-pill button.controls-active image {
  opacity: 1;
}
.location-pill button.controls-active {
  background-color: alpha(currentColor, 0.15);
}
.controls-actions {
  padding: 2px 0 4px 0;
}
button.controls-action {
  min-width: 36px;
  min-height: 28px;
  padding: 4px 12px;
  border-radius: 6px;
  background: alpha(currentColor, 0.08);
}
button.controls-action:hover {
  background: alpha(currentColor, 0.16);
}
.find-panel {
  border-top: 1px solid alpha(currentColor, 0.12);
  padding: 4px 8px;
}
.find-panel entry {
  min-height: 22px;
  padding: 1px 6px;
  border-radius: 4px;
  background-color: alpha(currentColor, 0.06);
  border: 1px solid alpha(currentColor, 0.15);
  box-shadow: none;
  outline: none;
}
.find-panel entry:focus-within {
  border-color: @accent_bg_color;
}
.find-panel button {
  min-height: 20px;
  min-width: 20px;
  padding: 0 4px;
}
.find-count {
  min-width: 72px;
  font-size: 0.9em;
}
.find-count.error {
  color: @error_color;
}
popover.history-panel > contents {
  padding: 4px;
}
.history-list row:selected {
  background-color: alpha(currentColor, 0.12);
  border-radius: 6px;
}
scrollbar slider:hover,
scrollbar slider:active {
  background-color: ~A;
}
.section-header {
  min-height: 0;
  padding: 2px 0;
  border-radius: 0;
}
.search-toggle {
  min-height: 20px;
  min-width: 20px;
  padding: 0 4px;
  margin: 1px;
  border: 1px solid transparent;
  border-radius: 3px;
  font-size: 0.85em;
}
.search-toggle:checked {
  background-color: alpha(@accent_bg_color, 0.35);
  border-color: @accent_bg_color;
}
.search-field {
  background-color: alpha(currentColor, 0.06);
  border: 1px solid alpha(currentColor, 0.15);
  border-radius: 4px;
  padding: 1px 2px;
}
.search-field:focus-within {
  border-color: @accent_bg_color;
}
.search-field entry.search-bare,
.search-field entry.search-bare:focus-within {
  background: none;
  border: none;
  box-shadow: none;
  outline: none;
  min-height: 22px;
  padding: 0 4px;
}
.search-arrow {
  min-width: 0;
  min-height: 0;
  padding: 0 2px;
}
.search-action-bar,
.search-action {
  min-width: 0;
  min-height: 0;
  padding: 2px;
  border-radius: 3px;
}
menubutton.search-action-bar > button {
  min-width: 0;
  min-height: 0;
  padding: 2px;
  border-radius: 3px;
}
.search-action {
  opacity: 0;
}
.hover-actions .hover-action {
  opacity: 0;
}
.hover-actions:hover .hover-action,
.hover-actions:focus-within .hover-action {
  opacity: 1;
}
.search-results row:hover .search-action,
.search-results row:selected .search-action {
  opacity: 1;
}
.buffer-close {
  min-width: 0;
  min-height: 0;
  padding: 2px;
  opacity: 0;
}
row:hover .buffer-close,
row:selected .buffer-close,
row:focus-within .buffer-close {
  opacity: 1;
}
.scribe-tagline {
  font-size: 1.2em;
  font-style: italic;
}
.scribe-item {
  min-height: 0;
  padding: 3px 0;
}
.splash-text {
  font-size: 0.9em;
  color: ${muted-text};
}
.splash-button {
  background-image: none;
  background-color: ${accent};
  color: ${on-accent};
}
.splash-button:hover {
  background-color: ${accent-hover};
}
.search-results row {
  min-height: 0;
  margin: 0;
  padding: 0;
  border-radius: 0;
}
.search-badge {
  background-color: alpha(currentColor, 0.2);
  border-radius: 9px;
  padding: 0 6px;
  font-size: 0.8em;
}
.tree-name {
  min-height: 0;
  padding: 0 4px;
  margin: 0;
  border-radius: 2px;
  font-size: 0.95em;
}
.tree-name > text {
  min-height: 0;
  padding: 0;
}
.tree-action {
  min-height: 0;
  min-width: 0;
  padding: 3px;
  margin: 0 1px;
}
.section-progress,
.section-progress trough,
.section-progress progress {
  min-height: 2px;
}
.section-progress trough {
  background: transparent;
  border: none;
}
.section-progress progress {
  background-color: ${progress};
  border: none;
  margin: 0;
  min-width: 0;
}
.section-header label {
  font-size: 0.8em;
  font-weight: bold;
  color: ${section-title};
}
.sidebar-title {
  color: ${sidebar-title};
}
.dock-sash {
  min-height: 7px;
}
.dock-grip-dot {
  min-width: 3px;
  min-height: 3px;
  border-radius: 100%;
  background-color: alpha(currentColor, 0.35);
}
.dock-header {
  padding: 0 4px;
}
.dock-tab {
  min-height: 0;
  padding: 5px 10px 6px 10px;
  border-radius: 0;
  border-bottom: 1px solid transparent;
  font-size: 0.8em;
  font-weight: bold;
  opacity: 0.6;
}
.dock-tab:hover {
  opacity: 1;
}
.dock-tab-active {
  opacity: 1;
  border-bottom-color: ${section-title};
}
.dock-text {
  font-size: 0.9em;
}
.dock-page {
  padding-top: 6px;
}

.instances {
  border-left: 1px solid alpha(currentColor, 0.15);
}
.instance-group {
  padding: 6px 8px 2px 8px;
  font-size: 0.7em;
  font-weight: bold;
  opacity: 0.6;
}
.instance-row {
  padding: 1px 2px 1px 0;
  font-size: 0.85em;
}
.instance-row label {
  padding: 0 0 0 8px;
}
.instance-row label.instance-place {
  padding: 0 0 0 6px;
  opacity: 0.6;
}
.instance-row:hover {
  background: alpha(currentColor, 0.08);
}
.instance-active {
  background: alpha(currentColor, 0.15);
}
.add-split {
  border-radius: 6px;
}
.add-split:hover {
  background: alpha(currentColor, 0.1);
}
.add-split button {
  background: none;
  border-radius: 6px;
}
.add-split button:hover {
  background: alpha(currentColor, 0.12);
}
.add-split > button {
  padding-right: 2px;
}
.add-split menubutton > button {
  min-width: 0;
  padding-left: 2px;
  padding-right: 5px;
}
.instance-shown {
  background: alpha(currentColor, 0.08);
}
.instance-action {
  min-height: 0;
  min-width: 0;
  padding: 1px 3px;
  opacity: 0;
}
.instance-row:hover .instance-action {
  opacity: 1;
}
.instance-action:hover {
  background: alpha(currentColor, 0.15);
  border-radius: 4px;
}
.instance-split {
  border-left: 1px solid alpha(currentColor, 0.15);
}
.basket-sidebar .project-tree row {
  min-height: 0;
  margin: 0;
  padding: 0;
  border-radius: 0;
}
.basket-sidebar .project-tree row:selected,
.basket-sidebar.focused .project-tree row:selected {
  background-color: alpha(currentColor, 0.12);
  border-color: transparent;
}
.basket-sidebar .project-tree:focus-within row:selected {
  background-color: alpha(@accent_bg_color, 0.28);
}
.basket-sidebar .project-tree row:focus-visible {
  outline: none;
}
entry.inline-edit,
entry.inline-edit:focus-within {
  border: 1px solid ~A;
  box-shadow: none;
  outline: 1px solid ~A;
  outline-offset: -2px;
}
entry.inline-edit > text > selection,
entry.inline-edit > text > selection:focus-within {
  background-color: ~A;
  color: ~A;
}
~A"
          (highlight-css)
          (theme-color :accent) (theme-color :on-accent)
          (theme-color :accent-text)
          (theme-color :accent) (theme-color :on-accent)
          (theme-color :accent) (theme-color :on-accent)
          (theme-color :folder)
          (theme-color :danger) (theme-color :on-danger)
          (theme-color :danger-pressed) (theme-color :on-danger)
          (theme-color :focus) (theme-color :focus)
          (theme-color :handle) (theme-color :handle)
          (theme-color :handle) (theme-color :handle)
          (theme-color :handle) (theme-color :handle)
          (theme-color :edit) (theme-color :edit)
          (theme-color :edit) (theme-color :on-edit)
          (concatenate 'string (opacity-css) (surface-css) (area-css)
                       (theme-css) (button-css) (change-css)))))

(defun button-css ()
  "Return the CSS of the header buttons that tell a state: the preview
button has the color of the accent while the pane shows a preview. The
entry of a question in the prompt has the Nord blue border of the
minibuffer."
  (format nil ".yogi-previewing,
.yogi-previewing button,
.yogi-previewing image {
  color: ~A;
}
.prompt-entry,
.prompt-entry:focus-within {
  border: 1px solid ~A;
  box-shadow: none;
  outline: none;
}
" (theme-color :accent-text) (theme-color :focus)))

(defun change-css ()
  "Return the CSS of the list of changes: the buttons of a row, seen
while it is passed over, chosen or has the focus, and the letter at its
end, in the color of what was done: yellow for a change, green for what
is new, red for what is deleted, purple for a rename and orange for a
conflict. It has that of the box to commit with, too."
  (format nil ".change-action {
  min-width: 0;
  min-height: 0;
  padding: 0;
  margin: 0;
  opacity: 0;
}
.change-action image {
  -gtk-icon-size: 1px;
}
row:hover .change-action,
row:selected .change-action,
row:focus-within .change-action {
  opacity: 1;
  padding: 2px 1px;
}
row:hover .change-action image,
row:selected .change-action image,
row:focus-within .change-action image {
  -gtk-icon-size: 14px;
}
.change-code {
  font-weight: bold;
  font-size: 0.85em;
  min-width: 14px;
}
.change-77, .change-84 { color: ~A; }
.change-65, .change-63, .change-67 { color: ~A; }
.change-68 { color: ~A; }
.change-82 { color: ~A; }
.change-85 { color: ~A; }
.diff-text {
  font-size: 0.9em;
}
.diff-caption {
  color: ${caption};
  font-size: 0.85em;
}
textview.view.diff-text,
textview.view.diff-text > text {
  background-color: transparent;
}
.commit-text, .commit-text text {
  background: none;
  color: inherit;
}
.commit-text,
.commit-placeholder {
  font-size: 0.82em;
}
.commit-main,
.commit-arrow > button {
  background-image: none;
  background-color: ${accent};
  color: ${on-accent};
  border: none;
  box-shadow: none;
  outline: none;
  min-height: 0;
  min-width: 0;
  padding: 5px 10px;
  border-radius: 0;
  font-size: 0.88em;
}
.commit-main {
  border-radius: 3px 0 0 3px;
}
.commit-arrow > button {
  padding: 5px 6px;
  border-left: 1px solid alpha(${on-accent}, 0.4);
  border-radius: 0 3px 3px 0;
}
.commit-main:hover,
.commit-arrow > button:hover {
  background-color: ${accent-hover};
}
.commit-idle .commit-main,
.commit-idle .commit-main:hover,
.commit-idle .commit-arrow > button {
  background-color: alpha(${accent}, 0.4);
  color: alpha(${on-accent}, 0.5);
}
.commit-idle .commit-arrow > button:hover {
  background-color: alpha(${accent}, 0.6);
}
.change-name {
  font-size: 0.88em;
}
.extension-name,
.extension-author {
  font-weight: bold;
  font-size: 0.9em;
}
.extension-author {
  font-size: 0.82em;
}
.subsection-name {
  font-weight: bold;
  color: ${subsection-title};
}
.graph-line {
  min-width: 2px;
  background-color: ${graph-line};
}
.graph-line-gone {
  background-color: transparent;
}
.basket-sidebar row.graph-row {
  border-top-width: 0;
  border-bottom-width: 0;
  padding-top: 0;
  padding-bottom: 0;
}
.graph-dot {
  min-width: 8px;
  min-height: 8px;
  border-radius: 50%;
  background-color: ${graph-line};
}
.graph-dot-current {
  min-width: 6px;
  min-height: 6px;
  border-radius: 50%;
  border: 2px solid ${graph-line};
  background-color: @window_bg_color;
}
.commit-current {
  font-weight: bold;
}
.commit-more {
  opacity: 0.7;
}
.rail-badge {
  font-size: 0.7em;
  font-weight: bold;
  min-width: 14px;
  min-height: 14px;
  padding: 0 4px;
  margin: 0 2px 4px 0;
  border-radius: 8px;
  background-color: ${accent};
  color: ${on-accent};
}
.ref-badge {
  font-size: 0.78em;
  padding: 0 7px;
  border-radius: 9px;
}
.ref-head {
  background-color: ${graph-line};
  color: ${on-graph-line};
}
.ref-branch {
  background-color: alpha(${ref-branch}, 0.45);
}
.ref-remote {
  background-color: alpha(${ref-remote}, 0.55);
}
.ref-tag {
  background-color: alpha(currentColor, 0.22);
}
.group-count {
  font-size: 0.78em;
  padding: 0 6px;
  border-radius: 9px;
  background-color: alpha(currentColor, 0.22);
}
.group-count-active {
  background-color: ${accent};
  color: ${on-accent};
}
.section-header label.section-count {
  font-weight: normal;
  color: ${muted-text};
  background-color: alpha(${muted-text}, 0.22);
}
.section-header label.section-count.group-count-active {
  background-color: ${accent};
  color: ${on-accent};
}
.context-active {
  color: ${accent-text};
}
.search-file {
  color: ${match-file};
}
.search-folder {
  color: ${folder};
}
.group-count.match-count {
  background-color: alpha(${match-count}, 0.85);
  color: ${on-accent};
}
"
          (nord-color :nord13) (nord-color :nord14) (nord-color :nord11)
          (nord-color :nord15) (nord-color :nord12)))

(defvar *provider* nil
  "The CSS provider of the style of the window, once it has been added to
the display.")

(defun style-text ()
  "Return the style of the window, which is the CSS of its faces and then
the CSS of the fonts that are set."
  (concatenate 'string (css-text)
               (font-css (setting :ui-font) (setting :ui-font-size)
                         (setting :monospace-font)
                         (setting :monospace-font-size))))

(defun system-font-name ()
  "Return the font of the interface that the system sets, as GTK knows
it, or NIL when it cannot be asked."
  (ignore-errors
   (gir:property (gtk:settings-default) "gtk-font-name")))

(setf *system-font-function* #'system-font-name)

(defun install-style ()
  "Add the style of the window to the default display, once however many
windows open."
  (unless *provider*
    (let ((provider (make-css-provider)))
      (css-provider-load-from-string provider (style-text))
      (style-context-add-provider-for-display
       (gdk:display-default) provider
       +style-provider-priority-application+)
      (setf *provider* provider))))

(defun apply-theme ()
  "Make the windows that are open show the current theme, as the user may
have changed it. Do nothing before the style was installed, since it
will be made with the theme then."
  (when *provider*
    (css-provider-load-from-string *provider* (style-text))))

(pushnew 'apply-theme *config-loaded-functions*)
(pushnew 'apply-theme *fonts-changed-functions*)
