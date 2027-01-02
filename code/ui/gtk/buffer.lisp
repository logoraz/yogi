(defpackage :yogi/ui/gtk/buffer
  (:use :cl)
  (:import-from :yogi/workbench/startup
                #:*config-loaded-functions*)
  (:import-from :yogi/workbench/faces
                #:theme-color)
  (:import-from :gtk
                #:+align-center+
                #:+align-start+
                #:+align-end+
                #:+align-fill+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:adjustment-page-size
                #:adjustment-upper
                #:adjustment-value
                #:box-append
                #:box-spacing
                #:button-child
                #:connect
                #:label-text
                #:image-pixel-size
                #:label-max-width-chars
                #:label-wrap-p
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-index
                #:list-box-selected-row
                #:orientable-orientation
                #:make-adjustment
                #:make-box
                #:make-drawing-area
                #:make-button
                #:make-event-controller-motion
                #:make-image
                #:make-label
                #:make-list-box
                #:make-overlay
                #:make-scrollbar
                #:make-scrolled-window
                #:overlay-add-overlay
                #:overlay-child
                #:scrolled-window-child
                #:scrolled-window-policy
                #:scrolled-window-vadjustment
                #:stack-add-named
                #:stack-get-child-by-name
                #:stack-remove
                #:stack-visible-child-name
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-halign
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-opacity
                #:widget-parent
                #:widget-width
                #:widget-valign
                #:widget-size-request
                #:widget-vexpand-p)
  (:import-from :yogi/core/about
                #:yogi-version)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/workbench/pane
                #:pane-baskets
                #:*file-opened-functions*
                #:*said-functions*
                #:*saved-functions*
                #:act
                #:entry-at-point
                #:focus-entries
                #:pane-buffer
                #:pane-directory
                #:pane-editors
                #:pane-frame
                #:pane-mode
                #:refresh-status-line
                #:show-browser
                #:show-home)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-entry-stack)
  (:import-from :yogi/workbench/find
                #:close-find)
  (:import-from :yogi/workbench/menu
                #:*scribe-actions*)
  (:import-from :yogi/workbench/status-line
                #:note-echo
                #:note-notice
                #:pending-text-p)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:add-change-hook
                #:begin-change-group
                #:buffer-delete
                #:buffer-insert
                #:buffer-kind
                #:buffer-modified-p
                #:buffer-size
                #:buffer-store
                #:buffer-string
                #:cancel-buffer-job
                #:close-editor
                #:editor-on-close
                #:editor-buffer
                #:editor-point
                #:end-change-group
                #:open-editor
                #:remove-change-hook
                #:make-search-buffer
                #:buffer-label
                #:buffer-name
                #:find-text-buffer
                #:log-message
                #:neighbor-buffer
                #:notify-buffers
                #:make-text-buffer
                #:register-buffer
                #:text-buffer-modified-p
                #:text-buffer-path
                #:scratch-buffer
                #:the-scratch-buffer
                #:dired-splash
                #:splash-buffer-actions
                #:splash-buffer-text
                #:splash-buffer-title
                #:the-scribe-buffer
                #:the-messages-buffer
                #:save-buffer-text
                #:unregister-buffer
                #:watch-buffers)
  (:import-from :yogi/core/basket
                #:basket-items
                #:bookmarks
                #:directory-p
                #:item-path)
  (:import-from :yogi/core/text
                #:store-longest-line
                #:store-offset-line)
  (:import-from :yogi/workbench/buffer
                #:forget-editor
                #:open-text-file
                #:make-slice
                #:show-buffer
                #:slice-adjust
                #:slice-contains-p
                #:slice-end
                #:slice-end-line
                #:slice-first-line
                #:slice-global
                #:slice-global-line
                #:slice-length
                #:slice-line-total
                #:slice-local
                #:slice-local-line
                #:slice-markers
                #:slice-move
                #:slice-needs-move-p
                #:slice-start
                #:slice-text
                #:sliced-p)
  (:import-from :yogi/core/files
                #:cache-directory
                #:entry-directory-p
                #:entry-path
                #:home-directory)
  (:import-from :yogi/core/mode
                #:buffer-setting)
  (:import-from :yogi/core/dired
                #:directory-location
                #:open-entry)
  (:import-from :yogi/core/history
                #:recent-values)
  (:import-from :yogi/workbench/basket
                #:open-recent-place
                #:open-recent-project)
  (:import-from :yogi/workbench/editor
                #:all-editor-states
                #:editor-state
                #:forget-editor-state
                #:register-editor-state)
  (:import-from :yogi/workbench/minibuffer
                #:fit-minibuffer)
  (:import-from :yogi/ui/gtk/search-view
                #:make-search-page)
  (:import-from :yogi/ui/gtk/preview
                #:make-preview-page)
  (:import-from :yogi/ui/gtk/viewer
                #:make-viewer-page)
  (:import-from :yogi/ui/gtk/diff
                #:make-diff-page)
  (:import-from :yogi/ui/gtk/icons
                #:make-icon)
  (:import-from :yogi/ui/gtk/result
                #:make-result-page)
  (:import-from :yogi/workbench/prompt
                #:ask-path
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:frame-history
                #:pane-selected
                #:say
                #:select-view
                #:set-zone
                #:frame-active
                #:frame-views)
  (:import-from :yogi/core/scribe-basket
                #:recent-projects)
  (:import-from :yogi/core/buffers-basket
                #:listed-buffers)
  (:export #:make-scribe-page
           #:make-splash-page
           #:*source-buffer-functions*
           #:*editor-functions*
           #:update-editor-wrap
           #:apply-editor-settings
           #:emit
           #:refresh-editor-settings
           #:iter-at
           #:offset-in-window-p
           #:document-offset
           #:document-line
           #:restore-markers
           #:*window-functions*
           #:reveal-offset
           #:sliced-editor-p
           #:make-source-buffer
           #:sbuf-of)
  (:documentation "The text of a buffer, and the page to begin on, drawn with
GTK.

The page a pane starts on when it is made to edit
text, as the first screen of VS Code is: the name of yogi and a button
for each way to begin, which is to open a file, a directory or a
project. Each button runs a command, so the keys and the palette reach
the same things.

Buffers in panes. A pane shows its directory, or the
text of a file, which is edited in a GtkSourceView with the language of
the file, or the messages, which is the log of what yogi said.

A buffer may be shown in more than one pane. The text is the buffer's,
and each pane has an editor of its own on it, with a cursor and a mark
that are markers of the buffer, and a GtkSource buffer that copies the
text: a change made in one is put in the others, by the buffer. Typing
goes to the buffer first, from the signals of the GtkSource buffer, so
the buffer is the only place the text is kept.

C-x C-f opens a file, C-x C-s or C-x s saves it and C-x k closes the
buffer, which asks first when there is unsaved text. C-x d goes back to
the directory and C-h e shows the messages. e, in a directory, opens the
file at the point."))

(in-package :yogi/ui/gtk/buffer)


;;; Code:

(defun make-action-button (view action)
  "Return a flat button for ACTION, one of the *SCRIBE-ACTIONS*, which
runs its command on the frame of the pane VIEW."
  (destructuring-bind (icon title keys command) action
    (let ((button (make-button))
          (box (make-box :orientation +orientation-horizontal+
                         :spacing 12))
          (name (make-label :str title))
          (hint (make-label :str keys)))
      (setf (label-xalign name) 0.0
            (widget-hexpand-p name) t
            (widget-margin-end box) 8)
      (widget-add-css-class hint "dim-label")
      (widget-add-css-class button "flat")
      (widget-add-css-class button "scribe-item")
      (box-append box (make-icon icon))
      (box-append box name)
      (box-append box hint)
      (setf (button-child button) box)
      (connect button "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (run-command command (pane-frame view))))
      button)))

(defparameter *scribe-recent-count* 5
  "How many recent places, and how many recent projects, the Scribe page
lists.")

(defparameter *page-column-width* 330
  "The width, in pixels, of a column of the Scribe page.")

(defparameter *scribe-column-gap* 48
  "The space, in pixels, between two columns of the Scribe page.")

(defparameter *page-gap* 56
  "The space, in pixels, over the head of the Scribe page and between
it and the columns.")

(defparameter *page-logo-size* 120
  "The size, in pixels, of the logo on the Scribe page.")

(defun page-logo ()
  "Return the logo of yogi as an image for the Scribe page, or NIL when
the file is not to be found next to the system."
  (let ((file (asdf:system-relative-pathname
               :yogi "data/graphics/yogi.png")))
    (when (probe-file file)
      (let ((image (make-image :filename (namestring file))))
        (setf (image-pixel-size image) *page-logo-size*
              (widget-halign image) +align-center+)
        image))))

(defun short-path (path)
  "Return PATH with the home directory written as ~."
  (let ((home (home-directory)))
    (if (and (>= (length path) (length home))
             (string= home path :end2 (length home)))
        (concatenate 'string "~" (subseq path (length home)))
        path)))

(defun path-leaf (path)
  "Return the last name in PATH, or PATH itself for the root."
  (let ((trimmed (string-right-trim "/" path)))
    (if (zerop (length trimmed))
        path
        (subseq trimmed (1+ (or (position #\/ trimmed :from-end t) -1))))))

(defun make-recent-button (path function)
  "Return a flat button for the directory PATH that calls FUNCTION with
no arguments when it is clicked."
  (let ((button (make-button))
        (box (make-box :orientation +orientation-horizontal+
                       :spacing 12))
        (name (make-label :str (path-leaf path)))
        (hint (make-label :str (short-path path))))
    (setf (label-xalign name) 0.0
          (label-xalign hint) 1.0
          (widget-hexpand-p name) t
          (widget-margin-end box) 8)
    (widget-add-css-class hint "dim-label")
    (widget-add-css-class hint "caption")
    (widget-add-css-class button "flat")
    (widget-add-css-class button "scribe-item")
    (box-append box (make-icon "yogi-folder-symbolic"))
    (box-append box name)
    (box-append box hint)
    (setf (button-child button) box)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun make-scribe-column (heading)
  "Return a column of the Scribe page, a box of a set width, that begins
with the label HEADING."
  (let ((column (make-box :orientation +orientation-vertical+
                          :spacing 0))
        (label (make-label :str heading)))
    (setf (widget-size-request column) (list *page-column-width* -1)
          (widget-valign column) +align-start+
          (label-xalign label) 0.0
          (widget-margin-bottom label) 8)
    (widget-add-css-class label "heading")
    (box-append column label)
    column))

(defun add-scribe-paths (column paths function frame)
  "Add to COLUMN a button for each of PATHS that calls FUNCTION on FRAME
and the path, or a line that says there are none."
  (if paths
      (dolist (path paths)
        (box-append column
                    (make-recent-button
                     path (lambda () (funcall function frame path)))))
      (let ((none (make-label :str "Nothing yet")))
        (setf (label-xalign none) 0.0)
        (widget-add-css-class none "dim-label")
        (box-append column none))))

(defun make-scribe-header (&optional (name "Yogi")
                             (tagline "Browsing/Editing Reimagined"))
  "Return the head of the Scribe page: the NAME of the page, what it is,
TAGLINE, and the version of yogi, in the first column, and the logo in
the second. The second value is the list of the parts of the head that
have the width of a column."
  (let ((header (make-box :orientation +orientation-horizontal+
                          :spacing *scribe-column-gap*))
        (text (make-box :orientation +orientation-vertical+ :spacing 2))
        (title (make-label :str name))
        (subtitle (make-label :str tagline))
        (version (make-label
                  :str (format nil "Version ~A" (yogi-version))))
        (logo (page-logo)))
    (setf (widget-size-request text) (list *page-column-width* -1)
          (widget-valign text) +align-center+
          (label-xalign title) 0.0
          (label-xalign subtitle) 0.0
          (label-xalign version) 0.0
          (widget-margin-bottom header) *page-gap*)
    (widget-add-css-class title "title-1")
    (widget-add-css-class subtitle "dim-label")
    (widget-add-css-class subtitle "scribe-tagline")
    (widget-add-css-class version "dim-label")
    (widget-add-css-class version "caption")
    (box-append text title)
    (box-append text subtitle)
    (box-append text version)
    (box-append header text)
    (when logo
      (setf (widget-size-request logo) (list *page-column-width* -1))
      (box-append header logo))
    (values header (if logo (list text logo) (list text)))))

(defun make-splash-page (view buffer name)
  "Make the page of the splash BUFFER for the pane VIEW, add it to the
stack of VIEW as NAME, and return the first button, which is what takes
the focus. It is laid out as the empty editor of VS Code is: the logo, the
title of the page, a few words on it, and a button for each of the
actions of BUFFER."
  (let* ((page (make-box :orientation +orientation-vertical+ :spacing 12))
         (actions (make-box :orientation +orientation-vertical+
                            :spacing 0))
         (title (make-label :str (splash-buffer-title buffer)))
         (text (make-label :str (splash-buffer-text buffer)))
         (logo (page-logo))
         (first-button nil))
    (setf (widget-halign page) +align-center+
          (widget-valign page) +align-start+
          (widget-margin-top page) *page-gap*
          (widget-hexpand-p page) t
          (widget-vexpand-p page) t
          (widget-size-request actions) (list *page-column-width* -1)
          (label-xalign text) 0.0
          (label-wrap-p text) t
          (label-max-width-chars text) 40
          (widget-margin-bottom text) 12)
    (widget-add-css-class title "title-2")
    (widget-add-css-class text "dim-label")
    (when logo
      (setf (widget-margin-bottom logo) 12)
      (box-append page logo))
    (box-append page title)
    (box-append page text)
    (dolist (action (splash-buffer-actions buffer))
      (let ((button (make-action-button view action)))
        (unless first-button
          (setf first-button button))
        (box-append actions button)))
    (box-append page actions)
    (stack-add-named (pane-view-entry-stack view) page name)
    first-button))

(defparameter *scribe-side-margin* 24
  "The space, in pixels, at each side of the Scribe page when it is
compact.")

(defun set-scribe-compact (compact page header columns sized)
  "Lay out the Scribe page PAGE for a pane that is narrow when COMPACT is
true, and for a wide one when it is not. A wide page is as wide as its
three COLUMNS side by side, and a compact page is as wide as its pane,
with the COLUMNS one under the other and the HEADER and the COLUMNS free
of the width of a column. SIZED are the widgets that have that width when
the page is wide."
  (let ((gap (if compact 24 *scribe-column-gap*))
        (margin (if compact *scribe-side-margin* 0)))
    (setf (widget-halign page) (if compact +align-fill+ +align-center+)
          (widget-margin-start page) margin
          (widget-margin-end page) margin
          (orientable-orientation columns)
          (if compact +orientation-vertical+ +orientation-horizontal+)
          (box-spacing columns) gap
          (box-spacing header) gap)
    (dolist (widget sized)
      (setf (widget-size-request widget)
            (list (if compact -1 *page-column-width*) -1)))
    (setf (widget-hexpand-p (first sized)) compact)))

(defun scribe-compact-p (width)
  "Return true when a pane WIDTH pixels wide is too narrow for the Scribe
page to have three columns side by side."
  (< width (+ (* 3 *page-column-width*)
              (* 2 *scribe-column-gap*)
              80)))

(defvar *scribe-lists* (make-hash-table :test 'eq :weakness :key)
  "For each pane, the recent places and projects that its Scribe page was
made from.")

(defun scribe-lists (view)
  "Return what the Scribe page of the pane VIEW lists: the recent places
and the recent projects, as new lists."
  (let ((frame (pane-frame view)))
    (list (and frame
               (copy-list (recent-values (frame-history frame)
                                         *scribe-recent-count*)))
          (copy-list (recent-projects *scribe-recent-count*)))))

(defun scribe-page-current-p (view)
  "Return true when the Scribe page of the pane VIEW lists what it would
list if it were made now."
  (equal (gethash view *scribe-lists*) (scribe-lists view)))

(defun make-columns-page (view name heading tagline actions
                          second-heading second-paths second-function
                          third-heading third-paths third-function)
  "Make a page for the pane VIEW, add it to the stack of VIEW as NAME, and
return the first button, which is what takes the focus. The page is laid
out as that of VS Code is: HEADING, TAGLINE and the version, with the
logo over the second column, and under them three columns: the ways to
begin, which ACTIONS are, and two lists of paths, each with a heading,
that call a function of the frame and the path when one is chosen. When
the pane is too narrow for three columns side by side, the page is as
wide as the pane and the columns go one under the other."
  (let* ((frame (pane-frame view))
         (page (make-box :orientation +orientation-vertical+ :spacing 0))
         (columns (make-box :orientation +orientation-horizontal+
                            :spacing *scribe-column-gap*))
         (start (make-scribe-column "Start"))
         (places (make-scribe-column second-heading))
         (projects (make-scribe-column third-heading))
         (outer (make-box :orientation +orientation-vertical+ :spacing 0))
         (sensor (make-drawing-area))
         (compact :unknown)
         (first-button nil))
    (setf (widget-halign page) +align-center+
          (widget-valign page) +align-start+
          (widget-margin-top page) *page-gap*
          (widget-hexpand-p page) t
          (widget-vexpand-p page) t)
    (dolist (action actions)
      (let ((button (make-action-button view action)))
        (unless first-button
          (setf first-button button))
        (box-append start button)))
    (add-scribe-paths places second-paths second-function frame)
    (add-scribe-paths projects third-paths third-function frame)
    (box-append columns start)
    (box-append columns places)
    (box-append columns projects)
    (multiple-value-bind (header head-sized)
        (make-scribe-header heading tagline)
      (let ((sized (append head-sized (list start places projects))))
        (box-append page header)
        (box-append page columns)
        ;; The sensor is as wide as the pane, and tells the page so
        ;; each time that changes, before the page is drawn.
        (setf (widget-hexpand-p sensor) t
              (widget-size-request sensor) (list -1 1)
              (widget-hexpand-p outer) t
              (widget-vexpand-p outer) t)
        (connect sensor "resize"
                 (lambda (area width height)
                   (declare (ignore area height))
                   ;; Not changed here, in the middle of the layout, where
                   ;; the pane would not be measured again, but at once
                   ;; after it, before the next frame is drawn.
                   (let ((wanted (scribe-compact-p width)))
                     (unless (eq wanted compact)
                       (setf compact wanted)
                       (glib:timeout-add
                        0 (lambda ()
                            (set-scribe-compact
                             wanted page header columns sized)
                            nil))))))
        (box-append outer sensor)
        (box-append outer page)
        (stack-add-named (pane-view-entry-stack view) outer name)))
    first-button))

(defun make-scribe-page (view buffer name)
  "Make the page of the Scribe BUFFER for the pane VIEW, add it to the
stack of VIEW as NAME, and return the first button, which is what takes
the focus: the ways to start, the directories that were visited last and
the projects that were opened last."
  (declare (ignore buffer))
  (let* ((frame (pane-frame view))
         (first-button
           (make-columns-page
            view name "Yogi" "Browsing/Editing Reimagined" *scribe-actions*
            "Recent places"
            (recent-values (frame-history frame) *scribe-recent-count*)
            #'open-recent-place
            "Recent projects" (recent-projects *scribe-recent-count*)
            #'open-recent-project)))
    (setf (gethash view *scribe-lists*) (scribe-lists view))
    first-button))

(defun view-bookmark-paths (view)
  "Return the paths of the bookmarks of the pane VIEW, files and
directories, or none when it has no basket for them."
  (let ((bookmarks (find-if (lambda (basket) (typep basket 'bookmarks))
                            (pane-baskets view))))
    (and bookmarks
         (mapcar #'item-path (basket-items bookmarks)))))

(defun open-bookmark (frame path)
  "Show the bookmark PATH in the active pane of FRAME: a directory is
browsed, and a file is opened as text."
  (if (directory-p path)
      (open-recent-place frame path)
      (open-text-file (frame-active frame) path)))

(defun make-dired-page (view buffer name)
  "Make the page of the Dired splash BUFFER for the pane VIEW, laid out as
the Scribe page is: the ways to start, the places visited last, and the
bookmarks. Return the first button."
  (make-columns-page
   view name "Yogi" "Browsing/Editing Reimagined"
   (splash-buffer-actions buffer)
   "Recent places"
   (recent-values (frame-history (pane-frame view)) *scribe-recent-count*)
   #'open-recent-place
   "Bookmarks" (view-bookmark-paths view) #'open-bookmark))


;;; Buffer View

(defvar *source* nil
  "The GtkSource namespace, once it has been loaded.")

(defun source ()
  "Return the GtkSource namespace, loading it the first time."
  (or *source*
      (let ((namespace (gir:require-namespace "GtkSource" "5")))
        (gir:invoke (namespace "init"))
        (setf *source* namespace))))

(defun schemes ()
  "Return the color schemes of the text, by their id: Adwaita dark with the
selection in the accent of the theme and the bracket next to the point,
and the one it pairs with, in orange. The line numbers are gray, the one
of the line of the point Nord cyan, and the gutter has the color of the
text. The glass
one has the line of the point as a clear shade of black over the window,
not a solid color, so that it is as see-through as the window is. The
text and the gutter have no color of their own in it: the window paints
one shade on the scroller that holds both, so the whole pane is alike."
  (let ((accent (theme-color :accent)))
   `(("yogi-dark" . ,(format nil "~
<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<style-scheme id=\"yogi-dark\" name=\"Yogi Dark\" version=\"1.0\"
              parent-scheme=\"Adwaita-dark\">
  <style name=\"selection\" background=\"~A66\"/>
  <style name=\"selection-unfocused\" background=\"~A40\"/>
  <style name=\"bracket-match\" foreground=\"#d08770\" bold=\"true\"/>
  <style name=\"bracket-mismatch\" foreground=\"#bf616a\" bold=\"true\"
         underline=\"error\"/>
  <style name=\"current-line-number\" background=\"#00000000\"
         foreground=\"#88c0d0\"/>
  <style name=\"line-numbers\" background=\"#00000000\"
         foreground=\"#5E5C64\"/>
</style-scheme>
" accent accent))
    ("yogi-glass" . ,(format nil "~
<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<style-scheme id=\"yogi-glass\" name=\"Yogi Glass\" version=\"1.0\"
              parent-scheme=\"Adwaita-dark\">
  <style name=\"selection\" background=\"~A66\"/>
  <style name=\"selection-unfocused\" background=\"~A40\"/>
  <style name=\"bracket-match\" foreground=\"#d08770\" bold=\"true\"/>
  <style name=\"bracket-mismatch\" foreground=\"#bf616a\" bold=\"true\"
         underline=\"error\"/>
  <style name=\"text\" foreground=\"#C0BFBC\" background=\"#00000000\"/>
  <style name=\"current-line\" background=\"#00000033\"/>
  <style name=\"current-line-number\" background=\"#00000000\"
         foreground=\"#88c0d0\"/>
  <style name=\"line-numbers\" background=\"#00000000\"
         foreground=\"#5E5C64\"/>
</style-scheme>
" accent accent)))))

(defvar *scheme-installed* nil
  "True once the schemes of yogi were made known to the scheme manager.")

(defun write-scheme (path text)
  "Write TEXT to the file PATH unless it holds it already. Return true when
the file was written."
  (unless (and (probe-file path)
               (string= text (with-open-file (in path :external-format
                                                 :utf-8)
                               (let ((string (make-string
                                              (file-length in))))
                                 (subseq string 0 (read-sequence string
                                                                 in))))))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (write-string text out))
    t))

(defun install-scheme (manager)
  "Write the schemes of yogi under the cache, as they are now, and tell the
scheme MANAGER where to look for them, and to read them again when one
changed, as it can in a session that stays up while the code changes.
Return true when they are there."
  (let* ((directory (concatenate 'string (cache-directory) "/styles"))
         (changed nil))
    (ensure-directories-exist
     (sb-ext:parse-native-namestring (concatenate 'string directory "/")))
    (loop :for (id . text) :in (schemes)
          :do (when (write-scheme
                     (sb-ext:parse-native-namestring
                      (format nil "~A/~A.xml" directory id))
                     text)
                (setf changed t)))
    (unless *scheme-installed*
      (gir:invoke (manager 'append-search-path) directory)
      (setf *scheme-installed* t))
    (when changed
      (gir:invoke (manager 'force-rescan)))
    *scheme-installed*))

(defun style-scheme ()
  "Return the color scheme of the text, a dark one, or NIL when the
installation has none. It is the scheme of yogi, with the gutter that
shows the window through it. The color behind the text is that of its
scroller, from the theme (see YOGI/UI/GTK/FACES:SURFACE-CSS)."
  (let ((manager (gir:invoke ((source) "StyleSchemeManager" 'get-default))))
    (or (and (ignore-errors (install-scheme manager))
             (gir:invoke (manager 'get-scheme)
                         "yogi-glass"))
        (gir:invoke (manager 'get-scheme) "Adwaita-dark"))))

;;; Copying the text

(defun sbuf-of (widget)
  "Return the GtkSource buffer that WIDGET shows."
  (gir:property widget "buffer"))

(defun local-iter (sbuf offset)
  "Return the iterator of SBUF at the character OFFSET of its own text,
which is not where the text of the buffer is when only a window of it
is in SBUF."
  (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset) offset)))

(defstruct slicing
  "What an editor of a big text has besides its GtkSource buffer: the
window SLICE of the BUFFER that SBUF holds, the editor STATE, and, once
the editor is made, its VIEW and SCROLLER. BAR is the adjustment of the
scroll bar, which counts the lines of the whole text. BUSY is true while
we move things ourselves, so that the signals of that are not heeded.
BOX is an overlay of the scroller with the SCROLLBAR, which is seen while
the editor scrolls and while the pointer is on it, HOVERED, and SHOWN
counts the times it was seen, to tell the last. PENDING is true while a
step is waited for, CUT-TAG is the tag of the markers of cut lines, and
TARGET is the line that the scroll bar was moved to, if it was."
  (slice nil) (buffer nil) (state nil) (sbuf nil)
  (view nil) (scroller nil) (bar nil) (box nil) (busy nil) (pending nil)
  (cut-tag nil) (target nil) (scrollbar nil) (hovered nil) (shown 0))

(defvar *slicings* (make-hash-table)
  "The slicing of each GtkSource buffer that holds a window of a big text,
by the address of the buffer.")

(defun slicing-of (sbuf)
  "Return the slicing of SBUF, or NIL when it holds all of its text."
  (gethash (cffi:pointer-address (gir::this-of sbuf)) *slicings*))

(defun sliced-editor-p (sbuf)
  "True when SBUF holds only a window of its text."
  (and (slicing-of sbuf) t))

(defun document-offset (sbuf local)
  "Return the offset in the text of the buffer of the offset LOCAL of
SBUF, which are the same when SBUF holds the whole text."
  (let ((slicing (slicing-of sbuf)))
    (if slicing
        (slice-global (slicing-slice slicing) local)
        local)))

(defvar *window-functions* '()
  "Functions of a GtkSource buffer, called after the text of its window of
a big text was changed other than by the user.")

(defun document-line (sbuf line)
  "Return the line of the text of the buffer for the LINE of SBUF, which
are the same when SBUF holds the whole text."
  (let ((slicing (slicing-of sbuf)))
    (if slicing
        (slice-global-line (slicing-slice slicing) line)
        line)))

(defun offset-in-window-p (sbuf offset)
  "True when the OFFSET of the text of the buffer is in SBUF, which is
always so unless it holds only a window of the text."
  (let ((slicing (slicing-of sbuf)))
    (or (null slicing)
        (slice-contains-p (slicing-slice slicing) offset))))

(defun iter-at (sbuf offset)
  "Return the iterator of SBUF at the OFFSET of the text of the buffer,
kept inside the window when SBUF holds only that."
  (let ((slicing (slicing-of sbuf)))
    (local-iter sbuf (if slicing
                         (slice-local (slicing-slice slicing) offset)
                         offset))))

(defvar *source-buffer-functions* '()
  "Functions called with a text buffer and the GtkSource buffer of an editor
of it when the latter is made, to give it a mode, as the Lisp mode colors
Lisp.")

(defvar *editor-functions* '()
  "Functions called with a text buffer, the GtkSource buffer of an editor
of it, the GtkSource view and the scrolled window that holds it when an
editor is made, as the Lisp mode does to color only what is on show.")

(defvar *mirroring* nil
  "True while a change of the buffer is being put in a GtkSource buffer,
which then says nothing of it, as the buffer knows already.")

(defvar *text-iter* nil
  "The class of GtkTextIter, once it has been looked up.")

(defun iter-offset (pointer)
  "Return the offset of the GtkTextIter that POINTER points to, as a
signal gives it."
  (let ((class (or *text-iter*
                   (setf *text-iter*
                         (gir:nget (gir:require-namespace "Gtk" "4.0")
                                   "TextIter")))))
    (gir:invoke ((gir::build-struct-ptr class pointer) 'get-offset))))

(defun inserted-text (text length)
  "Return what a signal of an insert gives for TEXT, of which only LENGTH
bytes are put in, or all of it when LENGTH is -1."
  (if (< length 0)
      text
      (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
        (if (< length (length octets))
            (sb-ext:octets-to-string octets :end length
                                            :external-format :utf-8)
            text))))

(defun put-change (sbuf start deleted inserted)
  "Put a change of the text in SBUF: INSERTED in place of the DELETED
text that began at START."
  (let ((*mirroring* t))
    (when (plusp (length deleted))
      (gir:invoke (sbuf 'delete) (local-iter sbuf start)
                  (local-iter sbuf (+ start (length deleted)))))
    (when (plusp (length inserted))
      (gir:invoke (sbuf 'insert) (local-iter sbuf start) inserted -1))))

(defun cursor-offset (sbuf)
  "Return the offset of the cursor of SBUF in the text of the buffer."
  (document-offset sbuf (gir:property sbuf "cursor-position")))


;;; A window of a big text

(defun line-at-y (view y)
  "Return the line of the text of VIEW at the height Y, or NIL when that
cannot be told."
  (handler-case
      (let* ((values (multiple-value-list
                      (gir:invoke (view 'get-iter-at-location)
                                  0 (max 0 (round y)))))
             (iter (car (last values))))
        (gir:invoke (iter 'get-line)))
    (error () nil)))

(defun shown-lines (slicing)
  "Return the first and the last line of the whole text that are on show
in the view of SLICING, or NIL when that cannot be told yet."
  (let ((view (slicing-view slicing))
        (scroller (slicing-scroller slicing)))
    (when (and view scroller)
      (let* ((adjustment (scrolled-window-vadjustment scroller))
             (top (adjustment-value adjustment))
             (first (line-at-y view top))
             (last (line-at-y view (+ top (adjustment-page-size
                                           adjustment)))))
        (when (and first last)
          (let ((slice (slicing-slice slicing)))
            (values (slice-global-line slice first)
                    (slice-global-line slice (max first last)))))))))

(defun sync-bar (slicing)
  "Make the scroll bar of SLICING tell where what is on show is in the
whole text."
  (let ((bar (slicing-bar slicing)))
    (multiple-value-bind (first last) (shown-lines slicing)
      (when (and bar first)
        (let ((busy (slicing-busy slicing)))
          (setf (slicing-busy slicing) t)
          (unwind-protect
               (setf (adjustment-upper bar)
                     (coerce (slice-line-total (slicing-slice slicing))
                             'double-float)
                     (adjustment-page-size bar)
                     (coerce (max 1 (- last first)) 'double-float)
                     (adjustment-value bar) (coerce first 'double-float))
            (setf (slicing-busy slicing) busy)))))))

(defun show-scrollbar (slicing)
  "Show the scroll bar of SLICING, and hide it when a moment has passed
with no scroll and no pointer on it. This is made for any scroll, as of
the wheel, the bar or the keys, as overlay scroll bars are."
  (let ((scrollbar (slicing-scrollbar slicing))
        (mark (incf (slicing-shown slicing))))
    (when scrollbar
      (setf (widget-opacity scrollbar) 1d0)
      (glib:timeout-add 1200
                        (lambda ()
                          (when (and (= mark (slicing-shown slicing))
                                     (not (slicing-hovered slicing)))
                            (setf (widget-opacity scrollbar) 0d0))
                          nil)))))

(defun scroll-to-line (slicing line)
  "Scroll the view of SLICING so that LINE, of the whole text and in the
window, is at the top. A mark is used, as the heights of lines are not
known until they are laid out, and the view waits for that."
  (let* ((sbuf (slicing-sbuf slicing))
         (local (slice-local-line (slicing-slice slicing) line))
         (iter (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line)
                                        (max 0 local))))
         (mark (or (gir:invoke (sbuf 'get-mark) "yogi-top")
                   (gir:invoke (sbuf 'create-mark) "yogi-top" iter t))))
    (gir:invoke (sbuf 'move-mark) mark iter)
    (let ((view (slicing-view slicing)))
      (when view
        (gir:invoke (view 'scroll-to-mark) mark 0d0 t 0d0 0d0)))))

(defun make-cut-tag (sbuf)
  "Add to SBUF the tag of the markers that stand for the cut of a long
line, which cannot be edited, and return it."
  (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
         (tag (gir:invoke (gtk "TextTag" 'new) "yogi-cut")))
    (setf (gir:property tag "editable") nil
          (gir:property tag "foreground") "#888a85"
          (gir:property tag "style") 2)
    (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'add) tag)
    tag))

(defun tag-markers (slicing)
  "Give the tag of the markers of cut lines to the markers of the window
of SLICING, and to nothing else."
  (let ((sbuf (slicing-sbuf slicing))
        (tag (slicing-cut-tag slicing))
        (slice (slicing-slice slicing)))
    (when tag
      (gir:invoke (sbuf 'remove-tag) tag (local-iter sbuf 0)
                  (local-iter sbuf (slice-length slice)))
      (loop :for (at size) :in (slice-markers slice)
            :do (gir:invoke (sbuf 'apply-tag) tag (local-iter sbuf at)
                            (local-iter sbuf (+ at size)))))))

(defun restore-markers (sbuf)
  "Give the markers of cut lines in SBUF their tag again, as when all
tags were taken off."
  (let ((slicing (slicing-of sbuf)))
    (when slicing
      (tag-markers slicing))))

(defun remake-window (slicing line)
  "Make the window of SLICING again, round LINE of the whole text, and put
its text in the GtkSource buffer, with the cursor where the editor has it."
  (let ((slice (slicing-slice slicing))
        (sbuf (slicing-sbuf slicing))
        (busy (slicing-busy slicing)))
    (slice-move slice line)
    (setf (slicing-busy slicing) t)
    (unwind-protect
         (let ((*mirroring* t))
           (setf (gir:property sbuf "text") (slice-text slice))
           (tag-markers slicing)
           (gir:invoke (sbuf 'place-cursor)
                       (iter-at sbuf (editor-point (slicing-state slicing))))
           (dolist (function *window-functions*)
             (funcall function sbuf)))
      (setf (slicing-busy slicing) busy))))

(defun apply-plan (slicing plan)
  "Make the text of the GtkSource buffer of SLICING that of its window
again, from the PLAN of the changes that SLICE-MOVE gave."
  (let ((sbuf (slicing-sbuf slicing))
        (*mirroring* t))
    (dolist (step plan)
      (ecase (first step)
        (:delete (gir:invoke (sbuf 'delete) (local-iter sbuf (second step))
                             (local-iter sbuf (third step))))
        (:insert (gir:invoke (sbuf 'insert) (local-iter sbuf (second step))
                             (third step) -1))
        (:replace (setf (gir:property sbuf "text") (second step)))))
    (tag-markers slicing)
    (when (find :replace plan :key #'first)
      (dolist (function *window-functions*)
        (funcall function sbuf)))))

(defun move-window (slicing line)
  "Move the window of SLICING to the margins about LINE, by deleting what
is no longer in it and adding what is new, far from what is on show."
  (let* ((slice (slicing-slice slicing))
         (busy (slicing-busy slicing)))
    (setf (slicing-busy slicing) t)
    (unwind-protect
         (apply-plan slicing (slice-move slice line))
      (setf (slicing-busy slicing) busy))))

(defun show-bar-line (slicing line)
  "Show LINE, which the scroll bar of SLICING was moved to, making the
window again when it is not in it."
  (let* ((slice (slicing-slice slicing))
         (local (slice-local-line slice line)))
    (unless (< 0 local (- (slice-end-line slice) (slice-first-line slice) 1))
      (remake-window slicing line))
    (let ((busy (slicing-busy slicing)))
      (setf (slicing-busy slicing) t)
      (unwind-protect (scroll-to-line slicing line)
        (setf (slicing-busy slicing) busy)))))

(defun settle (slicing)
  "Do what a scroll or a move of the scroll bar of SLICING asks: show the
line of the bar, or move the window when what is on show nears its edge,
and tell the bar where that is."
  (setf (slicing-pending slicing) nil)
  (show-scrollbar slicing)
  (unless (slicing-busy slicing)
    (let ((target (slicing-target slicing)))
      (setf (slicing-target slicing) nil)
      (cond (target
             ;; The view has not scrolled yet, and would tell the top of
             ;; the new window, so the bar is told when it has.
             (show-bar-line slicing target)
             (glib:timeout-add 150 (lambda ()
                                     (unless (or (slicing-busy slicing)
                                                 (slicing-pending slicing))
                                       (sync-bar slicing))
                                     nil)))
            (t
             (multiple-value-bind (first last) (shown-lines slicing)
               (when (and first
                          (slice-needs-move-p (slicing-slice slicing) first
                                              last))
                 (move-window slicing first)))
             (sync-bar slicing))))))

(defun settle-later (slicing)
  "Have SLICING settled when the main loop is idle, once for any number of
requests. The text is not changed, nor the view laid out again, in the
signal of a scroll, as GTK is not done with what it is doing then."
  (unless (slicing-pending slicing)
    (setf (slicing-pending slicing) t)
    (glib:idle-add (lambda () (settle slicing) nil))))

(defun reveal-offset (sbuf offset)
  "Make the OFFSET of the text of the buffer be in SBUF, which holds only
a window of it, when it is not, by moving the window there. Iterators that
were made before are not good after this."
  (let ((slicing (slicing-of sbuf)))
    (when (and slicing
               (not (slice-contains-p (slicing-slice slicing) offset)))
      (remake-window slicing
                     (store-offset-line
                      (buffer-store (slicing-buffer slicing)) offset))
      (let ((tries 0))
        (glib:idle-add
         (lambda ()
           (let ((view (slicing-view slicing)))
             (cond (view
                    (let ((insert (gir:invoke (sbuf 'get-insert))))
                      (gir:invoke (view 'scroll-to-mark) insert 0.1d0 t
                                  0d0 0.4d0))
                    (sync-bar slicing)
                    nil)
                   ;; The editor is not made yet: try again, a few times.
                   (t (< (incf tries) 50))))))))))

(defun slice-change (slicing start deleted inserted own)
  "Keep SLICING true to a change of its buffer that put INSERTED in place
of DELETED from START. OWN is true when the editor made it, which the
GtkSource buffer does by itself."
  (let* ((slice (slicing-slice slicing))
         (local (slice-local slice start)))
    (ecase (slice-adjust slice start (length deleted) (length inserted))
      ((:before :after) nil)
      (:inside (unless own
                 (put-change (slicing-sbuf slicing) local deleted inserted)))
      (:overlap
       (flet ((remake ()
                (remake-window
                 slicing
                 (store-offset-line (buffer-store (slicing-buffer slicing))
                                    (editor-point (slicing-state slicing))))))
         (if own
             (glib:idle-add (lambda () (remake) nil))
             (remake)))))))

(defun attach-slice (buffer sbuf view scroller)
  "Give the editor VIEW, in SCROLLER, of a big text the scroll bar of the
whole text, and move the window as it is scrolled."
  (declare (ignore buffer))
  (let ((slicing (slicing-of sbuf)))
    (when slicing
      (let ((adjustment (scrolled-window-vadjustment scroller))
            (bar (make-adjustment
                  :value 0d0 :lower 0d0
                  :upper (coerce (slice-line-total (slicing-slice slicing))
                                 'double-float)
                  :step-increment 1d0 :page-increment 40d0
                  :page-size 40d0)))
        ;; The scroller keeps its own adjustment, which the wheel moves,
        ;; and shows no bar; the bar beside it is of the whole text.
        (setf (scrolled-window-policy scroller) (list 1 3))
        (let ((box (make-overlay))
              (scrollbar (make-scrollbar :orientation +orientation-vertical+
                                         :adjustment bar)))
          (setf (widget-hexpand-p box) t
                (widget-vexpand-p box) t
                (overlay-child box) scroller
                (widget-halign scrollbar) +align-end+
                (widget-valign scrollbar) +align-fill+)
          (overlay-add-overlay box scrollbar)
          (widget-add-css-class scrollbar "slice-bar")
          (setf (widget-opacity scrollbar) 0d0)
          (let ((motion (make-event-controller-motion)))
            (connect motion "enter"
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (setf (slicing-hovered slicing) t)
                       (show-scrollbar slicing)))
            (connect motion "leave"
                     (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (setf (slicing-hovered slicing) nil)
                       (show-scrollbar slicing)))
            (widget-add-controller scrollbar motion))
          (setf (slicing-scrollbar slicing) scrollbar
                (slicing-box slicing) box))
        (setf (slicing-view slicing) view
              (slicing-scroller slicing) scroller
              (slicing-bar slicing) bar)
        (connect adjustment "value-changed"
                 (lambda (adjustment)
                   (declare (ignore adjustment))
                   (unless (slicing-busy slicing)
                     (settle-later slicing))))
        (connect bar "value-changed"
                 (lambda (bar)
                   (declare (ignore bar))
                   (unless (slicing-busy slicing)
                     (setf (slicing-target slicing)
                           (round (adjustment-value (slicing-bar slicing))))
                     (settle-later slicing))))
        (glib:idle-add (lambda () (sync-bar slicing) nil))))))

(pushnew 'attach-slice *editor-functions*)

(defun make-source-buffer (buffer editor)
  "Return a GtkSource buffer that copies the text of BUFFER for EDITOR,
with the language of its file, and keeps it so: a change of the text is
put in it, and what is typed in it is put in the text first. The text
keeps what is to be undone, so the GtkSource buffer does not."
  (let* ((source (source))
         (sbuf (gir:invoke (source "Buffer" 'new) nil))
         (text-p (eq (buffer-kind buffer) :text))
         (manager (gir:invoke (source "LanguageManager" 'get-default)))
         (language (and text-p
                        (text-buffer-path buffer)
                        (gir:invoke (manager 'guess-language)
                                    (text-buffer-path buffer) nil)))
         (scheme (style-scheme))
         (slicing (and text-p
                       (sliced-p buffer)
                       (make-slicing
                        :buffer buffer :state editor :sbuf sbuf
                        :slice (make-slice
                                buffer
                                (store-offset-line (buffer-store buffer)
                                                   (editor-point editor)))))))
    (setf (gir:property sbuf "enable-undo") nil)
    (when slicing
      (setf (gethash (cffi:pointer-address (gir::this-of sbuf)) *slicings*)
            slicing
            (slicing-cut-tag slicing) (make-cut-tag sbuf)))
    (let ((*mirroring* t))
      (setf (gir:property sbuf "text")
            (if slicing
                (slice-text (slicing-slice slicing))
                (buffer-string buffer)))
      (when slicing
        (tag-markers slicing)))
    (when (and text-p (null language) (null (text-buffer-path buffer)))
      (setf language (gir:invoke (manager 'get-language) "commonlisp")))
    (when language
      (gir:invoke (sbuf 'set-language) language))
    (when scheme
      (gir:invoke (sbuf 'set-style-scheme) scheme))
    (flet ((global (pointer)
             (let ((local (iter-offset pointer)))
               (if slicing
                   (slice-global (slicing-slice slicing) local)
                   local))))
      (connect sbuf "insert-text"
               (lambda (sbuf location text length)
                 (declare (ignore sbuf))
                 (unless *mirroring*
                   (buffer-insert buffer (global location)
                                  (inserted-text text length)
                                  :origin editor))))
      (connect sbuf "delete-range"
               (lambda (sbuf start end)
                 (declare (ignore sbuf))
                 (unless *mirroring*
                   (buffer-delete buffer (global start) (global end)
                                  :origin editor)))))
    (connect sbuf "begin-user-action"
             (lambda (sbuf)
               (declare (ignore sbuf))
               (unless *mirroring* (begin-change-group buffer))))
    (connect sbuf "end-user-action"
             (lambda (sbuf)
               (declare (ignore sbuf))
               (unless *mirroring* (end-change-group buffer))))
    (connect sbuf "notify::cursor-position"
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (unless *mirroring*
                 (setf (editor-point editor) (cursor-offset sbuf)))))
    (let ((hook (add-change-hook
                 buffer
                 (lambda (buffer start deleted inserted origin)
                   (declare (ignore buffer))
                   (cond (slicing
                          (slice-change slicing start deleted inserted
                                        (eq origin editor)))
                         ((not (eq origin editor))
                          (put-change sbuf start deleted inserted)))))))
      (editor-on-close editor
                       (lambda ()
                         (remove-change-hook buffer hook)
                         (when slicing
                           (remhash (cffi:pointer-address
                                     (gir::this-of sbuf))
                                    *slicings*)))))
    (unless slicing
      (setf (editor-point editor) (gir:property sbuf "cursor-position")))
    (when slicing
      (let ((*mirroring* t))
        (gir:invoke (sbuf 'place-cursor) (iter-at sbuf (editor-point editor)))))
    (dolist (function *source-buffer-functions*)
      (funcall function buffer sbuf))
    sbuf))

(defun page-name (buffer)
  "Return the name of the page of BUFFER in the stack of a pane."
  (format nil "buffer:~A" (buffer-name buffer)))

(defun emit (editor signal &rest integers)
  "Emit SIGNAL, a string, on EDITOR, which the keys of GtkTextView are
signals of, with INTEGERS as its arguments."
  (let ((pointer (gir::this-of editor))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (ecase (length integers)
      (0 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal :void))
      (1 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :void))
      (2 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :int (second integers)
                                                :void))
      (3 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :int (second integers)
                                                :int (third integers)
                                                :void)))))

(defconstant +wrap-none+ 0 "The wrap mode of GtkTextView that does not wrap.")

(defconstant +wrap-word+ 2 "The wrap mode of GtkTextView that wraps at words.")

(defun wrap-mode-for (buffer)
  "Return the wrap mode that BUFFER asks for, which is no wrapping when
it has a line longer than :MAX-WRAPPED-LINE, as wrapping those is slow."
  (if (and (buffer-setting buffer :word-wrap)
           (<= (store-longest-line (buffer-store buffer))
               (buffer-setting buffer :max-wrapped-line)))
      +wrap-word+
      +wrap-none+))

(defun update-editor-wrap (editor buffer)
  "Wrap or stop wrapping the lines of EDITOR, a GtkSource view of BUFFER,
as BUFFER asks, when that is not what it does now. This is made for
each change, so it takes what the rope knows of its longest line."
  (let ((mode (wrap-mode-for buffer)))
    (unless (eql mode (gir:property editor "wrap-mode"))
      (setf (gir:property editor "wrap-mode") mode))))

(defun apply-editor-settings (editor buffer)
  "Give EDITOR, a GtkSource view of BUFFER, the settings that BUFFER has:
the width of a tab and of an indent, spaces or tabs, whether a line wraps
at the window, whether lines are numbered, and the fill column, which is
shown as a line in the margin when it is asked for. Only a text has line
numbers and the line."
  (let ((text-p (eq (buffer-kind buffer) :text)))
    (setf (gir:property editor "tab-width") (buffer-setting buffer :tab-width)
          (gir:property editor "indent-width")
          (buffer-setting buffer :indent-width)
          (gir:property editor "insert-spaces-instead-of-tabs")
          (not (buffer-setting buffer :indent-with-tabs))
          (gir:property editor "wrap-mode") (wrap-mode-for buffer)
          (gir:property editor "show-line-numbers")
          (and text-p (buffer-setting buffer :line-numbers)
               (not (sliced-editor-p (sbuf-of editor)))
               t)
          (gir:property editor "right-margin-position")
          (buffer-setting buffer :fill-column)
          (gir:property editor "show-right-margin")
          (and text-p (buffer-setting buffer :show-fill-column) t))))

(defvar *end-space-fitters* (make-hash-table :test #'eq :weakness :key)
  "For each editor, the function that fits the room under its last line.")

(defconstant +end-space-priority+ 100
  "The priority at which the room under the last line is fitted: once the
window has laid out what it shows, and before it draws it, as GTK does not
survive a change of the margins of a view while it lays it out.")

(defun fit-end-space (editor scroller buffer sbuf)
  "Give EDITOR the blank room under its last line that the setting
:SCROLL-BEYOND-LAST-LINE of BUFFER asks for: as high as the window of the
text, less one line, as in VS Code, so that the last line can be scrolled
up to the top, and the text keeps its place when the window grows. None
when the setting is false, and for a text of which SBUF holds only a
window."
  (let* ((on (and (eq (buffer-kind buffer) :text)
                  (buffer-setting buffer :scroll-beyond-last-line)
                  (not (sliced-editor-p sbuf))))
         (page (gir:property (scrolled-window-vadjustment scroller)
                             "page-size"))
         (line (nth-value 1 (gir:invoke (editor 'get-line-yrange)
                                        (local-iter sbuf 0))))
         (wanted (if (and on (plusp page))
                     (max 0 (round (- page line)))
                     0)))
    (unless (eql wanted (gir:property editor "bottom-margin"))
      (setf (gir:property editor "bottom-margin") wanted))))

(defun watch-end-space (editor scroller buffer sbuf)
  "Fit the room under the last line of EDITOR, in SCROLLER, once the
window is laid out, and again whenever the height of the window of the
text changes or the settings are applied, once for any number of asks."
  (let* ((pending nil)
         (fit (lambda ()
                (unless pending
                  (setf pending t)
                  (glib:idle-add
                   (lambda ()
                     (setf pending nil)
                     (fit-end-space editor scroller buffer sbuf)
                     nil)
                   +end-space-priority+)))))
    (setf (gethash editor *end-space-fitters*) fit)
    (connect (scrolled-window-vadjustment scroller) "notify::page-size"
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (funcall fit)))
    (funcall fit)))

(defun refresh-editor-settings ()
  "Apply the settings again to every editor there is, after a setting was
changed, as when the config file was read."
  (loop :for (widget . state) :in (all-editor-states)
        :do (apply-editor-settings widget (editor-buffer state))
            (let ((fit (gethash widget *end-space-fitters*)))
              (when fit
                (funcall fit)))))

(defun watch-line (view sbuf)
  "Have the status line of VIEW say again where the cursor is, when the
main loop is idle, as it moves in SBUF."
  (let ((pending nil))
    (connect sbuf "notify::cursor-position"
             (lambda (&rest arguments)
               (declare (ignore arguments))
               (unless pending
                 (setf pending t)
                 (glib:idle-add (lambda ()
                                  (setf pending nil)
                                  (refresh-status-line view)
                                  nil)))))))

(defun make-log-page (scroller)
  "Return a box with SCROLLER, the text of the messages, under a header
that says what they are, and that is scrolled to its start when shown."
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 0))
        (header (make-box :orientation +orientation-vertical+ :spacing 2))
        (title (make-label :str "Messages"))
        (about (make-label
                :str (concatenate
                      'string
                      "The log of what yogi said on its status line, the "
                      "newest line first. Only the last lines are kept, "
                      "and they are read only."))))
    (setf (label-xalign title) 0.0
          (label-xalign about) 0.0
          (gir:property about "wrap") t
          (widget-margin-start header) 12
          (widget-margin-end header) 12
          (widget-margin-top header) 10
          (widget-margin-bottom header) 8)
    (widget-add-css-class title "title-4")
    (widget-add-css-class about "dim-label")
    (widget-add-css-class about "caption")
    (box-append header title)
    (box-append header about)
    (box-append page header)
    (box-append page scroller)
    ;; The newest line is the first, so the page is shown from its start.
    (connect page "map"
             (lambda (page)
               (declare (ignore page))
               (glib:idle-add
                (lambda ()
                  (setf (adjustment-value (scrolled-window-vadjustment
                                           scroller))
                        0d0)
                  nil))))
    page))

(defun make-editor (view buffer)
  "Return a GtkSource view of the text of BUFFER, for the pane VIEW,
which is in a scrolled window in the stack of the pane. A text is edited,
and the messages are only read."
  (let* ((state (open-editor buffer))
         (sbuf (make-source-buffer buffer state))
         (editor (gir:invoke ((source) "View" 'new-with-buffer) sbuf))
         (scroller (make-scrolled-window))
         (text-p (eq (buffer-kind buffer) :text)))
    (register-editor-state editor state)
    (setf (gir:property editor "monospace") t
          (gir:property editor "editable") text-p
          (gir:property editor "highlight-current-line") text-p
          (gir:property editor "auto-indent") t
          (gir:property editor "left-margin") 8
          (gir:property editor "top-margin") 4
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-child scroller) editor)
    (apply-editor-settings editor buffer)
    (when text-p
      (watch-end-space editor scroller buffer sbuf))
    (widget-add-css-class editor "yogi-editor")
    (widget-add-css-class scroller "yogi-editor-scroller")
    ;; Setting the text leaves the cursor at its end; a file is opened
    ;; at its start, and the scratch buffer is left ready for commands.
    (unless (and text-p (null (text-buffer-path buffer)))
      (emit editor "move-cursor" 8 -1 0))
    (when text-p
      (let* ((modified (buffer-modified-p buffer))
             (pending nil)
             (hook (add-change-hook
                    buffer
                    (lambda (buffer &rest changes)
                      (declare (ignore changes))
                      (update-editor-wrap editor buffer)
                      (unless (eq modified (buffer-modified-p buffer))
                        (setf modified (buffer-modified-p buffer))
                        (notify-buffers))
                      ;; The status line says the lines and whether the text
                      ;; is saved, so it says again once each change is
                      ;; made, and once for the changes of a moment.
                      (unless pending
                        (setf pending t)
                        (glib:idle-add
                         (lambda ()
                           (setf pending nil)
                           (refresh-status-line view)
                           nil)))))))
        (editor-on-close state
                         (lambda () (remove-change-hook buffer hook)))))
    (dolist (function *editor-functions*)
      (funcall function buffer sbuf editor scroller))
    (when (slicing-of sbuf)
      (watch-line view sbuf))
    (stack-add-named (pane-view-entry-stack view)
                     (let ((slicing (slicing-of sbuf)))
                       (cond ((and slicing (slicing-box slicing)))
                             ((eq (buffer-kind buffer) :messages)
                              (make-log-page scroller))
                             (t scroller)))
                     (page-name buffer))
    editor))

(defun ensure-editor (view buffer)
  "Return the widget that shows BUFFER in the pane VIEW, making it if
the pane has none yet."
  (or (gethash buffer (pane-editors view))
      (setf (gethash buffer (pane-editors view))
            (case (buffer-kind buffer)
              (:search (make-search-page view buffer (page-name buffer)))
              (:scribe
               (make-scribe-page view buffer (page-name buffer)))
              (:splash
               (if (typep buffer 'dired-splash)
                   (make-dired-page view buffer (page-name buffer))
                   (make-splash-page view buffer (page-name buffer))))
              (:preview
               (make-preview-page view buffer (page-name buffer)))
              (:viewer
               (make-viewer-page view buffer (page-name buffer)))
              (:diff
               (make-diff-page view buffer (page-name buffer)))
              (:result
               (make-result-page view buffer (page-name buffer)))
              (t (make-editor view buffer))))))

(defmethod show-buffer ((view pane-view) buffer &key (focus t))
  (unless (eq buffer (pane-buffer view))
    (close-find view))
  (let ((stack (pane-view-entry-stack view))
        ;; A pane that comes back to its directory from a text or another
        ;; page lists it again, since what was on disk changed while it was
        ;; not shown, which only the buffer was told of.
        (changed (and (eq (buffer-kind buffer) :directory)
                      (not (eq buffer (pane-buffer view))))))
    (cond ((eq (buffer-kind buffer) :directory)
           (setf (pane-directory view) buffer
                 (pane-buffer view) buffer
                 (stack-visible-child-name stack)
                 (string-downcase
                  (symbol-name (pane-mode view))))
           (when changed
             (show-browser view)))
          (t
           (when (and (eq (buffer-kind buffer) :scribe)
                      (gethash buffer (pane-editors view))
                      (not (scribe-page-current-p view)))
             ;; The page lists what was visited last, so it is made
             ;; again when that has changed, and kept when not, which
             ;; keeps it from being drawn again for nothing.
             (stack-remove stack
                           (stack-get-child-by-name stack
                                                    (page-name buffer)))
             (remhash buffer (pane-editors view)))
           (when (and (typep buffer 'dired-splash)
                      (gethash buffer (pane-editors view)))
             ;; The page lists the places visited last and the
             ;; bookmarks, so it is made again each time it is shown.
             (stack-remove stack
                           (stack-get-child-by-name stack
                                                    (page-name buffer)))
             (remhash buffer (pane-editors view)))
           (ensure-editor view buffer)
           (setf (pane-buffer view) buffer
                 (stack-visible-child-name stack) (page-name buffer))))
    (fit-minibuffer view)
    (when focus
      (focus-entries view)
      (when (pane-frame view)
        (pane-selected (pane-frame view))))
    (refresh-status-line view)))

(defmethod forget-editor ((view pane-view) buffer)
  (let ((editor (gethash buffer (pane-editors view))))
    (cond ((null editor))
          ((member (buffer-kind buffer) '(:preview :viewer :diff :result))
           (stack-remove (pane-view-entry-stack view) editor)
           (remhash buffer (pane-editors view)))
          (t
           (stack-remove (pane-view-entry-stack view)
                         (let ((slicing (slicing-of (sbuf-of editor))))
                           (or (and slicing (slicing-box slicing))
                               (widget-parent editor))))
           (remhash buffer (pane-editors view))
           (let ((state (editor-state editor)))
             (when state
               (forget-editor-state editor)
               (close-editor state)))))))


;;; Files

(defun record-said (view kind text)
  "Keep what was said on the status line of VIEW in the messages, tagged
with its KIND, [echo] or [alert], and show it: an alert is a notice,
which the status line shows over its bell, and an echo is what the status line
shows in its echo segment. Not kept is the keys of a prefix that are
waited on, which end in -, nor an empty line."
  (when (and (plusp (length text))
             (not (pending-text-p text)))
    (log-message (the-messages-buffer)
                 (format nil "[~(~A~)] ~A" kind text))
    (ecase kind
      (:alert (note-notice text))
      (:echo (note-echo text))))
  (refresh-status-line view))

(pushnew 'record-said *said-functions*)

(pushnew 'refresh-editor-settings
         *config-loaded-functions*)
(pushnew 'refresh-editor-settings yogi/workbench/editor:*editors-refresh-functions*)
