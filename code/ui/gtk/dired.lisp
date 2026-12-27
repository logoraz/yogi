(defpackage :yogi/ui/gtk/dired
  (:use :cl)
  (:import-from :yogi/workbench/window
                #:act
                #:act-open
                #:entry-at-point
                #:focus-entries
                #:move-point
                #:move-row
                #:pane-by-name
                #:pane-directory
                #:pane-entries
                #:pane-list-location
                #:pane-listing-p
                #:pane-mode
                #:refresh-echelon
                #:refresh-listing
                #:refresh-marks
                #:resolve-view
                #:show-background-menu
                #:show-context-menu
                #:start-inline-edit
                #:toggle-view-mode)
  (:import-from :yogi/workbench/dired
                #:commit-inline-edit
                #:dired-key
                #:entry-icon-name
                #:entry-mtime-text
                #:entry-size-text
                #:anchor-entry
                #:mark-between
                #:set-anchor
                #:thumbnail-size
                #:toggle-mark-at)
  (:import-from :yogi/ui/gtk/location
                #:connect-keys)
  (:import-from :gtk
                #:+propagation-phase-capture+
                #:+list-scroll-flags-none+
                #:+align-center+
                #:+align-start+
                #:+justification-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:editable-position
                #:editable-select-region
                #:editable-text
                #:event-controller-propagation-phase
                #:image-from-file
                #:image-from-icon-name
                #:image-pixel-size
                #:label-text
                #:label-width-chars
                #:label-xalign
                #:gesture-single-button
                #:grid-view-model
                #:grid-view-scroll-to
                #:label-ellipsize
                #:label-justify
                #:label-max-width-chars
                #:make-grid-view
                #:stack-visible-child-name
                #:list-item-child
                #:list-item-item
                #:list-view-model
                #:list-view-scroll-to
                #:make-box
                #:make-entry
                #:make-event-controller-focus
                #:make-gesture-click
                #:make-image
                #:make-label
                #:make-list-view
                #:make-overlay
                #:overlay-add-overlay
                #:overlay-child
                #:make-signal-list-item-factory
                #:make-single-selection
                #:make-string-list
                #:single-selection-selected
                #:string-object-string
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-first-child
                #:widget-halign
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-name
                #:widget-next-sibling
                #:widget-parent
                #:widget-height
                #:widget-remove-controller
                #:widget-remove-css-class
                #:widget-translate-coordinates
                #:widget-valign
                #:widget-visible-p
                #:widget-width)
  (:import-from :yogi/core/files
                #:entry
                #:entry-directory-p
                #:dot-entry-p
                #:entry-kind
                #:entry-link-p
                #:entry-mtime
                #:entry-name
                #:entry-path
                #:entry-size)
  (:import-from :yogi/core/dired
                #:cached-thumbnail
                #:directory-entries
                #:directory-location
                #:entry-arrived-p
                #:entry-flagged-p
                #:entry-marked-p
                #:format-mtime
                #:human-size
                #:open-entry
                #:request-thumbnail
                #:restore-place
                #:thumbnail-kind)
  (:import-from :yogi/core/buffer
                #:buffer-busy-p)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-bound
                #:browser-view-create-row
                #:browser-view-edit
                #:browser-view-entry-stack
                #:browser-view-grid-view
                #:browser-view-list-view
                #:browser-view-monitor
                #:browser-view-pane
                #:browser-view-selection
                #:browser-view-stale)
  (:export #:connect-dired-keys
           #:make-icon-size-controls
           #:make-entry-list
           #:make-entry-grid
           #:make-create-row
           #:select-name
           #:watch-outside-clicks
           #:set-view-mode
           #:show-entries
           #:point-on)
  (:documentation "Directory listings in GTK: the keys of dired, and the rows
and the grid of a listing.

The keys of dired, which are in YOGI/WORKBENCH/DIRED, in a
GTK window.

The list of entries in a directory: how a row looks and
what opening one does. Define methods on ENTRY-ICON-NAME to change how
entries look. A marked entry has a row of its own color. The point is
the row that is selected, and is where marks and commands go. Clicking
a row with the right button selects it and pops up its context menu.

The same entries can be shown as a grid of thumbnails, in place of the
list: a view is in one of two modes, :LIST or :GRID, which the pane
keeps for itself. Both show one selection model, so the point is the
same in either."))

(in-package :yogi/ui/gtk/dired)


;;; Code:

(defun connect-dired-keys (source window)
  "Make the keys of YOGI/WORKBENCH/DIRED work in WINDOW for the view that
SOURCE stands for, except while the location is being typed or a question
is open."
  (connect-keys window
                (lambda (keyval state)
                  (dired-key (resolve-view source) keyval state))))


;;; Listing

(defconstant +ellipsize-middle+ 2
  "The value of PangoEllipsizeMode that cuts a text short in the middle,
which cl-gtk4 has no name for.")


(defun make-editor ()
  "Return the text entry that takes the place of a name while it is
renamed, which is hidden until then."
  (let ((editor (make-entry)))
    (setf (widget-visible-p editor) nil
          (widget-hexpand-p editor) t)
    (widget-add-css-class editor "inline-edit")
    editor))

(defun make-icon-slot (icon)
  "Return what holds ICON, the icon of an entry, in a row or a cell: an
overlay with a round badge at the corner of the icon, which is a check
when the entry is marked and a cross when it is flagged for deletion, and
is not seen otherwise."
  (let ((slot (make-overlay))
        (badge (make-box :orientation +orientation-horizontal+
                         :spacing 0))
        (glyph (make-image :icon-name "yogi-check-symbolic")))
    (setf (image-pixel-size glyph) 10
          (widget-halign badge) +align-start+
          (widget-valign badge) +align-start+
          (widget-halign slot) +align-center+
          (overlay-child slot) icon)
    (widget-add-css-class badge "mark-badge")
    (box-append badge glyph)
    (overlay-add-overlay slot badge)
    slot))

(defun make-row ()
  "Return a new, empty row for the list: an icon, then labels for the
name, the size and the time of the last change, and, hidden, an entry to
rename it in."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 12))
        (icon (make-image))
        (name (make-label :str ""))
        (editor (make-editor))
        (size (make-label :str ""))
        (time (make-label :str "")))
    (setf (widget-margin-start row) 12
          (widget-margin-end row) 12
          (widget-margin-top row) 6
          (widget-margin-bottom row) 6
          (widget-hexpand-p name) t
          (label-xalign name) 0.0
          (label-xalign size) 1.0
          (label-width-chars size) 9
          (label-width-chars time) 16
          (image-pixel-size icon) (setting :list-icon-size))
    (widget-add-css-class size "dim-label")
    (widget-add-css-class time "dim-label")
    (dolist (child (list (make-icon-slot icon) name editor size time))
      (box-append row child))
    row))

(defun row-children (row)
  "Return the widgets inside ROW, a row or a cell, first to last, with the
icon itself, and not the slot that holds it, as the first."
  (let ((children (loop :for child := (widget-first-child row)
                          :then (widget-next-sibling child)
                        :while child
                        :collect child)))
    (when children
      (setf (first children)
            (overlay-child (gobj:coerce (first children) 'gtk:overlay))))
    children))

(defun badge-glyph (row)
  "Return the image in the badge of the icon of ROW, a row or a cell."
  (let* ((slot (gobj:coerce (widget-first-child row) 'gtk:overlay))
         (badge (widget-next-sibling (widget-first-child slot))))
    (gobj:coerce (widget-first-child badge) 'gtk:image)))

(defun hide-editor (name editor)
  "Show the label NAME of a row or a cell, and hide EDITOR, the entry
that renames it, as a row that is shown again has no edit going on."
  (setf (widget-visible-p name) t
        (widget-visible-p editor) nil))

(defun show-thumbnail (row icon entry size)
  "Put the thumbnail of ENTRY, made at SIZE, in ICON, in ROW, when it gets
one. One that is not made yet is made in the background, and shown when
it is done, if ROW still shows ENTRY by then, since a list reuses its
rows."
  (when (thumbnail-kind entry)
    (let ((path (entry-path entry))
          (thumbnail (cached-thumbnail entry size)))
      (if thumbnail
          (setf (image-from-file icon) thumbnail)
          (request-thumbnail
           entry size
           (lambda (thumbnail)
             (when thumbnail
               (glib:idle-add
                (lambda ()
                  (when (string= (widget-name row) path)
                    (setf (image-from-file icon) thumbnail))
                  nil)))))))))

(defun fill-row (row entry)
  "Show ENTRY in ROW, a row made by MAKE-ROW. The icon of a directory
has the folder-icon class, so the style can color it."
  (destructuring-bind (icon name editor size time) (row-children row)
    (let ((icon (gobj:coerce icon 'gtk:image)))
      (hide-editor name editor)
      (setf (widget-name row) (entry-path entry)
            (image-from-icon-name icon) (entry-icon-name entry)
            (label-text (gobj:coerce name 'gtk:label))
            (entry-name entry)
            (label-text (gobj:coerce size 'gtk:label))
            (entry-size-text entry)
            (label-text (gobj:coerce time 'gtk:label))
            (entry-mtime-text entry))
      (if (entry-directory-p entry)
          (widget-add-css-class icon "folder-icon")
          (widget-remove-css-class icon "folder-icon"))
      (setf (image-pixel-size icon) (setting :list-icon-size))
      (show-thumbnail row icon entry
                      (thumbnail-size (setting :list-icon-size))))))

(defun make-cell ()
  "Return a new, empty cell for the grid: an icon, and under it the name."
  (let ((cell (make-box :orientation +orientation-vertical+ :spacing 6))
        (icon (make-image))
        (name (make-label :str ""))
        (editor (make-editor)))
    (setf (widget-margin-start cell) 8
          (widget-margin-end cell) 8
          (widget-margin-top cell) 8
          (widget-margin-bottom cell) 8
          (image-pixel-size icon) (setting :grid-icon-size)
          (label-ellipsize name) +ellipsize-middle+
          (label-max-width-chars name) 14
          (label-justify name) +justification-center+)
    (box-append cell (make-icon-slot icon))
    (box-append cell name)
    (box-append cell editor)
    cell))

(defun fill-cell (cell entry)
  "Show ENTRY in CELL, a cell made by MAKE-CELL, with a thumbnail in
place of the icon when it gets one."
  (destructuring-bind (icon name editor) (row-children cell)
    (let ((icon (gobj:coerce icon 'gtk:image)))
      (hide-editor name editor)
      (setf (widget-name cell) (entry-path entry)
            (image-from-icon-name icon) (entry-icon-name entry)
            (label-text (gobj:coerce name 'gtk:label)) (entry-name entry))
      (if (entry-directory-p entry)
          (widget-add-css-class icon "folder-icon")
          (widget-remove-css-class icon "folder-icon"))
      (setf (image-pixel-size icon) (setting :grid-icon-size))
      (show-thumbnail cell icon entry
                      (thumbnail-size (setting :grid-icon-size))))))

(defun selection (view)
  "Return the selection model of the entries of VIEW, which is the same
whether it shows them as a list or as a grid."
  (browser-view-selection view))

(defun point (view)
  "Return the place in the list of the selected row of VIEW, or NIL when
no row is selected."
  (let ((place (and (selection view)
                    (single-selection-selected (selection view)))))
    (and place (< place (length (pane-entries view))) place)))

(defun set-point (view place)
  "Select the row at PLACE in the list of VIEW, and scroll to it if it is
out of sight."
  (setf (single-selection-selected (selection view)) place)
  (ignore-errors
   (if (eq (pane-mode view) :grid)
       (grid-view-scroll-to (browser-view-grid-view view) place
                            +list-scroll-flags-none+ nil)
       (list-view-scroll-to (browser-view-list-view view) place
                            +list-scroll-flags-none+ nil))))

(defmethod entry-at-point ((view browser-view))
  (let ((place (point view)))
    (and place (aref (pane-entries view) place))))

(defun point-on (view entry)
  "Select the row of ENTRY in VIEW, if it has one."
  (let ((place (position (entry-path entry) (pane-entries view)
                         :key #'entry-path :test #'string=)))
    (when place
      (set-point view place))))

(defun grid-columns (view)
  "Return how many entries VIEW has in a row: the number of places across
that its cells that have a place are at when it shows a grid, and one when
it shows a list."
  (let ((across '())
        (grid (browser-view-grid-view view)))
    (when (eq (pane-mode view) :grid)
      (maphash (lambda (name cell)
                 (declare (ignore name))
                 (multiple-value-bind (found x)
                     (widget-translate-coordinates cell grid 0.0d0 0.0d0)
                   (when (and found (plusp (widget-width cell)))
                     (pushnew (round x) across))))
               (browser-view-bound view)))
    (max 1 (length across))))

(defmethod move-row ((view browser-view) rows)
  (let ((columns (grid-columns view))
        (count (length (pane-entries view)))
        (place (point view)))
    (cond ((= columns 1)
           (move-point view rows))
          ((zerop count))
          ((null place)
           (set-point view (if (plusp rows) 0 (1- count))))
          (t
           (let ((target (+ place (* rows columns))))
             (cond ((<= 0 target (1- count))
                    (set-point view target))
                   ((and (plusp rows)
                         (< (floor place columns)
                            (floor (1- count) columns)))
                    (set-point view (1- count)))))))))

(defmethod move-point ((view browser-view) delta)
  (let ((count (length (pane-entries view))))
    (when (plusp count)
      (set-point view (max 0 (min (1- count)
                                  (+ (or (point view) -1) delta)))))))

(defun mark-state (browser entry)
  "Return :MARKED when ENTRY is marked in BROWSER, :FLAGGED when it is
flagged for deletion, :ARRIVED when it was just moved or copied there,
and NIL when it is none of them."
  (cond ((entry-marked-p browser entry) :marked)
        ((entry-flagged-p browser entry) :flagged)
        ((entry-arrived-p browser entry) :arrived)))

(defun show-mark (row state)
  "Show on ROW, a row or a cell, the STATE of its entry, as MARK-STATE has
it: the tint of the state, and a badge with a check, a cross or an arrow,
or the plain row for NIL."
  (if (eq state :marked)
      (widget-add-css-class row "marked")
      (widget-remove-css-class row "marked"))
  (if (eq state :flagged)
      (widget-add-css-class row "flagged")
      (widget-remove-css-class row "flagged"))
  (if (eq state :arrived)
      (widget-add-css-class row "arrived")
      (widget-remove-css-class row "arrived"))
  (when state
    (setf (image-from-icon-name (badge-glyph row))
          (ecase state
            (:marked "yogi-check-symbolic")
            (:flagged "yogi-cross-symbolic")
            (:arrived "yogi-arrow-down-symbolic")))))

(defmethod refresh-marks ((view browser-view))
  (let ((browser (pane-directory view)))
    (maphash (lambda (name row)
               (let ((entry (gethash name (pane-by-name view))))
                 (when entry
                   (show-mark row (mark-state browser entry)))))
             (browser-view-bound view))))

(defun empty-selection ()
  "Return a selection model with nothing in it, for the widget that is
not shown."
  (make-single-selection :model (make-string-list :strings '())))

(defun attach-selection (view)
  "Give the selection model of VIEW to the list or the grid, whichever is
shown, and an empty one to the other, so only one of them makes rows."
  (let ((selection (browser-view-selection view)))
    (if (eq (pane-mode view) :grid)
        (setf (list-view-model (browser-view-list-view view))
              (empty-selection)
              (grid-view-model (browser-view-grid-view view))
              selection)
        (setf (grid-view-model (browser-view-grid-view view))
              (empty-selection)
              (list-view-model (browser-view-list-view view))
              selection))))

(defun set-view-mode (view mode)
  "Show the entries of VIEW as MODE, :LIST or :GRID, with the same
entry selected, and give the focus to them."
  (check-type mode (member :list :grid))
  (setf (pane-mode view) mode)
  (when (pane-listing-p view)
    (setf (stack-visible-child-name (browser-view-entry-stack view))
          (string-downcase (symbol-name mode))))
  (clrhash (browser-view-bound view))
  (when (browser-view-selection view)
    (attach-selection view))
  (focus-entries view)
  (let ((place (point view)))
    (when place
      (set-point view place)))
  (refresh-echelon view))

(defmethod toggle-view-mode ((view browser-view))
  (set-view-mode view (if (eq (pane-mode view) :grid)
                          :list
                          :grid))
  (pane-mode view))

(defparameter *directory-settle* 300
  "How many milliseconds without a change on disk it takes before the
directory that is shown is listed again, so that a burst of changes is one
listing.")

(defun cancel-follow (view)
  "Stop watching the directory that VIEW shows."
  (let ((follow (browser-view-monitor view)))
    (when follow
      (ignore-errors (gir:invoke ((second follow) 'cancel)))
      (setf (browser-view-monitor view) nil))))

(defun flush-stale (view)
  "List the directory of VIEW again if it changed on disk and that was not
done yet, unless a name is being typed in its listing, which a new list
would take away, or it is being listed already, which will be the newest."
  (when (and (browser-view-stale view)
             (not (browser-view-edit view))
             (not (buffer-busy-p (pane-directory view))))
    (setf (browser-view-stale view) nil)
    (refresh-listing view)))

(defun follow-directory (view)
  "Have VIEW list its directory again soon after it changes on disk, which
it is watched for as long as it is shown, and is watched again when it is
another directory. Then do what was waiting for the pane to be free."
  (let ((location (directory-location (pane-directory view)))
        (follow (browser-view-monitor view)))
    (unless (and follow (equal (first follow) location))
      (unless follow
        (when (browser-view-pane view)
          (connect (browser-view-pane view) "destroy"
                   (lambda (widget)
                     (declare (ignore widget))
                     (cancel-follow view)))))
      (cancel-follow view)
      (ignore-errors
       (let* ((file (gio:file-new-for-path location))
              (monitor (gir:invoke (file 'monitor-directory) 0 nil))
              (epoch 0))
         (connect monitor "changed"
                  (lambda (monitor file other type)
                    (declare (ignore monitor file other))
                    ;; Not those of the program that is told when it
                    ;; is about to be unmounted.
                    (when (member type '(0 1 2 3 4 8 9 10))
                      (let ((mine (incf epoch)))
                        (glib:timeout-add
                         *directory-settle*
                         (lambda ()
                           (when (= mine epoch)
                             (setf (browser-view-stale view) t)
                             (flush-stale view))
                           nil))))))
         (setf (browser-view-monitor view) (list location monitor)))))
    (flush-stale view)))

(defun same-listing-p (view entries location)
  "Return true when VIEW already shows ENTRIES of LOCATION: the same
entries, in the same order, each with the same kind, size and time."
  (let ((shown (pane-entries view)))
    (and (browser-view-selection view)
         (equal location (pane-list-location view))
         (= (length shown) (length entries))
         (every (lambda (old new)
                  (and (string= (entry-path old) (entry-path new))
                       (eq (entry-kind old) (entry-kind new))
                       (eql (entry-size old) (entry-size new))
                       (eql (entry-mtime old) (entry-mtime new))
                       (eq (entry-link-p old) (entry-link-p new))))
                shown entries))))

(defun show-entries (view)
  "Show the entries of the browser of VIEW in its list, and remember them
by place and by name for the rows. When it is the same directory as the
last time, the selected row stays on the entry it was on, as long as that
is still listed, and goes to the place it was at when not. The directory is
watched, so that it is listed again when it changes on disk."
  (let* ((browser (pane-directory view))
         (entries (directory-entries browser))
         (location (directory-location browser))
         (by-name (make-hash-table :test #'equal))
         (old (and (equal location (pane-list-location view))
                   (point view)))
         (old-name (and old
                        (< old (length (pane-entries view)))
                        (entry-name (aref (pane-entries view) old)))))
    (dolist (entry entries)
      (setf (gethash (entry-name entry) by-name) entry))
    (when (same-listing-p view entries location)
      ;; Nothing changed on disk for this pane, so the rows stay as they
      ;; are; making them again only makes the pane flicker.
      (setf (pane-entries view) (coerce entries 'vector)
            (pane-by-name view) by-name)
      (refresh-marks view)
      (return-from show-entries nil))
    (clrhash (browser-view-bound view))
    (setf (pane-entries view) (coerce entries 'vector)
          (pane-by-name view) by-name
          (pane-list-location view) location
          (browser-view-selection view)
          (make-single-selection
           :model (make-string-list :strings (mapcar #'entry-name entries))))
    (connect (browser-view-selection view) "selection-changed"
             (lambda (model position count)
               (declare (ignore model position count))
               (refresh-echelon view)))
    (attach-selection view)
    (cond ((and old entries)
           (set-point view (restore-place entries old-name old)))
          (entries
           ;; A new place starts on its first file, below . and .., which
           ;; are in sight at the top, so there is nothing to scroll to.
           (setf (single-selection-selected (selection view))
                 (or (position-if-not #'dot-entry-p entries) 0))))
    (follow-directory view)))

;;; Inline Edit

(defun toplevel (widget)
  "Return the widget at the top of the widgets that WIDGET is in, which
is the window, or WIDGET itself when it is in none."
  (loop :for parent := (widget-parent widget)
        :while parent
        :do (setf widget parent))
  widget)

(defun watch-outside-clicks (editor function)
  "Call FUNCTION, with no arguments, once, at the first click with any
button anywhere in the window of EDITOR but on EDITOR itself, before the
widget that is clicked sees it, and go on with the click. Return a
function that stops the watch, which does no harm after it stopped."
  (let ((root (toplevel editor))
        (gesture (make-gesture-click))
        (done nil))
    (flet ((stop ()
             (unless done
               (setf done t)
               (widget-remove-controller root gesture))))
      (setf (gesture-single-button gesture) 0
            (event-controller-propagation-phase gesture)
            +propagation-phase-capture+)
      (connect gesture "pressed"
               (lambda (gesture presses x y)
                 (declare (ignore gesture presses))
                 (multiple-value-bind (found at-x at-y)
                     (widget-translate-coordinates root editor x y)
                   (unless (and found
                                (<= 0 at-x (widget-width editor))
                                (<= 0 at-y (widget-height editor)))
                     (stop)
                     (funcall function)))))
      (widget-add-controller root gesture)
      #'stop)))

(defun end-edit (view)
  "Stop the edit going on in the listing of VIEW, if there is one, hide
what it showed and give the focus back to the entries. Return what the edit
was, (KIND ENTRY WIDGET STOP), or NIL."
  (let ((edit (browser-view-edit view)))
    (when edit
      (setf (browser-view-edit view) nil)
      (when (fourth edit)
        (funcall (fourth edit)))
      (if (eq (first edit) :rename)
          (let ((row (widget-parent (third edit))))
            (when row
              (destructuring-bind (icon name editor &rest more)
                  (row-children row)
                (declare (ignore icon more))
                (hide-editor name editor))))
          (setf (widget-visible-p (first (browser-view-create-row view)))
                nil))
      (focus-entries view)
      (flush-stale view)
      edit)))

(defun finish-edit (view text)
  "End the edit going on in VIEW and do what the name TEXT asks for."
  (let ((edit (end-edit view)))
    (when edit
      (commit-inline-edit view (first edit) (second edit) text))))

(defun connect-editor (view editor)
  "Make EDITOR, an entry of a row or of the row for a new name in VIEW,
take its text when Enter is pressed and give it up when Escape is, or when
the focus leaves it."
  (let ((focus (make-event-controller-focus)))
    (connect editor "activate"
             (lambda (editor)
               (finish-edit view (editable-text editor))))
    (connect-keys editor
                  (lambda (keyval state)
                    (declare (ignore state))
                    (when (= keyval 65307)
                      (end-edit view)
                      t)))
    (connect focus "leave"
             (lambda (controller)
               (declare (ignore controller))
               (end-edit view)))
    (widget-add-controller editor focus)))

(defun make-create-row (view)
  "Return the row for a new file or directory, which is hidden until one
is made: an icon and a text entry. It is kept in the view."
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 12))
         (icon (make-image))
         (editor (make-entry)))
    (setf (widget-margin-start box) 12
          (widget-margin-end box) 12
          (widget-margin-top box) 6
          (widget-margin-bottom box) 6
          (widget-hexpand-p editor) t
          (widget-visible-p box) nil
          (image-pixel-size icon) (setting :list-icon-size))
    (widget-add-css-class editor "inline-edit")
    (box-append box icon)
    (box-append box editor)
    (connect-editor view editor)
    (setf (browser-view-create-row view) (list box icon editor))
    box))

(defun focus-editor (editor &optional text)
  "Give the focus to EDITOR once the window is drawn again, as it was
only now shown. Then select in it the part of the file name TEXT before
the extension, when TEXT is given, as the focus selects all of it."
  (glib:idle-add (lambda ()
                   (widget-grab-focus editor)
                   (when text
                     (select-name editor text))
                   nil)))

(defun select-name (editor text)
  "Select in EDITOR, which holds the file name TEXT, the part of it before
the extension."
  (let ((dot (position #\. text :from-end t)))
    (editable-select-region editor 0 (if (and dot (plusp dot))
                                         dot
                                         -1))))

(defun start-rename (view entry)
  "Show the name of ENTRY in its row as an entry, and take the focus to
it. Return true, or NIL when the row is not on screen."
  (let ((row (gethash (entry-name entry) (browser-view-bound view))))
    (when row
      (destructuring-bind (icon name editor &rest more) (row-children row)
        (declare (ignore icon more))
        (let ((editor (gobj:coerce editor 'gtk:entry)))
          (setf (widget-visible-p name) nil
                (editable-text editor) (entry-name entry)
                (widget-visible-p editor) t
                (browser-view-edit view)
                (list :rename entry editor
                      (watch-outside-clicks
                       editor (lambda () (end-edit view)))))
          (focus-editor editor (entry-name entry))
          t)))))

(defun start-create (view kind)
  "Show the row for a new file, or directory when KIND is
:MAKE-DIRECTORY, above the listing, and take the focus to its entry."
  (destructuring-bind (box icon editor) (browser-view-create-row view)
    (setf (image-from-icon-name icon)
          (if (eq kind :make-directory)
              "folder-symbolic"
              "text-x-generic-symbolic")
          (editable-text editor) ""
          (widget-visible-p box) t
          (browser-view-edit view)
          (list kind nil editor
                (watch-outside-clicks
                 editor (lambda () (end-edit view)))))
    (focus-editor editor)
    t))

(defmethod start-inline-edit ((view browser-view) kind entry)
  (unless (browser-view-edit view)
    (case kind
      (:rename (and entry (pane-listing-p view) (start-rename view entry)))
      ((:make-file :make-directory)
       (and (pane-listing-p view) (start-create view kind))))))


(defvar *row-clicked* nil
  "The view whose row got the right click that is being handled, so that
the listing under it knows that the click was not on empty space.")

(defun connect-background-click (view widget)
  "Make a click with the right button on the empty part of WIDGET, the
listing of VIEW, ask for the menu of the directory. A click on a row is
handled by the row, which says so in *ROW-CLICKED* first, as the click
reaches the row before it reaches WIDGET."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 3)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses))
               (if (eq *row-clicked* view)
                   (setf *row-clicked* nil)
                   (show-background-menu view widget x y))))
    (widget-add-controller widget gesture)))

(defun connect-context-click (view row)
  "Make a click with the right button on ROW, a row of the list of VIEW,
select the entry that it shows and ask for its context menu."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 3)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses))
               (setf *row-clicked* view)
               (let ((entry (find (widget-name row)
                                  (pane-entries view)
                                  :key #'entry-path :test #'string=)))
                 (when entry
                   (point-on view entry)
                   (unless (dot-entry-p entry)
                     (show-context-menu view entry row x y))))))
    (widget-add-controller row gesture)))

(defun connect-select-click (view row)
  "Make a click with the left button on ROW, a row of the list of VIEW,
with Control held, mark or unmark the entry that it shows, and with Shift
held, mark the entries from where the last click was to it. A click with
neither held is left to the list, and only makes where a range starts."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 1
          (event-controller-propagation-phase gesture)
          +propagation-phase-capture+)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore presses x y))
               (let* ((state (gir:invoke
                              (gesture 'get-current-event-state)))
                      (control (if (integerp state)
                                   (logtest state 4)
                                   (member :control-mask state)))
                      (shift (if (integerp state)
                                 (logtest state 1)
                                 (member :shift-mask state)))
                      (entry (find (widget-name row) (pane-entries view)
                                   :key #'entry-path :test #'string=)))
                 (when (and entry (not control) (not shift))
                   (set-anchor view entry))
                 (when (and entry (or control shift))
                   (setf *row-clicked* view)
                   (gir:invoke (gesture 'set-state) 1)
                   (cond (shift
                          (mark-between view (or (anchor-entry view)
                                                 entry)
                                        entry))
                         (t (toggle-mark-at view entry)))
                   (unless shift
                     (set-anchor view entry))
                   (point-on view entry)))))
    (widget-add-controller row gesture)))

(defun make-entry-factory (view make-child fill-child)
  "Return a factory for the rows of a list, or the cells of a grid, of
VIEW. MAKE-CHILD makes an empty one, with no arguments; FILL-CHILD shows
an entry in it, and takes the widget and the entry. A row is made once,
filled when it comes on screen, and remembered by the name of its entry
while it shows it."
  (let ((factory (make-signal-list-item-factory)))
    (connect factory "setup"
             (lambda (factory item)
               (declare (ignore factory))
               (let ((child (funcall make-child)))
                 (connect-context-click view child)
                 (connect-select-click view child)
                 (connect-editor view (third (row-children child)))
                 (setf (list-item-child item) child))))
    (connect factory "bind"
             (lambda (factory item)
               (declare (ignore factory))
               (let ((entry (gethash
                             (string-object-string
                              (gobj:coerce (list-item-item item)
                                           'gtk:string-object))
                             (pane-by-name view))))
                 (when entry
                   (let ((child (gobj:coerce (list-item-child item)
                                             'gtk:box)))
                     (funcall fill-child child entry)
                     (show-mark child
                                (mark-state (pane-directory view)
                                            entry))
                     (setf (gethash (entry-name entry)
                                    (browser-view-bound view))
                           child))))))
    (connect factory "unbind"
             (lambda (factory item)
               (declare (ignore factory))
               (let ((name (string-object-string
                            (gobj:coerce (list-item-item item)
                                         'gtk:string-object)))
                     (child (gobj:coerce (list-item-child item)
                                         'gtk:box)))
                 ;; A new row for NAME may be bound before the old
                 ;; one is unbound, as when the listing is made again;
                 ;; only the row that is going away is forgotten.
                 (when (eq (gethash name (browser-view-bound view))
                           child)
                   (remhash name (browser-view-bound view))))))
    factory))

(defun connect-open (view widget)
  "Make the activation of an entry of WIDGET, the list or the grid of
VIEW, which is a double click or the enter key, open the entry."
  (connect widget "activate"
           (lambda (widget position)
             (declare (ignore widget))
             (let ((entries (pane-entries view)))
               (when (< position (length entries))
                 (act-open view (aref entries position)))))))

(defvar *listed-views* '()
  "The views that have a list and a grid, to show again when the size of
the icons changes.")

(defun apply-icon-sizes ()
  "Show again the rows and the cells that are on screen in every view, so
that they have the sizes of the icons that the settings give."
  (dolist (view *listed-views*)
    (let ((fill (if (eq (pane-mode view) :grid)
                    #'fill-cell
                    #'fill-row)))
      (maphash (lambda (name child)
                 (let ((entry (gethash name (pane-by-name view))))
                   (when entry
                     (funcall fill child entry))))
               (browser-view-bound view)))))

(defun make-icon-size-control (title name low high step)
  "Return a row with the label TITLE and a slider that sets the setting
NAME, from LOW to HIGH by STEP. The icons are shown again as it moves."
  (let* ((row (make-box :orientation +orientation-horizontal+
                        :spacing 12))
         (label (make-label :str title))
         (gtk (gir:require-namespace "Gtk" "4.0"))
         (scale (gir:invoke (gtk "Scale" 'new-with-range) 0
                                (float low 1d0) (float high 1d0)
                                (float step 1d0))))
    (setf (label-xalign label) 0.0
          (widget-margin-start row) 8
          (widget-margin-end row) 8
          (widget-hexpand-p label) t)
    (gir:invoke (scale 'set-value) (float (setting name) 1d0))
    (gir:invoke (scale 'set-draw-value) nil)
    (gir:invoke (scale 'set-size-request) 140 -1)
    (connect scale "value-changed"
             (lambda (scale)
               (let ((value (round (gir:invoke (scale 'get-value)))))
                 (unless (= value (setting name))
                   (setf (setting name) value)
                   (apply-icon-sizes)))))
    (box-append row label)
    (box-append row (gobj:coerce scale 'gtk:widget))
    row))

(defun make-icon-size-controls ()
  "Return the sliders for the size of the icons of the list and of the
grid, one under the other, for the panel of the controls."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 2)))
    (box-append box (make-icon-size-control "List icons" :list-icon-size
                                            16 96 4))
    (box-append box (make-icon-size-control "Grid icons" :grid-icon-size
                                            48 256 16))
    box))

(defun make-entry-list (view)
  "Return the list widget of VIEW. A row is made once, filled with its
entry when it comes on screen, and double clicking or pressing enter on
it opens the entry."
  (let ((list-view (make-list-view
                    :model (empty-selection)
                    :factory (make-entry-factory view #'make-row
                                                 #'fill-row))))
    (connect-open view list-view)
    (connect-background-click view list-view)
    (pushnew view *listed-views*)
    list-view))

(defun make-entry-grid (view)
  "Return the grid widget of VIEW: the same entries as a grid of
thumbnails with their names, which opens an entry as the list does."
  (let ((grid (make-grid-view
               :model (empty-selection)
               :factory (make-entry-factory view #'make-cell
                                            #'fill-cell))))
    (setf (gtk:grid-view-max-columns grid) 12)
    (connect-open view grid)
    (connect-background-click view grid)
    grid))
