(defpackage :yogi/view/gtk/listing
  (:use :cl)
  (:import-from :gtk
                #:+list-scroll-flags-none+
                #:+justification-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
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
                #:make-gesture-click
                #:make-image
                #:make-label
                #:make-list-view
                #:make-signal-list-item-factory
                #:make-single-selection
                #:make-string-list
                #:single-selection-selected
                #:string-object-string
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-first-child
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-name
                #:widget-next-sibling
                #:widget-remove-css-class)
  (:import-from :yogi/core/files
                #:entry
                #:entry-directory-p
                #:entry-kind
                #:entry-mtime
                #:entry-name
                #:entry-path
                #:entry-size)
  (:import-from :yogi/core/dired
                #:cached-thumbnail
                #:request-thumbnail
                #:thumbnail-kind)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/dired
                #:format-mtime
                #:human-size)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:directory-location
                #:entry-marked-p
                #:open-entry)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-open
                #:browser-view-directory
                #:browser-view-bound
                #:browser-view-by-name
                #:browser-view-entries
                #:browser-view-list-location
                #:browser-view-entry-stack
                #:browser-view-grid-view
                #:browser-view-list-view
                #:browser-view-listing-p
                #:browser-view-mode
                #:browser-view-selection
                #:focus-entries
                #:refresh-echo
                #:show-context-menu)
  (:export #:entry-icon-name
           #:make-icon-size-controls
           #:entry-size-text
           #:entry-mtime-text
           #:make-entry-list
           #:make-entry-grid
           #:set-view-mode
           #:toggle-view-mode
           #:show-entries
           #:refresh-marks
           #:entry-at-point
           #:point-on
           #:move-point)
  (:documentation "The list of entries in a directory: how a row looks and
what opening one does. Define methods on ENTRY-ICON-NAME to change how
entries look. A marked entry has a row of its own color. The point is
the row that is selected, and is where marks and commands go. Clicking
a row with the right button selects it and pops up its context menu.

The same entries can be shown as a grid of thumbnails, in place of the
list: a view is in one of two modes, :LIST or :GRID, which the pane
keeps for itself. Both show one selection model, so the point is the
same in either."))

(in-package :yogi/view/gtk/listing)


;;; Code:

(define-setting :list-icon-size 40
  :type '(integer 16 96)
  :documentation "The side, in pixels, that the icon of a row of the list
is shown at.")

(define-setting :grid-icon-size 96
  :type '(integer 48 256)
  :documentation "The side, in pixels, that the icon of a cell of the grid
is shown at.")

(defun thumbnail-size (icon-size)
  "Return the side of the thumbnails to make for icons of ICON-SIZE: twice
that, so they stay sharp on a screen of a higher density."
  (* 2 icon-size))

(defconstant +ellipsize-middle+ 2
  "The value of PangoEllipsizeMode that cuts a text short in the middle,
which cl-gtk4 has no name for.")


(defgeneric entry-icon-name (entry)
  (:documentation "Return the name, in the icon theme, of the icon that
stands for ENTRY. Define a method to give some entries another icon."))

(defmethod entry-icon-name ((entry entry))
  (ecase (entry-kind entry)
    (:directory "folder-symbolic")
    (:file "text-x-generic-symbolic")
    (:other "dialog-question-symbolic")))

(defun entry-size-text (entry)
  "Return the size of ENTRY as shown in the list. A directory has none."
  (if (entry-directory-p entry)
      ""
      (human-size (entry-size entry))))

(defun entry-mtime-text (entry)
  "Return the time ENTRY was last changed, as shown in the list."
  (format-mtime (entry-mtime entry)))

(defun make-row ()
  "Return a new, empty row for the list: an icon, then labels for the
name, the size and the time of the last change."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 12))
        (icon (make-image))
        (name (make-label :str ""))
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
    (dolist (child (list icon name size time))
      (box-append row child))
    row))

(defun row-children (row)
  "Return the widgets inside ROW, first to last."
  (loop :for child := (widget-first-child row)
          :then (widget-next-sibling child)
        :while child
        :collect child))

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
  (destructuring-bind (icon name size time) (row-children row)
    (let ((icon (gobj:coerce icon 'gtk:image)))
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
        (name (make-label :str "")))
    (setf (widget-margin-start cell) 8
          (widget-margin-end cell) 8
          (widget-margin-top cell) 8
          (widget-margin-bottom cell) 8
          (image-pixel-size icon) (setting :grid-icon-size)
          (label-ellipsize name) +ellipsize-middle+
          (label-max-width-chars name) 14
          (label-justify name) +justification-center+)
    (box-append cell icon)
    (box-append cell name)
    cell))

(defun fill-cell (cell entry)
  "Show ENTRY in CELL, a cell made by MAKE-CELL, with a thumbnail in
place of the icon when it gets one."
  (destructuring-bind (icon name) (row-children cell)
    (let ((icon (gobj:coerce icon 'gtk:image)))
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
    (and place (< place (length (browser-view-entries view))) place)))

(defun set-point (view place)
  "Select the row at PLACE in the list of VIEW, and scroll to it if it is
out of sight."
  (setf (single-selection-selected (selection view)) place)
  (ignore-errors
   (if (eq (browser-view-mode view) :grid)
       (grid-view-scroll-to (browser-view-grid-view view) place
                            +list-scroll-flags-none+ nil)
       (list-view-scroll-to (browser-view-list-view view) place
                            +list-scroll-flags-none+ nil))))

(defun entry-at-point (view)
  "Return the entry in the selected row of VIEW, or NIL when there is
none."
  (let ((place (point view)))
    (and place (aref (browser-view-entries view) place))))

(defun point-on (view entry)
  "Select the row of ENTRY in VIEW, if it has one."
  (let ((place (position (entry-path entry) (browser-view-entries view)
                         :key #'entry-path :test #'string=)))
    (when place
      (set-point view place))))

(defun move-point (view delta)
  "Select the row DELTA rows from the selected one in VIEW, or the first
or last if that is further than the list goes."
  (let ((count (length (browser-view-entries view))))
    (when (plusp count)
      (set-point view (max 0 (min (1- count)
                                  (+ (or (point view) -1) delta)))))))

(defun show-mark (row marked-p)
  "Give ROW the color of a marked entry if MARKED-P, else the plain one."
  (if marked-p
      (widget-add-css-class row "marked")
      (widget-remove-css-class row "marked")))

(defun refresh-marks (view)
  "Show which entries are marked in the rows that are on screen of VIEW,
without making the list again, so nothing moves."
  (let ((browser (browser-view-directory view)))
    (maphash (lambda (name row)
               (let ((entry (gethash name (browser-view-by-name view))))
                 (when entry
                   (show-mark row (entry-marked-p browser entry)))))
             (browser-view-bound view))))

(defun empty-selection ()
  "Return a selection model with nothing in it, for the widget that is
not shown."
  (make-single-selection :model (make-string-list :strings '())))

(defun attach-selection (view)
  "Give the selection model of VIEW to the list or the grid, whichever is
shown, and an empty one to the other, so only one of them makes rows."
  (let ((selection (browser-view-selection view)))
    (if (eq (browser-view-mode view) :grid)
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
  (setf (browser-view-mode view) mode)
  (when (browser-view-listing-p view)
    (setf (stack-visible-child-name (browser-view-entry-stack view))
          (string-downcase (symbol-name mode))))
  (clrhash (browser-view-bound view))
  (when (browser-view-selection view)
    (attach-selection view))
  (focus-entries view)
  (let ((place (point view)))
    (when place
      (set-point view place)))
  (refresh-echo view))

(defun toggle-view-mode (view)
  "Show the entries of VIEW as a grid if it shows a list, and as a list if
it shows a grid. Return the new mode."
  (set-view-mode view (if (eq (browser-view-mode view) :grid)
                          :list
                          :grid))
  (browser-view-mode view))

(defun show-entries (view)
  "Show the entries of the browser of VIEW in its list, and remember them
by place and by name for the rows. When it is the same directory as the
last time, the selected row stays where it was."
  (let* ((browser (browser-view-directory view))
         (entries (directory-entries browser))
         (location (directory-location browser))
         (by-name (make-hash-table :test #'equal))
         (old (and (equal location (browser-view-list-location view))
                   (point view))))
    (dolist (entry entries)
      (setf (gethash (entry-name entry) by-name) entry))
    (clrhash (browser-view-bound view))
    (setf (browser-view-entries view) (coerce entries 'vector)
          (browser-view-by-name view) by-name
          (browser-view-list-location view) location
          (browser-view-selection view)
          (make-single-selection
           :model (make-string-list :strings (mapcar #'entry-name entries))))
    (connect (browser-view-selection view) "selection-changed"
             (lambda (model position count)
               (declare (ignore model position count))
               (refresh-echo view)))
    (attach-selection view)
    (when (and old entries)
      (set-point view (min old (1- (length entries)))))))

(defun connect-context-click (view row)
  "Make a click with the right button on ROW, a row of the list of VIEW,
select the entry that it shows and ask for its context menu."
  (let ((gesture (make-gesture-click)))
    (setf (gesture-single-button gesture) 3)
    (connect gesture "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture presses))
               (let ((entry (find (widget-name row)
                                  (browser-view-entries view)
                                  :key #'entry-path :test #'string=)))
                 (when entry
                   (point-on view entry)
                   (show-context-menu view entry row x y)))))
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
                 (setf (list-item-child item) child))))
    (connect factory "bind"
             (lambda (factory item)
               (declare (ignore factory))
               (let ((entry (gethash
                             (string-object-string
                              (gobj:coerce (list-item-item item)
                                           'gtk:string-object))
                             (browser-view-by-name view))))
                 (when entry
                   (let ((child (gobj:coerce (list-item-child item)
                                             'gtk:box)))
                     (funcall fill-child child entry)
                     (show-mark child
                                (entry-marked-p
                                 (browser-view-directory view) entry))
                     (setf (gethash (entry-name entry)
                                    (browser-view-bound view))
                           child))))))
    (connect factory "unbind"
             (lambda (factory item)
               (declare (ignore factory))
               (remhash (string-object-string
                         (gobj:coerce (list-item-item item)
                                      'gtk:string-object))
                        (browser-view-bound view))))
    factory))

(defun connect-open (view widget)
  "Make the activation of an entry of WIDGET, the list or the grid of
VIEW, which is a double click or the enter key, open the entry."
  (connect widget "activate"
           (lambda (widget position)
             (declare (ignore widget))
             (let ((entries (browser-view-entries view)))
               (when (< position (length entries))
                 (act-open view (aref entries position)))))))

(defvar *listed-views* '()
  "The views that have a list and a grid, to show again when the size of
the icons changes.")

(defun apply-icon-sizes ()
  "Show again the rows and the cells that are on screen in every view, so
that they have the sizes of the icons that the settings give."
  (dolist (view *listed-views*)
    (let ((fill (if (eq (browser-view-mode view) :grid)
                    #'fill-cell
                    #'fill-row)))
      (maphash (lambda (name child)
                 (let ((entry (gethash name (browser-view-by-name view))))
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
    grid))
