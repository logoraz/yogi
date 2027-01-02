(defpackage :yogi/ui/gtk/basket
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-external+
                #:box-append
                #:button-icon-name
                #:connect
                #:editable-text
                #:image-pixel-size
                #:label-text
                #:label-xalign
                #:list-box-get-row-at-index
                #:list-box-row-child
                #:list-box-select-row
                #:list-box-unselect-all
                #:make-box
                #:make-button
                #:make-entry
                #:make-event-controller-focus
                #:make-image
                #:make-label
                #:make-scrolled-window
                #:scrolled-window-child
                #:scrolled-window-policy
                #:stack-visible-child-name
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-valign
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/core/yogit
                #:yogit-basket
                #:update-yogit-count)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-raising-p
                #:basket-shares-room-p
                #:basket-composer
                #:basket-actions
                #:basket-fields
                #:basket-note
                #:basket-note-heading-p
                #:basket-splash
                #:basket-pending
                #:basket-shape
                #:basket-status
                #:basket-badge
                #:basket-status-spans
                #:basket-title
                #:basket-toggled
                #:item-action
                #:item-directory-p
                #:item-name
                #:item-path
                #:nested-basket
                #:notify-basket
                #:row-depth
                #:row-item
                #:bookmarks
                #:bookmarks-member-p
                #:watch-basket)
  (:import-from :yogi/core/rail
                #:rail-entry-basket
                #:rail-entry-name
                #:rail-entry-title)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/workbench/faces
                #:file-icon-name
                #:theme-color)
  (:import-from :yogi/workbench/rows
                #:escape-markup)
  (:import-from :yogi/ui/gtk/dired
                #:select-name
                #:watch-outside-clicks)
  (:import-from :yogi/ui/gtk/watcher
                #:follow-tree
                #:follow-repository)
  (:import-from :yogi/workbench/pane
                #:*sidebar-typing*
                #:pane-directory
                #:pane-buffer
                #:pane-frame)
  (:import-from :yogi/workbench/basket
                #:follow-project
                #:view-bookmarks
                #:create-entry
                #:rename-entry
                #:do-action
                #:fill-page
                #:fill-scheduled
                #:find-page
                #:later
                #:page
                #:page-basket
                #:page-frame
                #:page-rows
                #:register-page
                #:schedule-fill
                #:toggle-bookmark)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view-bookmark-button)
  (:import-from :yogi/ui/gtk/frame
                #:window-frame
                #:frame-focusers
                #:frame-lists
                #:frame-sidebar)
  (:import-from :yogi/workbench/landing
                #:rail-view-of)
  (:import-from :yogi/ui/gtk/keys
                #:cancel-key-p
                #:connect-keys)
  (:import-from :yogi/workbench/frame
                #:*pane-located-functions*
                #:*pane-selected-functions*
                #:rail-focus
                #:rail-focus-hits
                #:rail-focus-field
                #:rail-reveal
                #:rail-current
                #:rail-show
                #:frame-active
                #:frame-rail
                #:frame-toggle)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket
                #:scribe-watched-directories)
  (:import-from :yogi/core/buffers-basket
                #:buffers-basket
                #:watch-members)
  (:import-from :yogi/ui/gtk/basket-page
                #:basket-page
                #:after-make-page
                #:after-fill
                #:page-widget
                #:page-list-box
                #:page-scroller
                #:page-section
                #:page-heading
                #:page-badge
                #:page-show
                #:page-note
                #:page-splash
                #:page-status
                #:page-fields
                #:page-buttons
                #:page-footers
                #:page-members-p
                #:page-sash
                #:page-heights)
  (:import-from :yogi/ui/gtk/basket-widgets
                #:make-action-button
                #:make-section
                #:update-splash
                #:make-note-box
                #:group-open-p)
  (:import-from :yogi/ui/gtk/basket-sections
                #:footer-open-p
                #:section-parts
                #:update-dividers
                #:restore-heights
                #:attach-sash
                #:share-room
                #:update-progress)
  (:import-from :yogi/ui/gtk/basket-rows
                #:fill-rows
                #:make-rows-list)
  (:import-from :yogi/ui/gtk/basket-composer
                #:update-composer
                #:sync-composer)
  (:import-from :yogi/ui/gtk/basket-inputs
                #:reveal-group
                #:field-button
                #:sync-fields
                #:make-query-row
                #:make-mode-row
                #:make-details)
  (:import-from :yogi/ui/gtk/basket-footers
                #:raise-footers
                #:sync-footers
                #:rebuild-footers)
  (:import-from :yogi/ui/gtk/basket-focus
                #:focus-page)
  (:export #:page
           #:page-frame
           #:page-basket
           #:page-rows
           #:find-page
           #:frame-pages
           #:make-sidebar
           #:show-page
           #:fill-page
           #:selected-item
           #:do-action
           #:show-baskets
           #:make-bookmark-button
           #:make-context-button
           #:scribe-of)
  (:documentation "The sidebar, drawn with GTK: the baskets, the project view
and the rail.

The sidebar: each basket of the rail drawn as a page
of it, by its shape. A :LIST is rows, a :TREE rows with children that
open and shut, and :FIELDS the inputs of the basket over a tree. Each item
is drawn by the generic MAKE-ITEM-WIDGET, so a sort of item has its own
look, and what choosing one does is the generic PERFORM-ACTION, so it
has its own meaning. A basket that is nested is a heading over each of
its members.

A click on a row does what its item says. Control+D, or the bookmark
button, puts the current place among the bookmarks, or takes it off.
Control+C o gives the sidebar the focus; there N and Control+N, and P and
Control+P, choose the next row and the one before, Enter does what the
chosen one says, and Escape, or Control+G, gives the focus back to the
pane, as the :BASKET keymap, which every basket inherits, has it.

The Project view of the sidebar, which the lambda in
the rail shows: the files under the root of the project as a tree whose
directories open and shut, as the explorer of VS Code is. A click on a
directory opens or shuts it, and a click on a file edits it in the
active pane. The basket draws it; this adds what is special to a project:
the row where the name of a new file is typed, and the commands.

The root is found from the first file that is opened, as the nearest
directory above it that has a marker of a project, or its own directory
when there is none, and it changes when a file outside of it is
opened. C-x p d opens a directory as the root, C-x p p a project, whose
root is found from the path that is given, and C-x p c closes it. With
no root, the view and the pane say how to begin. A section at the bottom
of the view, which can be shut, always has the ways to begin, the scratch
buffer first, so the project can be changed from it.

The rail down the left of the window, as in VS Code:
at the top the logo of yogi, under it a button for each of the views of
the sidebar, one for each basket on the rail, Dired, Search, Buffers,
Scribe and Extensions, and at the bottom the buttons for the user and for
the settings of yogi. A button of a view shows that view in the sidebar;
the button of the view that is shown hides the sidebar."))

(in-package :yogi/ui/gtk/basket)


;;; Code:

(defun set-status-text (label text spans)
  "Show TEXT in LABEL, with the SPANS, a list of (START END ROLE), in the
color of their role: blue for :MATCHES and orange, as the names of
files are, for :FILES."
  (let ((markup (with-output-to-string (out)
                  (let ((from 0))
                    (loop :for (start end role) :in spans
                          :do (write-string (escape-markup
                                             (subseq text from start))
                                            out)
                              (format out "<span foreground=\"~A\">~A~
</span>"
                                      (if (eq role :matches)
                                          (theme-color :match)
                                          (theme-color :match-file))
                                      (escape-markup (subseq text start end)))
                              (setf from end))
                    (write-string (escape-markup (subseq text from)) out)))))
    (setf (gir:property label "use-markup") t
          (gir:property label "label") markup)))

(defmethod fill-page ((page basket-page))
  (let* ((basket (page-basket page))
         (any (and (not (page-members-p page)) (fill-rows page)))
         (note (basket-note basket)))
    (when (page-members-p page)
      (setf (widget-visible-p (page-scroller page)) nil))
    (when (page-heading page)
      (setf (label-text (page-heading page))
            (string-upcase (if (and note (not any)
                                    (basket-note-heading-p basket))
                               note
                               (basket-title basket)))))
    (when (page-badge page)
      (multiple-value-bind (count active) (basket-badge basket)
        (setf (widget-visible-p (page-badge page)) (and count t))
        (when count
          (setf (label-text (page-badge page)) (princ-to-string count))
          (if active
              (widget-add-css-class (page-badge page) "group-count-active")
              (widget-remove-css-class (page-badge page)
                                       "group-count-active")))))
    (when (page-status page)
      (let ((status (basket-status basket)))
        (set-status-text (page-status page) (or status "")
                         (basket-status-spans basket))
        (setf (widget-visible-p (page-status page)) (and status t))))
    (when (and (page-section page) (null (page-footers page)))
      (setf (widget-visible-p (page-section page)) (or any (and note t))))
    (when (and (page-footers page) (not (page-members-p page))
               (not (eq (basket-shape basket) :fields)))
      (setf (widget-visible-p (page-scroller page)) any)
      (when (page-section page)
        (setf (widget-visible-p (page-section page)) any)))
    (when (page-note page)
      (setf (widget-visible-p (page-note page)) (and (not any) note t)))
    (update-composer page)
    (sync-fields page)
    (sync-composer page)
    (update-progress page)
    (dolist (footer (page-footers page))
      (let ((filled (fill-page footer))
            (open (footer-open-p page footer)))
        (when (page-show footer)
          (funcall (page-show footer)
                   (if (page-members-p page)
                       (and open
                            (or filled
                                (basket-composer (page-basket footer)))
                            t)
                       open)))
        (when (page-members-p page)
          (setf (widget-visible-p (page-widget footer))
                (and (or filled (basket-note (page-basket footer))) t)))
        (setf (widget-vexpand-p (page-widget footer))
              (and (not any) open (not (page-members-p page))
                   (not (eq (basket-shape basket) :fields))
                   (not (gethash footer (page-heights page)))))))
    (when (and (page-members-p page) (basket-shares-room-p basket))
      (when (basket-raising-p basket)
        (raise-footers page))
      (share-room page))
    (update-dividers page)
    (dolist (entry (page-buttons page))
      (setf (widget-visible-p (car entry))
            (and (group-open-p page (cdr entry)) t)))
    (update-splash page (basket-splash basket))
    any))

(defun make-page-content (page)
  "Return what PAGE is drawn in: its list, with the inputs over it for a
basket of fields, and the title, with the buttons of the basket, over
both."
  (let* ((basket (page-basket page))
         (box (make-box :orientation +orientation-vertical+ :spacing 0))
         (scroller (make-rows-list page)))
    (cond
      ((eq (basket-shape basket) :fields)
       (let* ((fields (basket-fields basket))
              (status (make-label :str "")))
         (setf (page-status page) status
               (label-xalign status) 0.0
               (widget-margin-start status) 12
               (widget-margin-top status) 6
               (widget-margin-bottom status) 4
               (widget-margin-end status) 8
               (gir:property status "ellipsize") 3)
         (widget-add-css-class status "dim-label")
         (widget-add-css-class status "caption")
         (widget-add-css-class (page-list-box page) "search-results")
         (let ((body (make-box :orientation +orientation-vertical+
                               :spacing 0)))
           (setf (widget-vexpand-p body) t)
           (box-append body (make-query-row page fields))
           (box-append body (make-mode-row page fields))
           (box-append body (make-details page fields))
           (box-append body status)
           (box-append body scroller)
           ;; The History under it is a section of its own, a footer,
           ;; so the line between them can be dragged.
           (multiple-value-bind (section heading show sash progress badge)
               (make-section
                (string-upcase (basket-title basket)) body t
                :grow t
                :actions (mapcar (lambda (spec)
                                   (field-button page spec))
                                 (basket-actions basket)))
             (declare (ignore progress))
             (setf (page-section page) section
                   (page-heading page) heading
                   (page-badge page) badge
                   (page-show page) show
                   (page-sash page) sash)
             (box-append box section)))))
      ((typep basket 'nested-basket)
       (box-append box scroller))
      (t
       (widget-add-css-class (page-list-box page) "project-tree")
       (multiple-value-bind (section heading show sash)
           (make-section ""
                         scroller t :grow t
                         :on-toggle (lambda (open)
                                      (basket-toggled basket open))
                         :actions
                         (mapcar (lambda (spec)
                                   (destructuring-bind (icon tooltip action)
                                       spec
                                     (make-action-button
                                      icon tooltip
                                      (lambda ()
                                        (do-action page action)))))
                                 (basket-actions basket)))
         (setf (page-section page) section
               (page-heading page) heading
               (page-show page) show
               (page-sash page) sash)
         (box-append box section))))
    (let ((note (make-note-box (basket-title basket)
                               (or (basket-note basket) "")))
          (splash (make-box :orientation +orientation-vertical+
                            :spacing 12)))
      (setf (page-note page) note
            (widget-visible-p note) nil
            (widget-margin-start splash) 12
            (widget-margin-end splash) 12
            (widget-margin-top splash) 12
            (widget-visible-p splash) nil
            (page-splash page) splash)
      (box-append box note)
      (box-append box splash))
    box))

(defvar *repository-retargets* (make-hash-table :test 'eq :weakness :key)
  "For each frame, the functions that look for the repository of the
Yogit page of its window again.")

(defun make-basket-page (frame name basket)
  "Return the page called NAME that draws BASKET in FRAME, which the
frame notes, and which is made again whenever the basket changes."
  (let* ((page (make-instance 'basket-page :frame frame :name name
                                           :basket basket))
         (inner (make-page-content page))
         (widget inner))
    (setf (page-members-p page) (typep basket 'nested-basket))
    (when (page-members-p page)
      ;; The sections of the members are as high as their rows, and the
      ;; page scrolls when they are more than the window has room for.
      (let ((outer (make-scrolled-window)))
        (setf (scrolled-window-policy outer)
              (list +policy-type-external+ +policy-type-automatic+)
              (widget-vexpand-p outer) t
              (widget-vexpand-p inner) t
              (scrolled-window-child outer) inner
              widget outer)))
    (setf (page-widget page) widget)
    (sync-footers page frame name inner)
    (dolist (part (section-parts page))
      (attach-sash page part))
    (restore-heights page)
    (when (and (page-members-p page) (basket-shares-room-p basket))
      (connect (gir:property widget "vadjustment") "notify::page-size"
               (lambda (adjustment pspec)
                 (declare (ignore adjustment pspec))
                 (share-room page))))
    (register-page frame page)
    (push (cons name (page-list-box page)) (frame-lists frame))
    (dolist (footer (page-footers page))
      (push (cons name (page-list-box footer)) (frame-lists frame)))
    (push (cons name (lambda () (focus-page frame name)))
          (frame-focusers frame))
    (when (typep basket 'buffers-basket)
      ;; The sections are the projects that have files open, which come
      ;; and go.
      (watch-members basket
                     (lambda ()
                       (glib:idle-add
                        (lambda ()
                          (rebuild-footers page frame name inner)
                          nil)))))
    (watch-basket basket (lambda () (schedule-fill page)))
    (when (typep basket 'scribe-basket)
      (follow-tree basket (page-widget page) #'scribe-watched-directories)
      ;; Yogit looks at the project of Scribe, so it goes where that goes.
      (watch-basket basket (lambda () (retarget-repositories frame))))
    (when (typep basket 'yogit-basket)
      (push (follow-repository basket (page-widget page)
                               (lambda () (notify-basket basket))
                               (lambda () (update-yogit-count basket)))
            (gethash frame *repository-retargets*)))
    (fill-page page)
    (after-make-page basket page)
    page))

(defun retarget-repositories (frame)
  "Have the Yogit page of FRAME look at the repository of the directory
that its active pane shows now, so that the count of changed files on the
rail is of that one and stays up to date, whether Yogit is shown or not."
  (dolist (retarget (gethash frame *repository-retargets*))
    (funcall retarget)))

(pushnew 'retarget-repositories *pane-located-functions*)

(defun make-sidebar-view (title widget &optional on-page)
  "Return WIDGET, a page of the sidebar, under a header that says TITLE
in capitals, as the sidebar of VS Code says EXPLORER. With ON-PAGE, a
function with no arguments, the header has a flat button at its end,
always shown, that calls it, to show the page of the view."
  (let ((view (make-box :orientation +orientation-vertical+ :spacing 0))
        (header (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (label (make-label :str (string-upcase title))))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-start header) 12
          (widget-margin-end header) 8
          (widget-margin-top header) 6
          (widget-margin-bottom header) 2
          (widget-vexpand-p widget) t)
    (widget-add-css-class label "caption-heading")
    (widget-add-css-class label "sidebar-title")
    (box-append header label)
    (when on-page
      (let ((button (make-action-button
                     "yogi-page-symbolic" "Show Page (C-x v v)" on-page)))
        (setf (widget-valign button) +align-center+)
        (box-append header button)))
    (box-append view header)
    (box-append view widget)
    view))

(defun make-sidebar (frame entries &optional on-page)
  "Return the stack of the views of the sidebar of FRAME, a page for the
basket of each of ENTRIES, the rail entries of the core, which FRAME
keeps, each under a header of its title. It shows the first. ON-PAGE,
if given, is called with the name of a view when the button of its header
asks for its page."
  (let ((stack (gtk:make-stack)))
    (setf (frame-rail frame) entries)
    (follow-project frame)
    (dolist (entry entries)
      (let ((page (make-basket-page frame (rail-entry-name entry)
                                    (rail-entry-basket entry)))
            (name (rail-entry-name entry)))
        (gtk:stack-add-named stack
                             (make-sidebar-view
                              (rail-entry-title entry)
                              (page-widget page)
                              (and on-page
                                   (lambda () (funcall on-page name))))
                             name)))
    (setf (stack-visible-child-name stack)
          (rail-entry-name (first entries)))
    stack))

(defun show-page (frame name)
  "Show the page called NAME in the sidebar of FRAME, which is shown if it
was hidden. Return the page, or NIL when there is no sidebar."
  (let ((sidebar (frame-sidebar frame))
        (page (find-page frame name)))
    (when (and sidebar page)
      (setf (stack-visible-child-name sidebar) name)
      (unless (widget-visible-p sidebar)
        (funcall (frame-toggle frame)))
      page)))


(defun follow-rail (frame name)
  "Show the page NAME in the sidebar of FRAME, if there is one and it is
shown. A hidden sidebar stays hidden."
  (let ((sidebar (frame-sidebar frame)))
    (when (and sidebar
               (widget-visible-p sidebar)
               (find-page frame name))
      (setf (stack-visible-child-name sidebar) name))))

(defun follow-pane (frame)
  "Show in the sidebar of FRAME the view that owns the buffer of its
active pane, as RAIL-VIEW-OF tells. Any other buffer leaves it as it is."
  (let ((name (rail-view-of (pane-buffer (frame-active frame)))))
    (when name
      (follow-rail frame name))))

(pushnew 'follow-pane *pane-selected-functions*)

(defun show-star (view)
  "Fill the ribbon of VIEW when its location is among the bookmarks."
  (let ((button (pane-view-bookmark-button view))
        (bookmarks (view-bookmarks view)))
    (when (and button bookmarks)
      (let ((starred (bookmarks-member-p
                      bookmarks (directory-location
                             (pane-directory view)))))
        (setf (button-icon-name button)
              (if starred "yogi-bookmarked-symbolic" "yogi-bookmark-symbolic")
              (widget-tooltip-text button)
              (if starred
                  "Remove this folder from the bookmarks (Ctrl+D)"
                  "Bookmark this folder (Ctrl+D)"))))))

(defun mark-location (page location)
  "Choose the row of the places of PAGE that goes to LOCATION, if there is
one, in whichever of its sections it is, and no row when there is not."
  (let ((found nil))
    (dolist (part (if (page-members-p page)
                      (page-footers page)
                      (list page)))
      (let ((list-box (page-list-box part))
            (at nil))
        (loop :for pair :across (page-rows part)
              :for index :from 0
              :do (let ((action (item-action (row-item (car pair)))))
                    (when (and (null at)
                               (eq (first action) :visit)
                               (string= (second action) location))
                      (setf at index))))
        (if (and at (not found))
            (progn (setf found t)
                   (list-box-select-row
                    list-box (list-box-get-row-at-index list-box at)))
            (list-box-unselect-all list-box))))))

(defun show-baskets (view)
  "Make the places of the window of VIEW list what their baskets hold now,
with the place the browser is at marked, and the star of the minibuffer
filled if that is a bookmark."
  (show-star view)
  (let* ((frame (pane-frame view))
         (page (and frame (find-page frame "places"))))
    (when page
      (fill-page page)
      (mark-location page (directory-location
                           (pane-directory view))))))

(defun make-bookmark-button (view)
  "Return a button, a ribbon, that puts the current place of VIEW among the
bookmarks, or takes it off."
  (let ((button (make-button :icon-name "yogi-bookmark-symbolic")))
    (widget-add-css-class button "flat")
    (setf (pane-view-bookmark-button view) button
          (widget-tooltip-text button) "Bookmark this folder (Ctrl+D)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-bookmark view)))
    button))


(defun make-context-button (view)
  "Return a button, a stack of layers, that puts the current place of VIEW
in the active context, or in one called Default when there is none; the
keys that choose the context are said in its tooltip."
  (let ((button (make-button :icon-name "yogi-context-symbolic")))
    (widget-add-css-class button "flat")
    (setf (widget-tooltip-text button)
          (concatenate 'string "Add this folder to the active context "
                       "(C-x c a); C-x c A chooses one"))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (run-command :context-add (pane-frame view))))
    button))


(defmethod rail-show ((frame window-frame) name)
  (and (show-page frame name) t))

(defmethod rail-current ((frame window-frame))
  (let ((sidebar (frame-sidebar frame)))
    (and sidebar
         (widget-visible-p sidebar)
         (stack-visible-child-name sidebar))))

(defmethod rail-focus ((frame window-frame) name)
  (focus-page frame name))

(defmethod rail-focus-hits ((frame window-frame) name)
  (let* ((page (find-page frame name))
         (row (and page
                   (list-box-get-row-at-index (page-list-box page) 0))))
    (when row
      (widget-grab-focus row)
      t)))

(defun page-field (page key)
  "Return the widget of the input KEY of PAGE, or of one of the pages of
its sections, or NIL."
  (let ((field (gethash key (page-fields page))))
    (if (and field (not (eq field t)))
        field
        (some (lambda (footer) (page-field footer key))
              (page-footers page)))))

(defmethod rail-focus-field ((frame window-frame) name key)
  (let* ((page (let ((page (find-page frame name)))
                 (when page
                   (fill-scheduled page))
                 page))
         (field (and page (page-field page key))))
    (when field
      ;; A menu that closed takes the focus back as the command that it
      ;; ran is done.
      (glib:timeout-add 60 (lambda ()
                             (widget-grab-focus field)
                             nil))
      t)))

(defmethod rail-reveal ((frame window-frame) name group)
  (let ((page (find-page frame name)))
    (when page
      (reveal-group page group t))))

(defmethod later ((page basket-page) delay function)
  (if (zerop delay)
      (glib:idle-add (lambda () (funcall function) nil))
      (glib:timeout-add delay (lambda () (funcall function) nil))))


(defun make-name-row (frame basket pending depth &optional item)
  "Return the row of the tree in which the name of the new entry that
PENDING says, of the project BASKET, is typed, DEPTH levels in: an icon
and a text entry, where Enter makes it, and Escape, or leaving the entry,
gives up. For a rename, ITEM is the file or directory, and its name is
what the entry holds to begin with."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (entry (make-entry))
         (focus (make-event-controller-focus))
         (icon (make-image
                :icon-name (cond ((null item)
                                  (if (eq (first pending) :directory)
                                      "yogi-chevron-right-symbolic"
                                      "yogi-file-symbolic"))
                                 ((item-directory-p item)
                                  "yogi-chevron-right-symbolic")
                                 (t (file-icon-name (item-name item)))))))
    (flet ((give-up ()
             (when (eq (basket-pending basket) pending)
               (basket-act basket :give-up))))
      (setf (image-pixel-size icon) 14
            (widget-hexpand-p entry) t
            (widget-margin-start box) (+ 6 (* 12 depth))
            (widget-margin-end box) 8
            (widget-margin-top box) 2
            (widget-margin-bottom box) 2)
      (widget-add-css-class entry "tree-name")
      (widget-add-css-class entry "inline-edit")
      (when item
        (setf (editable-text entry) (item-name item)))
      (box-append box icon)
      (box-append box entry)
      (connect entry "activate"
               (lambda (entry)
                 (let ((name (string-trim " " (editable-text entry))))
                   (when (eq (basket-pending basket) pending)
                     (cond ((string= name "")
                            (give-up))
                           ((eq (first pending) :rename)
                            (rename-entry frame basket (second pending)
                                          name))
                           (t
                            (create-entry frame basket (first pending)
                                          (second pending) name)))))))
      (connect-keys entry
                    (lambda (keyval state)
                      (when (cancel-key-p keyval state)
                        (give-up)
                        t)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (give-up)))
      (widget-add-controller entry focus))
    (values box entry)))

(defvar *name-row-watch* nil
  "The function that stops the watch for a click outside the entry of the
row of the tree in which a name is typed, or NIL.")

(defmethod after-fill ((basket scribe-basket) page)
  (let ((pending (basket-pending basket)))
    (when *name-row-watch*
      (funcall *name-row-watch*)
      (setf *name-row-watch* nil))
    (setf *sidebar-typing* (and pending t))
    (when pending
      (let* ((rows (page-rows page))
             (list-box (page-list-box page))
             (rename-p (eq (first pending) :rename))
             (at (position (second pending) rows
                           :key (lambda (pair)
                                  (item-path (row-item (car pair))))
                           :test #'string=))
             (item (and rename-p at (row-item (car (aref rows at)))))
             (depth (cond ((null at) 0)
                          (rename-p (row-depth (car (aref rows at))))
                          (t (1+ (row-depth (car (aref rows at)))))))
             (index (if at (1+ at) 0)))
        (when (or item (not rename-p))
          (multiple-value-bind (box entry)
              (make-name-row (page-frame page)
                             basket pending depth item)
            (if rename-p
                (let ((row (list-box-get-row-at-index list-box at)))
                  (setf (list-box-row-child row) box))
                (gir:invoke (list-box 'insert) box index))
            (setf *name-row-watch*
                  (watch-outside-clicks
                   entry
                   (lambda ()
                     (when (eq (basket-pending basket) pending)
                       (basket-act basket :give-up)))))
            (widget-grab-focus entry)
            (when item
              (glib:idle-add
               (lambda ()
                 (widget-grab-focus entry)
                 (select-name entry (item-name item))
                 nil)))))))))
