(defpackage :yogi/ui/gtk/pane-view
  (:use :cl)
  (:import-from :gtk
                #:label-text
                #:widget-grab-focus)
  (:import-from :yogi/workbench/pane
                #:call-later
                #:focus-entries
                #:pane
                #:pane-buffer
                #:pane-editors
                #:pane-listing-p
                #:pane-mode
                #:announce
                #:say-pane
                #:status-text)
  (:export #:pane-view
           #:make-pane-view
           #:pane-view-list-view
           #:pane-view-grid-view
           #:pane-view-entry-stack
           #:pane-view-selection
           #:pane-view-minibuffer-stack
           #:pane-view-crumbs
           #:pane-view-minibuffer-entry
           #:pane-view-status-label
           #:pane-view-back-button
           #:pane-view-forward-button
           #:pane-view-up-button
           #:pane-view-bound
           #:pane-view-edit
           #:pane-view-create-row
           #:pane-view-prompt-bar
           #:pane-view-prompt-label
           #:pane-view-prompt-entry
           #:pane-view-pane
           #:pane-view-bar
           #:pane-view-nav
           #:pane-view-pill
           #:pane-view-find-panel
           #:pane-view-bookmark-button
           #:pane-view-minibuffer-list
           #:pane-view-monitor
           #:pane-view-stale)
  (:documentation "The widgets of one pane of the GTK window, kept
together with the state of the pane, which is in YOGI/WORKBENCH/PANE."))

(in-package :yogi/ui/gtk/pane-view)


;;; Code:

(defclass pane-view (pane)
  ((list-view :initform nil :accessor pane-view-list-view)
   (grid-view :initform nil :accessor pane-view-grid-view)
   (entry-stack :initform nil :accessor pane-view-entry-stack)
   (selection :initform nil :accessor pane-view-selection)
   (minibuffer-stack :initform nil :accessor pane-view-minibuffer-stack)
   (crumbs :initform nil :accessor pane-view-crumbs)
   (minibuffer-entry :initform nil :accessor pane-view-minibuffer-entry)
   (status-label :initform nil :accessor pane-view-status-label)
   (back-button :initform nil :accessor pane-view-back-button)
   (forward-button :initform nil :accessor pane-view-forward-button)
   (up-button :initform nil :accessor pane-view-up-button)
   (edit :initform nil :accessor pane-view-edit)
   (create-row :initform nil :accessor pane-view-create-row)
   (bound :initform (make-hash-table :test #'equal)
          :accessor pane-view-bound)
   (prompt-bar :initform nil :accessor pane-view-prompt-bar)
   (prompt-label :initform nil :accessor pane-view-prompt-label)
   (prompt-entry :initform nil :accessor pane-view-prompt-entry)
   (find-panel :initform nil :accessor pane-view-find-panel)
   (pane :initform nil :accessor pane-view-pane)
   (bar :initform nil :accessor pane-view-bar)
   (nav :initform nil :accessor pane-view-nav)
   (pill :initform nil :accessor pane-view-pill)
   (bookmark-button :initform nil :accessor pane-view-bookmark-button)
   (minibuffer-list :initform nil :accessor pane-view-minibuffer-list)
   (monitor :initform nil :accessor pane-view-monitor)
   (stale :initform nil :accessor pane-view-stale))
  (:documentation "The widgets of one window, and the directory they show.
BOUND holds the rows on screen by the name of their entry. EDIT is NIL, or
(KIND ENTRY ENTRY-WIDGET STOP) while a name is typed in the listing, and
CREATE-ROW is the row for a new file or directory, a list of the box, the
icon and the text entry. MINIBUFFER is
the line that shows the status or a question, which is asked with
PROMPT-LABEL and PROMPT-ENTRY. FIND-PANEL is the find bar, which
YOGI/UI/GTK/FIND makes, or NIL. The entries are shown in LIST-VIEW or in
GRID-VIEW, one of the two in ENTRY-STACK, as the mode of the pane says,
and both show SELECTION, the selection model of the entries, so the
selected entry is the same in either. PANE is the widget of the pane, BAR
the widget that goes in the header while it is the one the keys are for,
NAV the buttons to move about that go next to the menus, and PILL the
minibuffer itself. BOOKMARK-BUTTON is the star in the
minibuffer, and MINIBUFFER-LIST what shows the history under it, or NIL.
MONITOR is NIL, or (LOCATION MONITOR), the watch of the directory that is
shown, and STALE is true when the directory changed on disk and is not
listed again yet."))

(defun make-pane-view (&rest initargs)
  "Return a pane for the GTK window, made from INITARGS, which are those
of YOGI/WORKBENCH/PANE:PANE."
  (apply #'make-instance 'pane-view initargs))

(defmethod focus-entries ((view pane-view))
  (let ((editor (and (not (pane-listing-p view))
                     (gethash (pane-buffer view) (pane-editors view)))))
    (widget-grab-focus (cond (editor editor)
                             ((eq (pane-mode view) :grid)
                              (pane-view-grid-view view))
                             (t (pane-view-list-view view))))))

(defmethod say-pane ((view pane-view) text)
  (setf (label-text (pane-view-status-label view)) text)
  (announce view text))

(defmethod status-text ((view pane-view))
  (label-text (pane-view-status-label view)))

(defmethod call-later ((view pane-view) milliseconds function)
  (glib:timeout-add milliseconds
                    (lambda ()
                      (funcall function)
                      nil)))
