(defpackage :yogi/ui/gtk/browser-view
  (:use :cl)
  (:import-from :gtk
                #:label-text
                #:widget-grab-focus)
  (:import-from :yogi/workbench/window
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
  (:export #:browser-view
           #:make-browser-view
           #:browser-view-list-view
           #:browser-view-grid-view
           #:browser-view-entry-stack
           #:browser-view-selection
           #:browser-view-location-stack
           #:browser-view-crumbs
           #:browser-view-location-entry
           #:browser-view-status-label
           #:browser-view-back-button
           #:browser-view-forward-button
           #:browser-view-up-button
           #:browser-view-bound
           #:browser-view-edit
           #:browser-view-create-row
           #:browser-view-minibuffer
           #:browser-view-prompt-label
           #:browser-view-prompt-entry
           #:browser-view-pane
           #:browser-view-bar
           #:browser-view-nav
           #:browser-view-pill
           #:browser-view-find-panel
           #:browser-view-bookmark-button
           #:browser-view-history-popup
           #:browser-view-monitor
           #:browser-view-stale)
  (:documentation "The widgets of one pane of the GTK window, kept
together with the state of the pane, which is in YOGI/WORKBENCH/WINDOW."))

(in-package :yogi/ui/gtk/browser-view)


;;; Code:

(defclass browser-view (pane)
  ((list-view :initform nil :accessor browser-view-list-view)
   (grid-view :initform nil :accessor browser-view-grid-view)
   (entry-stack :initform nil :accessor browser-view-entry-stack)
   (selection :initform nil :accessor browser-view-selection)
   (location-stack :initform nil :accessor browser-view-location-stack)
   (crumbs :initform nil :accessor browser-view-crumbs)
   (location-entry :initform nil :accessor browser-view-location-entry)
   (status-label :initform nil :accessor browser-view-status-label)
   (back-button :initform nil :accessor browser-view-back-button)
   (forward-button :initform nil :accessor browser-view-forward-button)
   (up-button :initform nil :accessor browser-view-up-button)
   (edit :initform nil :accessor browser-view-edit)
   (create-row :initform nil :accessor browser-view-create-row)
   (bound :initform (make-hash-table :test #'equal)
          :accessor browser-view-bound)
   (minibuffer :initform nil :accessor browser-view-minibuffer)
   (prompt-label :initform nil :accessor browser-view-prompt-label)
   (prompt-entry :initform nil :accessor browser-view-prompt-entry)
   (find-panel :initform nil :accessor browser-view-find-panel)
   (pane :initform nil :accessor browser-view-pane)
   (bar :initform nil :accessor browser-view-bar)
   (nav :initform nil :accessor browser-view-nav)
   (pill :initform nil :accessor browser-view-pill)
   (bookmark-button :initform nil :accessor browser-view-bookmark-button)
   (history-popup :initform nil :accessor browser-view-history-popup)
   (monitor :initform nil :accessor browser-view-monitor)
   (stale :initform nil :accessor browser-view-stale))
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
address bar itself. BOOKMARK-BUTTON is the star in the
address bar, and HISTORY-POPUP what shows the history under it, or NIL.
MONITOR is NIL, or (LOCATION MONITOR), the watch of the directory that is
shown, and STALE is true when the directory changed on disk and is not
listed again yet."))

(defun make-browser-view (&rest initargs)
  "Return a pane for the GTK window, made from INITARGS, which are those
of YOGI/WORKBENCH/WINDOW:PANE."
  (apply #'make-instance 'browser-view initargs))

(defmethod focus-entries ((view browser-view))
  (let ((editor (and (not (pane-listing-p view))
                     (gethash (pane-buffer view) (pane-editors view)))))
    (widget-grab-focus (cond (editor editor)
                             ((eq (pane-mode view) :grid)
                              (browser-view-grid-view view))
                             (t (browser-view-list-view view))))))

(defmethod say-pane ((view browser-view) text)
  (setf (label-text (browser-view-status-label view)) text)
  (announce view text))

(defmethod status-text ((view browser-view))
  (label-text (browser-view-status-label view)))

(defmethod call-later ((view browser-view) milliseconds function)
  (glib:timeout-add milliseconds
                    (lambda ()
                      (funcall function)
                      nil)))
