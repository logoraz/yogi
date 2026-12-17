(defpackage :yogi/view/gtk/browser-view
  (:use :cl)
  (:import-from :gtk
                #:label-text
                #:widget-grab-focus)
  (:import-from :yogi/core/dired
                #:browser-location
                #:browser-show-hidden-p
                #:call-with-listing
                #:open-entry
                #:toggle-hidden)
  (:import-from :yogi/core/buffer
                #:buffer-busy-p
                #:buffer-job
                #:buffer-kind
                #:run-buffer-job)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path
                #:list-directory)
  (:import-from :yogi/core/files
                #:normalize-path)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:export #:browser-view
           #:make-browser-view
           #:browser-view-browser
           #:browser-view-list-view
           #:browser-view-grid-view
           #:browser-view-entry-stack
           #:browser-view-mode
           #:browser-view-selection
           #:focus-entries
           #:browser-view-location-stack
           #:browser-view-crumbs
           #:browser-view-location-entry
           #:browser-view-status-label
           #:browser-view-back-button
           #:browser-view-forward-button
           #:browser-view-up-button
           #:browser-view-entries
           #:browser-view-by-name
           #:browser-view-baskets
           #:browser-view-basket-list
           #:browser-view-basket-rows
           #:browser-view-bound
           #:browser-view-list-location
           #:browser-view-minibuffer
           #:browser-view-prompt-label
           #:browser-view-prompt-entry
           #:browser-view-prompt
           #:browser-view-pane
           #:browser-view-bar
           #:browser-view-pill
           #:browser-view-zone-function
           #:browser-view-frame
           #:browser-view-buffer
           #:browser-view-home
           #:browser-view-editors
           #:browser-view-groups
           #:*shelf-typing*
           #:shelf-list-focused-p
           #:browser-view-listing-p
           #:browser-view-editing-p
           #:focus-zone
           #:browser-view-echo-function
           #:refresh-echo
           #:browser-view-peer
           #:browser-view-bookmark-button
           #:browser-view-active-p
           #:resolve-view
           #:show-browser
           #:show-home
           #:show-status
           #:show-context-menu
           #:act
           #:act-load
           #:act-open
           #:toggle-hidden-listing)
  (:documentation "The widgets of one file manager window, kept together,
and what every part of the window does when the user acts."))

(in-package :yogi/view/gtk/browser-view)


;;; Code:

(define-setting :left-view-mode :list
  :type '(member :list :grid)
  :documentation "How the first pane, the left one, shows its entries: as
a :LIST of rows, or as a :GRID of thumbnails. It is how the pane was left.")

(define-setting :right-view-mode :list
  :type '(member :list :grid)
  :documentation "How the second pane, the right one, shows its entries.
It is how that pane was last left.")

(defstruct (browser-view (:copier nil))
  "The widgets of one window, and the browser they show. ENTRIES holds
the entries on screen by their place in the list, and BY-NAME the same
entries by name, which is how a row finds its entry. BASKETS are the
sources of the places in the sidebar, BASKET-LIST the list that shows
them, and BASKET-ROWS what each row of it stands for: a (BASKET . ITEM)
pair, or NIL for a heading. BOUND holds the rows on screen by the name of
their entry, and LIST-LOCATION the directory the list was last filled
for. MINIBUFFER is the line that shows the status or a question, which is
asked with PROMPT-LABEL and PROMPT-ENTRY, and PROMPT holds the question
being asked, or NIL.

The entries are shown in LIST-VIEW or in GRID-VIEW, one of the two in
ENTRY-STACK, as MODE says: :LIST or :GRID. Both show SELECTION, the
selection model of the entries, so the selected entry is the same in
either.

A window may show two of these side by side, each a pane. PANE is the
widget of one, BAR the widget that goes in the header while it is the one
the keys are for, and PEER the other view, if there is one. ACTIVE-P is
true for the pane the keys are for, which is every pane there is when
there is only one. BOOKMARK-BUTTON is the star in the address bar, and
PILL the address bar itself. HISTORY-POPUP is what shows the history
under it, or NIL. FRAME is the frame the view is in, once it is in one,
and ZONE-FUNCTION is what the frame of the view sets, to be told which
part of the window has the focus, and ECHO-FUNCTION what it sets to have
the echo area say it again.

A pane shows a buffer: BUFFER, or NIL while it shows HOME, the directory
buffer that came with it. EDITORS holds the widget that shows each other
buffer in this pane, by buffer, since a widget can only be in one pane
while a buffer can be in many."
  (browser nil :read-only t)
  (list-view nil)
  (grid-view nil)
  (entry-stack nil)
  (mode :list :type (member :list :grid))
  (selection nil)
  (location-stack nil)
  (crumbs nil)
  (location-entry nil)
  (status-label nil)
  (back-button nil)
  (forward-button nil)
  (up-button nil)
  (entries #() :type vector)
  (by-name (make-hash-table :test #'equal) :type hash-table)
  (baskets '() :type list :read-only t)
  (basket-list nil)
  (basket-rows #() :type vector)
  (bound (make-hash-table :test #'equal) :type hash-table)
  (list-location nil)
  (minibuffer nil)
  (prompt-label nil)
  (prompt-entry nil)
  (prompt nil)
  (pane nil)
  (bar nil)
  (pill nil)
  (zone-function nil)
  (shelf-list-function nil)
  (frame nil)
  (echo-function nil)
  (buffer nil)
  (home nil)
  (editors (make-hash-table :test #'eq) :type hash-table)
  (groups (make-hash-table :test #'equal) :type hash-table)
  (peer nil)
  (bookmark-button nil)
  (history-popup nil)
  (active-p t))

(defvar *shelf-typing* nil
  "True while a name is typed in a row of a list of the sidebar, so that
the keys of the list leave the keys alone.")

(defun shelf-list-focused-p (view)
  "True when a list of the sidebar that is not the places, the buffers
or the tree of the project, has the focus, so that the keys of the
directory in VIEW are not for it."
  (let ((function (browser-view-shelf-list-function view)))
    (and function (funcall function))))

(defun browser-view-listing-p (view)
  "True when the pane VIEW shows a directory, and not a text or the
messages."
  (let ((buffer (browser-view-buffer view)))
    (or (null buffer) (eq (buffer-kind buffer) :directory))))

(defun browser-view-editing-p (view)
  "True when the pane VIEW shows the text of a file, which is typed in."
  (let ((buffer (browser-view-buffer view)))
    (and buffer (eq (buffer-kind buffer) :text))))

(defun focus-entries (view)
  "Give the focus to what VIEW shows: the entries, in the list or in the
grid, whichever it shows, or the text of its buffer."
  (let ((editor (and (not (browser-view-listing-p view))
                     (gethash (browser-view-buffer view)
                              (browser-view-editors view)))))
    (widget-grab-focus (cond (editor editor)
                             ((eq (browser-view-mode view) :grid)
                              (browser-view-grid-view view))
                             (t (browser-view-list-view view))))))

(defun focus-zone (view zone)
  "Tell the frame of VIEW that ZONE has the focus: :PANE, :SHELF or :BAR.
That part of the window shows a border. Do nothing when VIEW has no
frame."
  (let ((function (browser-view-zone-function view)))
    (when function
      (funcall function zone))))

(defun refresh-echo (view)
  "Have the echo area of the window of VIEW say again what it says about
the active pane. Do nothing when VIEW has no frame."
  (let ((function (browser-view-echo-function view)))
    (when function
      (funcall function))))

(defun resolve-view (source)
  "Return the view that SOURCE stands for: SOURCE itself, or what it
returns when it is a function. The keys of a window ask for the view each
time, since which one they are for changes."
  (if (functionp source)
      (funcall source)
      source))

(defgeneric show-browser (view)
  (:documentation "Make the window of VIEW show the browser of VIEW as it
stands now. The window defines the method, since it knows every part."))

(defgeneric show-home (view)
  (:documentation "Make the pane VIEW show its directory again, if it
shows the text of a file or the messages. The buffers define the
method."))

(defgeneric show-status (view)
  (:documentation "Make the status line of VIEW say what the browser of
VIEW holds now, without touching anything else. The window defines the
method, since it knows how that is said."))

(defgeneric show-context-menu (view entry widget x y)
  (:documentation "Pop up the menu of ENTRY, which the user clicked the
right button on, over WIDGET, the row of it in VIEW, at X and Y in
WIDGET. The context menu defines the method; with it left out, nothing
happens.")
  (:method (view entry widget x y)
    (declare (ignore view entry widget x y))
    nil))

(defun act (view function)
  "Call FUNCTION, then show the browser of VIEW. When that goes wrong,
say so on the status line and leave the window as it was, so a directory
that cannot be read or a program that cannot be started does not end the
program. Return true when it went well."
  (handler-case (progn (funcall function)
                       (unless (browser-view-listing-p view)
                         (show-home view))
                       (show-browser view)
                       t)
    (error (condition)
      (setf (label-text (browser-view-status-label view))
            (princ-to-string condition))
      nil)))

(defparameter *loading-delay* 250
  "The milliseconds a directory may take to be listed before the status
line says it is being listed, so a quick one shows no flicker.")

(defun act-load (view path function &key (show-hidden :keep) on-success)
  "Go to the directory PATH, as FUNCTION, called through ACT, does, but
list the directory in the background first, as a job of the directory
buffer of VIEW, so the window keeps answering while a slow disk or a
network share is read. FUNCTION is called on the main thread, with what
was listed at hand, once that is done. SHOW-HIDDEN says whether hidden
entries are listed, and is the way the browser has it unless given.
ON-SUCCESS, a function with no arguments, is called when FUNCTION went
well. Going to another place meanwhile cancels this one. When the
directory cannot be read, say so on the status line and leave the window
as it was. Return true when the listing was started."
  (let* ((browser (browser-view-browser view))
         (home (browser-view-home view))
         (location (normalize-path path))
         (hidden (if (eq show-hidden :keep)
                     (browser-show-hidden-p browser)
                     show-hidden)))
    (cond
      ((null home)
       (when (act view function)
         (when on-success (funcall on-success))
         t))
      (t
       (let ((job (run-buffer-job
                   home
                   (lambda (job)
                     (declare (ignore job))
                     (list-directory location :show-hidden hidden))
                   :name "listing"
                   :on-done (lambda (entries)
                              (when (act view
                                         (lambda ()
                                           (call-with-listing
                                            location hidden entries
                                            function)))
                                (when on-success (funcall on-success))))
                   :on-error (lambda (condition)
                               (setf (label-text
                                      (browser-view-status-label view))
                                     (princ-to-string condition))))))
         (glib:timeout-add *loading-delay*
                           (lambda ()
                             (when (and (eq (buffer-job home) job)
                                        (buffer-busy-p home))
                               (setf (label-text
                                      (browser-view-status-label view))
                                     (format nil "Listing ~A..."
                                             location)))
                             nil))
         t)))))

(defun act-open (view entry)
  "Open ENTRY in VIEW: a directory is listed in the background, as
ACT-LOAD does, and anything else is opened with its program."
  (let ((browser (browser-view-browser view)))
    (if (entry-directory-p entry)
        (act-load view (entry-path entry)
                  (lambda () (open-entry browser entry)))
        (act view (lambda () (open-entry browser entry))))))

(defun toggle-hidden-listing (view)
  "List the hidden entries of the directory of VIEW if they were left
out, and leave them out if they were listed, listing in the background
as ACT-LOAD does."
  (let ((browser (browser-view-browser view)))
    (act-load view (browser-location browser)
              (lambda () (toggle-hidden browser))
              :show-hidden (not (browser-show-hidden-p browser)))))
