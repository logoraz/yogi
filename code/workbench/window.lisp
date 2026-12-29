(defpackage :yogi/workbench/window
  (:use :cl)
  (:import-from :yogi/core/dired
                #:call-with-listing
                #:directory-history
                #:directory-location
                #:directory-show-hidden-p
                #:open-entry
                #:refresh
                #:sort-directory
                #:toggle-hidden)
  (:import-from :yogi/core/buffer
                #:buffer-busy-p
                #:buffer-job
                #:buffer-kind
                #:run-buffer-job)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path
                #:list-directory
                #:normalize-path)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:chord-string
                #:dispatch-key
                #:keys-string)
  (:export #:*entry-open-functions* #:pane
           #:pane-directory
           #:pane-mode
           #:pane-entries
           #:pane-by-name
           #:pane-baskets
           #:pane-list-location
           #:pane-prompt
           #:pane-find
           #:pane-frame
           #:pane-zone-function
           #:pane-shelf-list-function
           #:pane-echelon-function
           #:pane-buffer
           #:pane-editors
           #:pane-peer
           #:pane-back
           #:pane-active-p
           #:pane-listing-p
           #:pane-editing-p
           #:*shelf-typing*
           #:*file-opened-functions*
           #:*saved-functions*
           #:*files-changed-functions*
           #:shelf-list-focused-p
           #:focus-zone
           #:refresh-echelon
           #:resolve-view
           #:focus-entries
           #:say-pane
           #:alert-pane
           #:announce
           #:*said-functions*
           #:status-text
           #:entry-at-point
           #:toggle-view-mode
           #:move-point
           #:move-row
           #:refresh-marks
           #:pane-typing-p
           #:call-later
           #:show-browser
           #:show-home
           #:show-status
           #:show-context-menu
           #:show-background-menu
           #:start-inline-edit
           #:act
           #:act-load
           #:refresh-listing
           #:act-open
           #:*entry-open-functions*
           #:toggle-hidden-listing
           #:sort-listing-by
           #:rail-show
           #:rail-current
           #:rail-focus
           #:rail-focus-hits
           #:rail-focus-field
           #:*action-basket*
           #:rail-reveal
           #:frame
           #:frame-maker
           #:frame-views
           #:frame-layout
           #:frame-layouts
           #:frame-memory
           #:*entering-entry*
           #:frame-active
           #:frame-zone
           #:frame-prefix
           #:frame-echelon
           #:frame-reset
           #:frame-toggle
           #:frame-rail
           #:frame-history
           #:remember-view-modes
           #:say
           #:alert
           #:set-zone
           #:mark-views
           #:select-view
           #:other-view
           #:keep-view
           #:toggle-split
           #:split-frame
           #:swap-views
           #:close-view
           #:*pane-selected-functions*
           #:pane-selected
           #:frame-key)
  (:documentation "The pane and the frame: what a window of yogi holds, and
what each pane of it shows, whatever draws them.

The state of one pane of a window, whatever draws it:
the directory it browses, the buffer it shows, its entries, the question
asked in it, and the pane beside it. What happens when the user acts on
a pane is here too, such as going to a directory in the background. The
toolkit says how a pane is shown, by methods of the generics here, so
that GTK is one way of drawing a pane and not the only one.

The panes of a window, whatever draws them: one
directory listing, or two side by side, each with a browser, a history
and marks of its own, as Emacs has a frame with windows.

One pane is the active one, which is where the keys, the sidebar and the
header are for. Tab, or Control+X and then o, goes to the other pane;
with one pane Tab does nothing, so the focus stays in the list.
Control+X and then 3 splits the window in two, 0 closes the active pane
and 1 closes the other one. Control+X and then g puts the layout of
the window back to its default.

A toolkit subclasses FRAME to add its widgets, and defines methods of
SPLIT-FRAME, CLOSE-VIEW, MARK-VIEWS and SET-ZONE, which are what has to
be drawn."))

(in-package :yogi/workbench/window)


;;; Code:

(define-setting :left-view-mode :list
  :type '(member :list :grid)
  :documentation "How the first pane, the left one, shows its entries: as
a :LIST of rows, or as a :GRID of thumbnails. It is how the pane was left.")

(define-setting :right-view-mode :list
  :type '(member :list :grid)
  :documentation "How the second pane, the right one, shows its entries.
It is how that pane was last left.")

(defclass pane ()
  ((directory :initarg :directory :initform nil :accessor pane-directory
              :documentation "The directory buffer the pane browses, and
the one BUFFER is while the pane shows a listing; it is where the pane
goes back to from a text.")
   (mode :initarg :mode :initform :list :accessor pane-mode
         :documentation "How the entries are shown: :LIST or :GRID.")
   (entries :initform #() :accessor pane-entries
            :documentation "The entries on screen, by their place in
the list.")
   (by-name :initform (make-hash-table :test #'equal)
            :accessor pane-by-name
            :documentation "The same entries by name, which is how a row
finds its entry.")
   (baskets :initarg :baskets :initform '() :reader pane-baskets
            :documentation "The sources of the places in the sidebar.")
   (list-location :initform nil :accessor pane-list-location
                  :documentation "The directory the list was last filled
for.")
   (prompt :initform nil :accessor pane-prompt
           :documentation "The question being asked in the pane, or NIL.")
   (finding :initform nil :accessor pane-find
            :documentation "The find of the text in the pane, which is
the state of YOGI/WORKBENCH/FIND, or NIL when none was made.")
   (frame :initform nil :accessor pane-frame
          :documentation "The frame the pane is in, once it is in one.")
   (zone-function :initform nil :accessor pane-zone-function
                  :documentation "What the frame sets, to be told which
part of the window has the focus.")
   (shelf-list-function :initform nil :accessor pane-shelf-list-function
                        :documentation "What the frame sets, to say
whether a list of the sidebar has the focus.")
   (echelon-function :initform nil :accessor pane-echelon-function
                     :documentation "What the frame sets, to have the
echelon say it again.")
   (buffer :initarg :buffer :initform nil :accessor pane-buffer
           :documentation "The buffer the pane shows, which is always
one.")
   (editors :initform (make-hash-table :test #'eq) :accessor pane-editors
            :documentation "What shows each other buffer in this pane, by
buffer, since a widget can only be in one pane while a buffer can be in
many.")
   (back :initform '() :accessor pane-back
         :documentation "The buffers the pane showed before the one it
shows, the one shown last first, each once. Closing a buffer goes back to
the first of them that is still there, so that a file that was opened
from a directory is closed back to it.")
   (peer :initform nil :accessor pane-peer
         :documentation "The other pane, if there is one.")
   (active-p :initform t :accessor pane-active-p
             :documentation "True for the pane the keys are for, which is
every pane there is when there is only one."))
  (:documentation "The state of one pane. A toolkit subclasses it to add
what it draws with."))

(defvar *entering-entry* nil
  "The name of the view of the rail that is being entered, while it shows
what it remembered, so that a file is noted as shown by it and not by the
view that is left. NIL at other times.")

(defvar *shelf-typing* nil
  "True while a name is typed in a row of a list of the sidebar, so that
the keys of the list leave the keys alone.")

(defvar *file-opened-functions* '()
  "Functions called with the path of a file that was opened in a pane,
as the project follows the files that are opened.")

(defvar *files-changed-functions* '()
  "Functions called with a pane after files were made, copied, moved or
removed from it, as the project tree shows what is there.")

(defvar *saved-functions* '()
  "Functions called with a pane and the text buffer that was written from
it, after a file is written, as the config file is read again.")

(defun shelf-list-focused-p (view)
  "True when a list of the sidebar has the focus, so that the keys of the
directory in VIEW are not for it."
  (let ((function (pane-shelf-list-function view)))
    (and function (funcall function))))

(defun pane-listing-p (view)
  "True when the pane VIEW shows a directory, and not a text or the
messages."
  (eq (buffer-kind (pane-buffer view)) :directory))

(defun pane-editing-p (view)
  "True when the pane VIEW shows the text of a file, which is typed in."
  (eq (buffer-kind (pane-buffer view)) :text))

(defun focus-zone (view zone)
  "Tell the frame of VIEW that ZONE has the focus: :PANE, :SHELF or :BAR.
That part of the window shows a border. Do nothing when VIEW has no
frame."
  (let ((function (pane-zone-function view)))
    (when function
      (funcall function zone))))

(defun refresh-echelon (view)
  "Have the echelon of the window of VIEW say again what it says about
the active pane. Do nothing when VIEW has no frame."
  (let ((function (pane-echelon-function view)))
    (when function
      (funcall function))))

(defun resolve-view (source)
  "Return the view that SOURCE stands for: SOURCE itself, or what it
returns when it is a function. The keys of a window ask for the view each
time, since which one they are for changes."
  (if (functionp source)
      (funcall source)
      source))


;;; What a toolkit draws

(defgeneric focus-entries (view)
  (:documentation "Give the focus to what VIEW shows: the entries, in the
list or in the grid, whichever it shows, or the text of its buffer."))

(defgeneric say-pane (view text)
  (:documentation "Echo TEXT on the status line of the pane VIEW, or
alert with it when it is called through ALERT-PANE. A toolkit's method
puts TEXT on the status line and calls ANNOUNCE."))

(defgeneric status-text (view)
  (:documentation "Return what the status line of the pane VIEW says."))

(defgeneric entry-at-point (view)
  (:documentation "Return the entry in the selected row of VIEW, or NIL
when there is none."))

(defgeneric toggle-view-mode (view)
  (:documentation "Show the entries of VIEW as a grid if it shows a list,
and as a list if it shows a grid. Return the new mode."))

(defgeneric move-point (view delta)
  (:documentation "Select the row DELTA rows from the selected one in
VIEW, or the first or last if that is further than the list goes."))

(defgeneric move-row (view rows)
  (:documentation "Select the entry ROWS rows down from the selected one
in VIEW, or up when ROWS is negative, in the same column. A list has one
column, so there a row is a line.")
  (:method (view rows)
    (move-point view rows)))

(defgeneric refresh-marks (view)
  (:documentation "Show which entries are marked in VIEW, without making
the list again, so nothing moves."))

(defgeneric pane-typing-p (view)
  (:documentation "True when something in VIEW is being typed in, such as
the address, so that the keys of the window leave the keys alone.")
  (:method (view)
    (declare (ignore view))
    nil))

(defgeneric call-later (view milliseconds function)
  (:documentation "Call FUNCTION, with no arguments, once, after
MILLISECONDS, on the thread that draws VIEW."))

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

(defgeneric start-inline-edit (view kind entry)
  (:documentation "Start typing a name in the listing of VIEW itself:
KIND :RENAME edits the name of ENTRY in its row, and :MAKE-FILE or
:MAKE-DIRECTORY adds a row for a new one, with ENTRY NIL. Return true when
it started; what is typed is given to COMMIT-INLINE-EDIT. A toolkit
defines the method; with it left out, nothing starts and the caller asks
at the bottom instead.")
  (:method (view kind entry)
    (declare (ignore view kind entry))
    nil))

(defgeneric show-background-menu (view widget x y)
  (:documentation "Pop up the menu of the empty part of the listing of
VIEW, which the user clicked the right button on, over WIDGET, the
listing, at X and Y in WIDGET. The context menu defines the method; with it
left out, nothing happens.")
  (:method (view widget x y)
    (declare (ignore view widget x y))
    nil))

(defgeneric show-context-menu (view entry widget x y)
  (:documentation "Pop up the menu of ENTRY, which the user clicked the
right button on, over WIDGET, the row of it in VIEW, at X and Y in
WIDGET. The context menu defines the method; with it left out, nothing
happens.")
  (:method (view entry widget x y)
    (declare (ignore view entry widget x y))
    nil))


;;; What the user does

(defun act (view function)
  "Call FUNCTION, then show the browser of VIEW. When that goes wrong,
say so on the status line and leave the window as it was, so a directory
that cannot be read or a program that cannot be started does not end the
program. Return true when it went well."
  (handler-case (progn (funcall function)
                       (unless (pane-listing-p view)
                         (show-home view))
                       (show-browser view)
                       t)
    (error (condition)
      (alert-pane view (princ-to-string condition))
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
entries are listed, and is the way the directory has it unless given.
ON-SUCCESS, a function with no arguments, is called when FUNCTION went
well. Going to another place meanwhile cancels this one. When the
directory cannot be read, say so on the status line and leave the window
as it was. Return true when the listing was started."
  (let* ((home (pane-directory view))
         (location (normalize-path path))
         (hidden (if (eq show-hidden :keep)
                     (directory-show-hidden-p home)
                     show-hidden)))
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
                            (alert-pane view
                                        (princ-to-string condition))))))
      (call-later view *loading-delay*
                  (lambda ()
                    (when (and (eq (buffer-job home) job)
                               (buffer-busy-p home))
                      (alert-pane view (format nil "Listing ~A..."
                                               location)))))
      t)))

(defun refresh-listing (view)
  "List the directory of VIEW again in the background, after a change on
disk, and show what was listed if the pane still shows the directory. It
does not take the pane from what it shows, and the user is not told, since
nothing was asked for. Nothing is done for a directory that cannot be read,
which stays as it was."
  (let* ((home (pane-directory view))
         (location (directory-location home))
         (hidden (directory-show-hidden-p home)))
    (run-buffer-job
     home
     (lambda (job)
       (declare (ignore job))
       (list-directory location :show-hidden hidden))
     :name "listing"
     :on-done (lambda (entries)
                (when (equal location (directory-location home))
                  (handler-case
                      (progn (call-with-listing location hidden entries
                                                (lambda () (refresh home)))
                             (when (pane-listing-p view)
                               (show-browser view)))
                    (error () nil))))
     :on-error (lambda (condition)
                 (declare (ignore condition))
                 nil))))

(defvar *entry-open-functions* '()
  "Functions of a pane and an entry, which open the entry in the pane and
return true when they do, and nothing when it is not for them to open. A
file that none of them opens goes to the program of the desktop.")

(defun open-externally (view browser entry)
  "Open ENTRY of BROWSER with the program of the desktop. Nothing is
shown again, as nothing in the window changed, so the list does not
reload its rows, and the thumbnails in them, when the program starts. When
it cannot be started, say so in VIEW."
  (handler-case (open-entry browser entry)
    (error (condition)
      (alert-pane view (princ-to-string condition)))))

(defun act-open (view entry)
  "Open ENTRY in VIEW: a directory is listed in the background, as
ACT-LOAD does, a file that yogi opens itself is shown in the pane (see
*ENTRY-OPEN-FUNCTIONS*), and anything else is opened with its program."
  (let ((browser (pane-directory view)))
    (cond ((entry-directory-p entry)
           (act-load view (entry-path entry)
                     (lambda () (open-entry browser entry))))
          ((some (lambda (function) (funcall function view entry))
                 *entry-open-functions*))
          (t (open-externally view browser entry)))))

(defun toggle-hidden-listing (view)
  "List the hidden entries of the directory of VIEW if they were left
out, and leave them out if they were listed, listing in the background
as ACT-LOAD does."
  (let ((browser (pane-directory view)))
    (act-load view (directory-location browser)
              (lambda () (toggle-hidden browser))
              :show-hidden (not (directory-show-hidden-p browser)))))

(defun sort-listing-by (view order)
  "List the directory of VIEW in ORDER, one of *SORT-ORDERS*, and show
it, with the point kept on the entry it was on."
  (act view (lambda () (sort-directory (pane-directory view) order))))

;;; Frame

(defclass frame ()
  ((maker :initarg :maker :initform nil :reader frame-maker
          :documentation "A function that returns a pane for a
directory buffer and the mode to show its entries in.")
   (views :initform '() :accessor frame-views
          :documentation "The panes, from left to right.")
   (active :initform nil :accessor frame-active
           :documentation "The pane the keys are for.")
   (prefix :initform nil :accessor frame-prefix
           :documentation "The chords of the keys of a prefix, such as
Control+X, while the key that goes with it is awaited, or NIL.")
   (zone :initform :pane :accessor frame-zone
         :documentation "The part of the window that has the focus:
:PANE, :SHELF or :BAR.")
   (echelon :initform nil :accessor frame-echelon
            :documentation "A function with no arguments that makes the
echelon say what it should of the active pane, or NIL.")
   (reset :initform nil :accessor frame-reset
          :documentation "A function with no arguments that puts the
layout of the window back to its default, or NIL.")
   (toggle :initform nil :accessor frame-toggle
           :documentation "A function with no arguments that shows the
sidebar, or hides it, or NIL.")
   (rail :initform '() :accessor frame-rail
         :documentation "The views of the rail, the rail entries of the
core, each with the basket of this window.")
   (layout :initform "places" :accessor frame-layout
           :documentation "The name of the view of the rail that the
panes of the window are laid out for, as ENTER-RAIL-VIEW of the landings
keeps it.")
   (memory :initform (make-hash-table :test #'equal)
           :accessor frame-memory
           :documentation "The file that the main area showed when a view
was left, by the name of the view, to bring it back when the view is
entered again. A view that showed no file has none.")
   (layouts :initform (make-hash-table :test #'equal)
            :accessor frame-layouts
            :documentation "What the second pane showed when a view was
left with the window split, by the name of the view, to bring it back
when the view is entered again."))
  (:documentation "The state of the panes of a window."))


;;; What a toolkit draws

(defgeneric rail-show (frame name)
  (:documentation "Show the page called NAME in the sidebar of FRAME, which
is shown if it was hidden. Return true, or NIL when there is no sidebar."))

(defgeneric rail-current (frame)
  (:documentation "Return the name of the page that the sidebar of FRAME
shows, or NIL when there is no sidebar or it is hidden."))

(defgeneric rail-focus (frame name)
  (:documentation "Give the focus to the page called NAME of FRAME: to the
line of a search, or to the row chosen, or the first one. Return true when
there was something to give it to."))

(defvar *action-basket* nil
  "The basket of the page that an action is being done for, while it is
done, so that a command can tell which part of a page it was asked from,
or NIL when it was not asked from a page, as by a key.")

(defgeneric rail-focus-field (frame name key)
  (:documentation "Give the focus to the input KEY of the page called NAME
of FRAME, as the box to write a message in. Return true when it was there.")
  (:method (frame name key)
    (declare (ignore frame name key))
    nil))

(defgeneric rail-focus-hits (frame name)
  (:documentation "Give the focus to the first row of the list of the page
called NAME of FRAME. Return true when there is one."))

(defgeneric rail-reveal (frame name group)
  (:documentation "Open the GROUP of the fields of the page called NAME
of FRAME."))

(defgeneric split-frame (frame)
  (:documentation "Split the window of FRAME in two, if it is not, with a
new pane to the right that starts where the active one is, and has a
history of its own. The active pane stays the one the keys are for."))

(defgeneric swap-views (frame)
  (:documentation "Put the two panes of FRAME, if there are two, in each
other's places, the left one on the right. The active pane stays the one
the keys are for.")
  (:method ((frame frame))
    nil))

(defgeneric close-view (frame view)
  (:documentation "Close the pane VIEW of FRAME, if there are two. The
other one takes the whole window and becomes the active one."))

(defgeneric mark-views (frame)
  (:documentation "Tell each pane of FRAME whether it is the active one,
and show which, with the header to go with it."))

(defgeneric set-zone (frame zone)
  (:documentation "Say that ZONE, :PANE, :SHELF or :BAR, has the focus in
the window of FRAME, and show it.")
  (:method ((frame frame) zone)
    (setf (frame-zone frame) zone)))


;;; State

(defun remember-view-modes (frame)
  "Keep how the panes of FRAME show their entries, as the settings of the
left and the right pane, for the next run to start with. With one pane,
only the left setting changes."
  (let ((views (frame-views frame)))
    (setf (setting :left-view-mode) (pane-mode (first views)))
    (when (second views)
      (setf (setting :right-view-mode) (pane-mode (second views))))))

(defun frame-history (frame)
  "Return the history of the first pane of FRAME, which is the one to
keep from one run to the next."
  (directory-history (pane-directory (first (frame-views frame)))))

(defvar *pane-selected-functions* '()
  "Functions called with the frame when the user selects into a pane,
by clicking in it or by going to another, as the rail needs to know to
follow what the pane shows.")

(defun pane-selected (frame)
  "Tell the *PANE-SELECTED-FUNCTIONS* that the user selected into the
active pane of FRAME."
  (dolist (function *pane-selected-functions*)
    (funcall function frame)))

(defvar *said-functions* '()
  "Functions called with a view, the kind of what was said, :ECHO or
:ALERT, and its text, each time something is said on a status line. The
echelon and the messages are told that way.")

(defvar *alerting* nil
  "True while ALERT-PANE says something, so that ANNOUNCE knows it is an
alert and not an echo.")

(defun announce (view text)
  "Tell the *SAID-FUNCTIONS* that TEXT was said on the status line of
VIEW, as an alert when that is done through ALERT-PANE, else as an echo.
A toolkit's SAY-PANE method calls it."
  (let ((kind (if *alerting* :alert :echo)))
    (dolist (function *said-functions*)
      (funcall function view kind text))))

(defun alert-pane (view text)
  "Say TEXT on the status line of the pane VIEW as an alert, which the
bell shows and lists: a failure, or the end of something that ran. What
a command does, which is its echo, is said with SAY-PANE."
  (let ((*alerting* t))
    (say-pane view text)))

(defun say (frame text)
  "Echo TEXT on the status line of the active pane of FRAME: what a
command did, which the echelon shows for a few seconds."
  (say-pane (frame-active frame) text))

(defun alert (frame text)
  "Say TEXT as an alert, in the active pane of FRAME. See ALERT-PANE."
  (alert-pane (frame-active frame) text))

(defun select-view (frame view)
  "Make VIEW the active pane of FRAME: show it in the header and the
sidebar, and give it the keys."
  (setf (frame-active frame) view)
  (mark-views frame)
  (show-browser view)
  (focus-entries view)
  (pane-selected frame))

(defun other-view (frame)
  "Return the pane of FRAME that is not the active one, or NIL."
  (first (remove (frame-active frame) (frame-views frame))))

(defun keep-view (frame)
  "Close the pane of FRAME that is not the active one, if there is one."
  (let ((other (other-view frame)))
    (when other
      (close-view frame other))))

(defun toggle-split (frame)
  "Split the window of FRAME in two, or if it is, close the other pane."
  (if (rest (frame-views frame))
      (keep-view frame)
      (split-frame frame)))


;;; Commands

(define-command :other-pane (frame)
  "Select the other pane, if there are two."
  (when (other-view frame)
    (select-view frame (other-view frame))))

(define-command :split-pane (frame)
  "Split the window in two, with a new pane to the right."
  (split-frame frame))

(define-command :close-pane (frame)
  "Close the active pane, if there are two."
  (close-view frame (frame-active frame)))

(define-command :keep-pane (frame)
  "Close the pane that is not the active one, if there are two."
  (keep-view frame))

(define-command :reset-layout (frame)
  "Put the layout of the window, and the mode of each pane, back to the
default."
  (if (frame-reset frame)
      (funcall (frame-reset frame))
      (say frame "Nothing to reset")))

(define-command :quit (frame)
  "Give up a key that waits for the one that goes with it."
  (say frame "Quit"))

(bind-key :frame "Tab" :other-pane)
(bind-key :frame "C-x 3" :split-pane)
(bind-key :frame "C-x 0" :close-pane)
(bind-key :frame "C-x 1" :keep-pane)
(bind-key :frame "C-x g" :reset-layout)
(bind-key :frame "C-g" :quit)

(defun frame-key (frame keyval state)
  "Do what the key with the key value KEYVAL does for the panes of
FRAME, as the :FRAME keymap has it, if it does anything. Return true if
it did. Nothing is done while the location is being typed or a question
is open. After the keys of a prefix, such as Control+X, the key that goes
with it is awaited; Control+G gives that up."
  (let ((view (frame-active frame)))
    (cond ((or (pane-typing-p view) (pane-prompt view)
               (and (pane-editing-p view)
                    (null (frame-prefix frame))
                    (equal "Tab" (chord-string keyval state))))
           (setf (frame-prefix frame) nil)
           nil)
          (t
           (when (frame-prefix frame)
             (show-status view))
           (multiple-value-bind (pending used undefined)
               (dispatch-key :frame (frame-prefix frame) keyval state frame)
             (setf (frame-prefix frame) pending)
             (cond (undefined
                    (say frame (if (equal (car (last undefined)) "C-g")
                                   "Quit"
                                   (format nil "~A is undefined"
                                           (keys-string undefined)))))
                   (pending
                    (say frame (format nil "~A -" (keys-string pending)))))
             used)))))
