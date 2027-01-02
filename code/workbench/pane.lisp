(defpackage :yogi/workbench/pane
  (:use :cl)
  (:import-from :yogi/core/dired
                #:call-with-listing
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
                #:define-setting)
  (:export #:*entry-open-functions*
           #:pane
           #:pane-directory
           #:pane-directories
           #:directory-buffers
           #:note-directory
           #:directory-owner
           #:drop-directory
           #:pane-mode
           #:pane-entries
           #:pane-by-name
           #:pane-baskets
           #:pane-list-location
           #:pane-prompt
           #:pane-find
           #:pane-frame
           #:pane-zone-function
           #:pane-sidebar-list-function
           #:pane-status-line-function
           #:pane-buffer
           #:pane-editors
           #:pane-peer
           #:pane-back
           #:pane-active-p
           #:pane-listing-p
           #:pane-editing-p
           #:*sidebar-typing*
           #:*file-opened-functions*
           #:*saving-functions*
           #:*saved-functions*
           #:*files-changed-functions*
           #:sidebar-list-focused-p
           #:focus-zone
           #:refresh-status-line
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
           #:pane-columns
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
           #:*entering-entry*
           #:*entry-scope-function*
           #:*rest-function*)
  (:documentation "The pane: what one view of a directory or a buffer is,
what a toolkit draws for it, and what the user does in it, such as opening
and listing."))

(in-package :yogi/workbench/pane)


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
   (directories :initform '() :accessor pane-directories
                :documentation "The directory buffers the pane has when it
has more than the one it browses, in the order they were made. Use
DIRECTORY-BUFFERS, which has them all.")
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
   (sidebar-list-function :initform nil :accessor pane-sidebar-list-function
                        :documentation "What the frame sets, to say
whether a list of the sidebar has the focus.")
   (status-line-function :initform nil :accessor pane-status-line-function
                     :documentation "What the frame sets, to have the
status line say it again.")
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

(defvar *directory-owners* (make-hash-table :test #'eq :weakness :key)
  "The pane that each directory buffer of a pane that has several belongs
to.")

(defun directory-buffers (view)
  "Return all the directory buffers of the pane VIEW, in the order they
were made: the one it browses, and the others it keeps."
  (let ((list (pane-directories view))
        (current (pane-directory view)))
    (if (or (null current) (member current list))
        list
        (append list (list current)))))

(defun note-directory (view buffer)
  "Make the directory BUFFER one of the directory buffers of the pane VIEW,
which keeps it as its own. Return BUFFER."
  (let ((all (directory-buffers view)))
    (setf (pane-directories view)
          (if (member buffer all) all (append all (list buffer))))
    (dolist (one (pane-directories view))
      (setf (gethash one *directory-owners*) view)))
  buffer)

(defun directory-owner (buffer)
  "Return the pane that has the directory BUFFER among its directory
buffers when it has several, else NIL."
  (let ((view (gethash buffer *directory-owners*)))
    (and view (member buffer (pane-directories view)) view)))

(defun drop-directory (view buffer)
  "Take the directory BUFFER off the directory buffers of the pane VIEW,
and return what it browses after that: BUFFER when it is the only one,
which is kept, else the one it goes on with, the one before BUFFER, or
the first."
  (let* ((all (directory-buffers view))
         (at (position buffer all)))
    (cond ((or (null at) (null (rest all))) buffer)
          (t
           (let ((rest (remove buffer all)))
             (remhash buffer *directory-owners*)
             (setf (pane-directories view) rest)
             (when (eq buffer (pane-directory view))
               (setf (pane-directory view)
                     (nth (max 0 (1- at)) rest)))
             (pane-directory view))))))

(defvar *entering-entry* nil
  "The name of the view of the rail that is being entered, while it shows
what it remembered, so that a file is noted as shown by it and not by the
view that is left. NIL at other times.")

(defvar *entry-scope-function* nil
  "A function of a window and the name of a view of the rail that returns
the name of what the view is for now, as the context of the places or the
project of Scribe, or NIL for none, so that a file is noted as opened
while that was there. NIL when the views have no such thing.")

(defvar *rest-function* nil
  "A function of a pane that returns the buffer it rests on when what it
showed is closed and there is nothing to go back to, as the page of the
view of the rail that it is laid out for, or NIL to go to its directory.
NIL when the views have no such thing.")

(defvar *sidebar-typing* nil
  "True while a name is typed in a row of a list of the sidebar, so that
the keys of the list leave the keys alone.")

(defvar *file-opened-functions* '()
  "Functions called with the path of a file that was opened in a pane,
as the project follows the files that are opened.")

(defvar *files-changed-functions* '()
  "Functions called with a pane after files were made, copied, moved or
removed from it, as the project tree shows what is there.")

(defvar *saving-functions* '()
  "Functions called with a pane and the text buffer that is about to be
written, before its file is, as a text is made clean when it is saved.")

(defvar *saved-functions* '()
  "Functions called with a pane and the text buffer that was written from
it, after a file is written, as the config file is read again.")

(defun sidebar-list-focused-p (view)
  "True when a list of the sidebar has the focus, so that the keys of the
directory in VIEW are not for it."
  (let ((function (pane-sidebar-list-function view)))
    (and function (funcall function))))

(defun pane-listing-p (view)
  "True when the pane VIEW shows a directory, and not a text or the
messages."
  (eq (buffer-kind (pane-buffer view)) :directory))

(defun pane-editing-p (view)
  "True when the pane VIEW shows the text of a file, which is typed in."
  (eq (buffer-kind (pane-buffer view)) :text))

(defun focus-zone (view zone)
  "Tell the frame of VIEW that ZONE has the focus: :PANE, :SIDEBAR or :BAR.
That part of the window shows a border. Do nothing when VIEW has no
frame."
  (let ((function (pane-zone-function view)))
    (when function
      (funcall function zone))))

(defun refresh-status-line (view)
  "Have the status line of the window of VIEW say again what it says about
the active pane. Do nothing when VIEW has no frame."
  (let ((function (pane-status-line-function view)))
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

(defgeneric pane-columns (view)
  (:documentation "Return how many entries VIEW has in a row: one for a
list, and the number across for a grid.")
  (:method (view)
    1))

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

(defvar *said-functions* '()
  "Functions called with a view, the kind of what was said, :ECHO or
:ALERT, and its text, each time something is said on a status line. The
status line and the messages are told that way.")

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
