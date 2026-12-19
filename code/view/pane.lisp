(defpackage :yogi/view/pane
  (:use :cl)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-show-hidden-p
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
                #:list-directory
                #:normalize-path)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:export #:pane
           #:pane-directory
           #:pane-mode
           #:pane-entries
           #:pane-by-name
           #:pane-baskets
           #:pane-list-location
           #:pane-prompt
           #:pane-frame
           #:pane-zone-function
           #:pane-shelf-list-function
           #:pane-echelon-function
           #:pane-buffer
           #:pane-editors
           #:pane-peer
           #:pane-active-p
           #:pane-listing-p
           #:pane-editing-p
           #:*shelf-typing*
           #:*file-opened-functions*
           #:*saved-functions*
           #:shelf-list-focused-p
           #:focus-zone
           #:refresh-echelon
           #:resolve-view
           #:focus-entries
           #:say-pane
           #:status-text
           #:entry-at-point
           #:toggle-view-mode
           #:move-point
           #:refresh-marks
           #:pane-typing-p
           #:call-later
           #:show-browser
           #:show-home
           #:show-status
           #:show-context-menu
           #:act
           #:act-load
           #:act-open
           #:toggle-hidden-listing)
  (:documentation "The state of one pane of a window, whatever draws it:
the directory it browses, the buffer it shows, its entries, the question
asked in it, and the pane beside it. What happens when the user acts on
a pane is here too, such as going to a directory in the background. The
toolkit says how a pane is shown, by methods of the generics here, so
that GTK is one way of drawing a pane and not the only one."))

(in-package :yogi/view/pane)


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
   (peer :initform nil :accessor pane-peer
         :documentation "The other pane, if there is one.")
   (active-p :initform t :accessor pane-active-p
             :documentation "True for the pane the keys are for, which is
every pane there is when there is only one."))
  (:documentation "The state of one pane. A toolkit subclasses it to add
what it draws with."))

(defvar *shelf-typing* nil
  "True while a name is typed in a row of a list of the sidebar, so that
the keys of the list leave the keys alone.")

(defvar *file-opened-functions* '()
  "Functions called with the path of a file that was opened in a pane,
as the project follows the files that are opened.")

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
  (:documentation "Say TEXT on the status line of the pane VIEW."))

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
      (say-pane view (princ-to-string condition))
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
                            (say-pane view (princ-to-string condition))))))
      (call-later view *loading-delay*
                  (lambda ()
                    (when (and (eq (buffer-job home) job)
                               (buffer-busy-p home))
                      (say-pane view (format nil "Listing ~A..."
                                             location)))))
      t)))

(defun act-open (view entry)
  "Open ENTRY in VIEW: a directory is listed in the background, as
ACT-LOAD does, and anything else is opened with its program."
  (let ((browser (pane-directory view)))
    (if (entry-directory-p entry)
        (act-load view (entry-path entry)
                  (lambda () (open-entry browser entry)))
        (act view (lambda () (open-entry browser entry))))))

(defun toggle-hidden-listing (view)
  "List the hidden entries of the directory of VIEW if they were left
out, and leave them out if they were listed, listing in the background
as ACT-LOAD does."
  (let ((browser (pane-directory view)))
    (act-load view (directory-location browser)
              (lambda () (toggle-hidden browser))
              :show-hidden (not (directory-show-hidden-p browser)))))
