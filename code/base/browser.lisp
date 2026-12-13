(defpackage :yogi/base/browser
  (:use :cl)
  (:import-from :yogi/base/paths
                #:home-directory
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/base/files
                #:entry
                #:entry-directory-p
                #:entry-path
                #:list-directory
                #:unreadable-directory)
  (:import-from :yogi/base/history
                #:can-step-back-p
                #:can-step-forward-p
                #:history-current
                #:jump-to
                #:make-history
                #:node-active
                #:node-parent
                #:node-path
                #:step-forward
                #:visit)
  (:export #:browser
           #:make-browser
           #:browser-location
           #:browser-entries
           #:browser-history
           #:browser-marks
           #:browser-show-hidden-p
           #:navigate
           #:go-up
           #:go-back
           #:go-forward
           #:go-to-place
           #:refresh
           #:call-with-listing
           #:toggle-hidden
           #:can-go-up-p
           #:can-go-back-p
           #:can-go-forward-p
           #:entry-marked-p
           #:marked-entries
           #:mark-entry
           #:unmark-entry
           #:toggle-mark
           #:unmark-all
           #:invert-marks
           #:open-entry
           #:open-file)
  (:documentation "Where a user is in the file system, and the places
visited on the way, kept as a tree (see YOGI/BASE/HISTORY): everything a
file manager window needs to know that is not about drawing.

A move that fails, because the directory cannot be read, signals
YOGI/BASE/FILES:UNREADABLE-DIRECTORY and leaves the browser as it was."))

(in-package :yogi/base/browser)


;;; Code:

(defstruct (browser (:constructor %make-browser) (:copier nil))
  "The state of one file manager window. LOCATION is the directory shown
and ENTRIES what it holds. HISTORY is the tree of places visited, and
its current place is always LOCATION. MARKS are the paths of the entries
the user has marked. SHOW-HIDDEN-P says whether entries that start with
a dot are listed."
  (location "/" :type string)
  (entries '() :type list)
  (history nil :read-only t)
  (marks '() :type list)
  (show-hidden-p nil))

(defun make-browser (&key (location (home-directory)) show-hidden-p
                       history)
  "Return a browser at LOCATION, which defaults to the home directory.
HISTORY is a history to carry on, say one loaded from a file; LOCATION is
visited from where it left off. Without one, the history starts at
LOCATION. Signal UNREADABLE-DIRECTORY when LOCATION cannot be read, and
leave HISTORY as it was."
  (let* ((location (normalize-path location))
         (entries (list-directory location :show-hidden show-hidden-p)))
    (%make-browser :location location
                   :entries entries
                   :history (visit (or history (make-history location))
                                   location)
                   :show-hidden-p show-hidden-p)))

(defvar *listing* nil
  "A listing made ahead of time, as a list of the directory, whether it
shows hidden entries, and the entries, or NIL. See CALL-WITH-LISTING.")

(defun call-with-listing (location show-hidden entries function)
  "Call FUNCTION, with the listing ENTRIES of the directory LOCATION,
made with SHOW-HIDDEN, at hand for the first browser that goes there.
Listing a directory can take long, so a window lists it on a thread and
then lets the browser move, which does not have to wait for the disk. A
move to some other place lists it as it always did. Return what FUNCTION
returns."
  (let ((*listing* (list location (and show-hidden t) entries)))
    (funcall function)))

(defun listing-of (location show-hidden)
  "Return the entries of the directory LOCATION: those that were listed
ahead of time for it with the same SHOW-HIDDEN, or else a listing made
now. Signal UNREADABLE-DIRECTORY when it cannot be read."
  (if (and *listing*
           (string= location (first *listing*))
           (eq (and show-hidden t) (second *listing*)))
      (third *listing*)
      (list-directory location :show-hidden show-hidden)))

(defun load-location (browser location
                      &key (show-hidden (browser-show-hidden-p browser)))
  "Make LOCATION the place of BROWSER, listed with SHOW-HIDDEN. The marks
are dropped when LOCATION is another place than before, and when it is
the same, kept for the entries still listed. Nothing changes when
LOCATION cannot be read."
  (let ((entries (listing-of location show-hidden))
        (same (string= location (browser-location browser))))
    (setf (browser-marks browser)
          (and same
               (remove-if-not (lambda (path)
                                (find path entries :key #'entry-path
                                                   :test #'string=))
                              (browser-marks browser)))
          (browser-location browser) location
          (browser-entries browser) entries
          (browser-show-hidden-p browser) show-hidden)
    browser))

(defun can-go-up-p (browser)
  "True when the location of BROWSER has a parent directory."
  (string/= (browser-location browser) "/"))

(defun can-go-back-p (browser)
  "True when there is a place to go back to."
  (can-step-back-p (browser-history browser)))

(defun can-go-forward-p (browser)
  "True when going back has left a place to go forward to."
  (can-step-forward-p (browser-history browser)))

(defun refresh (browser)
  "List the location of BROWSER again, to see what changed on disk.
Return BROWSER."
  (load-location browser (browser-location browser)))

(defun navigate (browser path)
  "Go to the directory PATH, a new branch of the history unless it has
been gone to from here before. Going to where BROWSER already is only
lists it again. Return BROWSER."
  (let ((location (normalize-path path)))
    (if (string= location (browser-location browser))
        (refresh browser)
        (progn (load-location browser location)
               (visit (browser-history browser) location)))
    browser))

(defun go-up (browser)
  "Go to the directory that holds the location of BROWSER, unless that is
the root. Return BROWSER."
  (if (can-go-up-p browser)
      (navigate browser (parent-directory (browser-location browser)))
      browser))

(defun go-to-place (browser place)
  "Go to PLACE, a place in the history of BROWSER, from any branch.
Nothing changes when it cannot be read. Return BROWSER."
  (load-location browser (node-path place))
  (jump-to (browser-history browser) place)
  browser)

(defun go-back (browser)
  "Go to the place that this one was reached from, if any. A place that
cannot be read any more, such as a drive that was taken out, is passed
over for the one before it. Return BROWSER."
  (loop :for place := (node-parent (history-current
                                    (browser-history browser)))
          :then (node-parent place)
        :while place
        :do (handler-case (progn (go-to-place browser place)
                                 (return))
              (unreadable-directory ())))
  browser)

(defun go-forward (browser)
  "Undo a GO-BACK, if there is one to undo. Nothing changes when that
place cannot be read. Return BROWSER."
  (when (can-go-forward-p browser)
    (go-to-place browser (node-active (history-current
                                       (browser-history browser)))))
  browser)

(defun toggle-hidden (browser)
  "List entries that start with a dot if they were left out, and leave
them out if they were listed. Return BROWSER."
  (load-location browser (browser-location browser)
                 :show-hidden (not (browser-show-hidden-p browser))))


;;; Marks

(defun entry-marked-p (browser entry)
  "True when ENTRY is marked in BROWSER."
  (and (member (entry-path entry) (browser-marks browser)
               :test #'string=)
       t))

(defun mark-entry (browser entry)
  "Mark ENTRY, if it is not marked. Return BROWSER."
  (pushnew (entry-path entry) (browser-marks browser) :test #'string=)
  browser)

(defun unmark-entry (browser entry)
  "Take the mark off ENTRY, if it has one. Return BROWSER."
  (setf (browser-marks browser)
        (remove (entry-path entry) (browser-marks browser)
                :test #'string=))
  browser)

(defun toggle-mark (browser entry)
  "Mark ENTRY if it is not marked, else take its mark off. Return
BROWSER."
  (if (entry-marked-p browser entry)
      (unmark-entry browser entry)
      (mark-entry browser entry)))

(defun unmark-all (browser)
  "Take every mark off. Return BROWSER."
  (setf (browser-marks browser) '())
  browser)

(defun invert-marks (browser)
  "Mark the entries that are not marked and take the marks off the ones
that are. Return BROWSER."
  (setf (browser-marks browser)
        (loop :for entry :in (browser-entries browser)
              :unless (entry-marked-p browser entry)
                :collect (entry-path entry)))
  browser)

(defun marked-entries (browser)
  "Return the marked entries of BROWSER, in the order they are listed."
  (remove-if-not (lambda (entry) (entry-marked-p browser entry))
                 (browser-entries browser)))


;;; Extension Points

(defgeneric open-entry (browser entry)
  (:documentation "Do what a double click on ENTRY does in BROWSER.
A directory becomes the location; anything else goes to OPEN-FILE.
Define a method to change what some kind of entry does."))

(defgeneric open-file (entry)
  (:documentation "Open the file ENTRY with the program the desktop has
chosen for it. The value is of no use. Define a method to open some
kind of entry another way."))

(defmethod open-entry (browser (entry entry))
  (if (entry-directory-p entry)
      (navigate browser (entry-path entry))
      (open-file entry))
  browser)

(defmethod open-file ((entry entry))
  (uiop:launch-program (list "xdg-open" (entry-path entry))
                       :input nil :output nil :error-output nil)
  nil)
