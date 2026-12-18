(defpackage :yogi/view/echo
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-name
                #:text-buffer-modified-p)
  (:import-from :yogi/core/mode
                #:buffer-mode
                #:mode-label)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:directory-marks
                #:directory-location
                #:directory-show-hidden-p
                #:human-size)
  (:import-from :yogi/core/process
                #:disable-doas
                #:doas-active-p)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-size
                #:free-space)
  (:import-from :yogi/view/pane
                #:entry-at-point
                #:pane-buffer
                #:pane-directory
                #:pane-listing-p
                #:pane-mode
                #:refresh-echo
                #:status-text
                #:toggle-hidden-listing
                #:toggle-view-mode)
  (:export #:segment
           #:segment-name
           #:segment-side
           #:segment-order
           #:segment-say
           #:segment-click
           #:segment-tooltip
           #:define-segment
           #:side-segments
           #:segment-names
           #:segment-text
           #:items-text)
  (:documentation "What the echo area says: a line of small segments that
say how things stand, as a code editor has along the bottom of its window.

The left side is yogi's own, and is where searches and commands will
speak. The right side is about the active pane, from how many entries it
lists and how much room is free to how they are shown, so that a state
sits next to what it changes. The mode of a pane is the last of them,
at the right end: how a directory is shown, or the mode of a text, after
the name of the buffer. A segment is defined with DEFINE-SEGMENT,
from a function that returns its text for a view, and none when it has
nothing to say. One that has a function to call when it is clicked is a
button, so that a mode can be changed from where it is shown.

What a segment says comes from the active pane at that moment, so the
window asks the echo area to say it again whenever that may have
changed. A toolkit draws the segments."))

(in-package :yogi/view/echo)


;;; Code:

(defstruct (segment (:conc-name segment-) (:copier nil))
  "One thing the echo area says. NAME is a keyword, SIDE :LEFT or :RIGHT,
and ORDER puts it among the others of its side, the lowest first. SAY is
a function of a view that returns the words, or NIL for none, CLICK a
function of a view to call on a click, or NIL, and TOOLTIP what a pointer
resting on it is told."
  (name nil :read-only t)
  (side :left :read-only t)
  (order 0 :read-only t)
  (say nil :read-only t)
  (click nil :read-only t)
  (tooltip nil :read-only t))

(defvar *segments* '()
  "The segments that are defined, in no particular order.")

(defun define-segment (name side order text &key click tooltip)
  "Define the segment NAME, which goes on SIDE, :LEFT or :RIGHT, at
ORDER. TEXT is a function of a view that returns what it says, or NIL.
CLICK, a function of a view, makes it a button. Defining a name again
replaces it. Return NAME."
  (check-type name keyword)
  (check-type side (member :left :right))
  (setf *segments* (remove name *segments* :key #'segment-name))
  (push (make-segment :name name :side side :order order :say text
                      :click click :tooltip tooltip)
        *segments*)
  name)

(defun side-segments (side)
  "Return the segments on SIDE, :LEFT or :RIGHT, in the order they are
shown."
  (sort (remove side *segments* :key #'segment-side :test-not #'eq)
        #'< :key #'segment-order))

(defun segment-names (side)
  "Return the names of the segments on SIDE, :LEFT or :RIGHT, in the
order they are shown."
  (mapcar #'segment-name (side-segments side)))

(defun segment-text (name view)
  "Return what the segment NAME says about VIEW, or NIL when it says
nothing or an error stops it, which never reaches the window."
  (let ((segment (find name *segments* :key #'segment-name)))
    (and segment
         (handler-case (funcall (segment-say segment) view)
           (error () nil)))))


;;; What the Segments Say

(defun items-text (browser)
  "Return how many entries BROWSER lists, and how many of them are
marked."
  (format nil "~D item~:P~@[, ~D marked~]"
          (length (directory-entries browser))
          (and (directory-marks browser) (length (directory-marks browser)))))

(defvar *free-space* (make-hash-table :test #'equal)
  "What FREE-TEXT knows: the time free space was asked for, and the
answer, by place.")

(defun cached-free-space (place)
  "Return the free space where PLACE is, asking again only when the last
answer is more than a few seconds old, since the echo area asks often."
  (let ((known (gethash place *free-space*))
        (now (get-universal-time)))
    (if (and known (< (- now (car known)) 5))
        (cdr known)
        (cdr (setf (gethash place *free-space*)
                   (cons now (free-space place)))))))

(defun free-text (view)
  "Return how much space is free where the browser of VIEW is."
  (let ((bytes (cached-free-space
                (directory-location (pane-directory view)))))
    (and bytes (format nil "~A free" (human-size bytes)))))

(defun selection-text (view)
  "Return the size of the selected entry of VIEW, if it is a file."
  (let ((entry (entry-at-point view)))
    (and entry
         (not (entry-directory-p entry))
         (human-size (entry-size entry)))))

(define-segment :yogi :left 0
  (lambda (view)
    (declare (ignore view))
    "Yogi")
  :tooltip "Yogi")

(define-segment :doas :left 5
  (lambda (view)
    (declare (ignore view))
    (and (doas-active-p) "doas"))
  :click (lambda (view)
           (disable-doas)
           (refresh-echo view))
  :tooltip "File operations are done as root; click to stop")

(define-segment :message :left 10
  (lambda (view)
    (let ((text (status-text view)))
      (and (plusp (length text)) text)))
  :tooltip "What the last command said")

(defun listing-only (function)
  "Return a function of a view that says what FUNCTION says for it when
the pane shows a directory, and nothing when it shows a text, which has
no entries, no size and no hidden files."
  (lambda (view)
    (and (pane-listing-p view)
         (funcall function view))))

(define-segment :buffer :right 35
  (lambda (view)
    (let ((buffer (pane-buffer view)))
      (ecase (buffer-kind buffer)
        (:directory nil)
        (:text (format nil "~A~:[~;*~]" (buffer-name buffer)
                       (text-buffer-modified-p buffer)))
        (:search "Search")
        (:welcome "Welcome")
        (:messages "Messages"))))
  :tooltip "What the pane shows")

(define-segment :mode :right 110
  (lambda (view)
    (let ((buffer (pane-buffer view)))
      (and (eq (buffer-kind buffer) :text)
           (mode-label (buffer-mode buffer)))))
  :tooltip "The mode of the text")

(define-segment :view-mode :right 100
  (listing-only
   (lambda (view)
     (if (eq (pane-mode view) :grid) "Grid" "List")))
  :click #'toggle-view-mode
  :tooltip "Switch between list and grid")

(define-segment :hidden :right 30
  (listing-only
   (lambda (view)
     (and (directory-show-hidden-p (pane-directory view))
          "Hidden files shown")))
  :click (lambda (view)
           (toggle-hidden-listing view))
  :tooltip "Hide the hidden files")

(define-segment :selection :right 0 (listing-only #'selection-text)
  :tooltip "Size of the selected file")

(define-segment :items :right 10
  (listing-only
   (lambda (view) (items-text (pane-directory view))))
  :tooltip "Entries in this folder")

(define-segment :free :right 20 (listing-only #'free-text)
  :tooltip "Space free where this folder is")
