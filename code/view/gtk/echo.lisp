(defpackage :yogi/view/gtk/echo
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:box-append
                #:button-label
                #:connect
                #:label-ellipsize
                #:label-text
                #:label-xalign
                #:make-box
                #:make-button
                #:make-label
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-tooltip-text
                #:widget-visible-p)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-name
                #:text-buffer-modified-p)
  (:import-from :yogi/core/mode
                #:buffer-mode
                #:mode-label)
  (:import-from :yogi/core/dired
                #:directory-entries
                #:directory-location
                #:directory-marks
                #:directory-show-hidden-p
                #:toggle-hidden)
  (:import-from :yogi/core/process
                #:disable-doas
                #:doas-active-p)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-size
                #:free-space)
  (:import-from :yogi/core/dired
                #:human-size)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:toggle-hidden-listing
                #:browser-view-directory
                #:browser-view-buffer
                #:browser-view-listing-p
                #:browser-view-mode
                #:browser-view-status-label
                #:refresh-echo
                #:resolve-view)
  (:import-from :yogi/view/gtk/listing
                #:entry-at-point
                #:toggle-view-mode)
  (:export #:define-segment
           #:segment-names
           #:segment-text
           #:items-text
           #:make-echo-area)
  (:documentation "The echo area: a bar along the bottom of the window,
as a code editor has, with a line of small segments that say how things
stand.

The left side is yogi's own, and is where searches and commands will
speak. The right side is about the active pane, from how many entries it
lists and how much room is free to how they are shown, so that a state
sits next to what it changes. The mode of a pane is the last of them,
at the right end: how a directory is shown, or the mode of a text, after
the name of the buffer. A segment is defined with DEFINE-SEGMENT,
from a function that returns its text for a view, and none when it has
nothing to say. One
that has a function to call when it is clicked is a button, so that a
mode can be changed from where it is shown.

What a segment says comes from the active pane at that moment, so the
window asks the echo area to say it again whenever that may have
changed."))

(in-package :yogi/view/gtk/echo)


;;; Code:

(defconstant +ellipsize-end+ 3
  "The value of Pango's ellipsize mode that cuts a long text at its end.")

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
                (directory-location (browser-view-directory view)))))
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
    (let ((text (label-text (browser-view-status-label view))))
      (and (plusp (length text)) text)))
  :tooltip "What the last command said")

(defun listing-only (function)
  "Return a function of a view that says what FUNCTION says for it when
the pane shows a directory, and nothing when it shows a text, which has
no entries, no size and no hidden files."
  (lambda (view)
    (and (browser-view-listing-p view)
         (funcall function view))))

(define-segment :buffer :right 35
  (lambda (view)
    (let ((buffer (browser-view-buffer view)))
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
    (let ((buffer (browser-view-buffer view)))
      (and (eq (buffer-kind buffer) :text)
           (mode-label (buffer-mode buffer)))))
  :tooltip "The mode of the text")

(define-segment :view-mode :right 100
  (listing-only
   (lambda (view)
     (if (eq (browser-view-mode view) :grid) "Grid" "List")))
  :click #'toggle-view-mode
  :tooltip "Switch between list and grid")

(define-segment :hidden :right 30
  (listing-only
   (lambda (view)
     (and (directory-show-hidden-p (browser-view-directory view))
          "Hidden files shown")))
  :click (lambda (view)
           (toggle-hidden-listing view))
  :tooltip "Hide the hidden files")

(define-segment :selection :right 0 (listing-only #'selection-text)
  :tooltip "Size of the selected file")

(define-segment :items :right 10
  (listing-only
   (lambda (view) (items-text (browser-view-directory view))))
  :tooltip "Entries in this folder")

(define-segment :free :right 20 (listing-only #'free-text)
  :tooltip "Space free where this folder is")


;;; The Widget

(defun make-segment-widget (segment source)
  "Return the widget of SEGMENT, and a function that sets its text. It is
a flat button when SEGMENT has a function for a click, which is called
with the view that SOURCE stands for then, else a label."
  (let ((click (segment-click segment)))
    (if click
        (let ((button (make-button :label "")))
          (widget-add-css-class button "flat")
          (widget-add-css-class button "echo-segment")
          (connect button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (funcall click (resolve-view source))))
          (values button (lambda (text) (setf (button-label button) text))))
        (let ((label (make-label :str "")))
          (widget-add-css-class label "echo-segment")
          (setf (label-ellipsize label) +ellipsize-end+
                (label-xalign label) 0.0)
          (values label (lambda (text) (setf (label-text label) text)))))))

(defun make-echo-area (source)
  "Return the echo area for the window of the view that SOURCE stands
for, and a function of no arguments that makes it say what it should of
that view now. The segments of the left side are at the left, and those
of the right side at the right."
  (let ((bar (make-box :orientation +orientation-horizontal+ :spacing 2))
        (left (make-box :orientation +orientation-horizontal+ :spacing 6))
        (right (make-box :orientation +orientation-horizontal+
                         :spacing 6))
        (spacer (make-box :orientation +orientation-horizontal+ :spacing 0))
        (shown '()))
    (setf (widget-hexpand-p spacer) t
          (widget-hexpand-p left) t)
    (widget-add-css-class bar "echo-area")
    (flet ((add (box segment)
             (multiple-value-bind (widget setter)
                 (make-segment-widget segment source)
               (when (segment-tooltip segment)
                 (setf (widget-tooltip-text widget)
                       (segment-tooltip segment)))
               (setf (widget-visible-p widget) nil)
               (box-append box widget)
               (push (list segment widget setter) shown))))
      (dolist (segment (side-segments :left))
        (add left segment))
      (dolist (segment (side-segments :right))
        (add right segment)))
    (box-append bar left)
    (box-append bar spacer)
    (box-append bar right)
    (values bar
            (lambda ()
              (let ((view (resolve-view source)))
                (dolist (item shown)
                  (destructuring-bind (segment widget setter) item
                    (let ((text (segment-text (segment-name segment)
                                              view)))
                      (setf (widget-visible-p widget) (and text t))
                      (when text
                        (funcall setter text))))))))))
