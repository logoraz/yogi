(defpackage :yogi/workbench/sections
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:export #:+least-height+
           #:+least-body+
           #:resize-heights
           #:make-claim
           #:claim-open
           #:claim-drawn-open
           #:claim-fixed
           #:claim-role
           #:plan-room
           #:order-sections
           #:section-height-key
           #:remember-section-height
           #:saved-section-height)
  (:documentation "How the sections of a page of the sidebar share its
height, which does not depend on the toolkit that draws them: where a line
that is dragged leaves the sections it sets, which section takes the room
that is left, in what order they are drawn, and the heights that the user
gave them, kept for the next start. The toolkit says what is open and what
was given a height, and does what the plan says."))

(in-package :yogi/workbench/sections)


;;; Code:

(defconstant +least-height+ 24
  "The least height, in pixels, that dragging a line leaves a section.")

(defconstant +least-body+ 120
  "The least height, in pixels, of the body of the section of a nested
basket that takes the room that is left.")

(define-setting :section-heights '()
  :type 'list
  :documentation "The heights, in pixels, that the user gave the sections
of the pages of the sidebar by dragging the line over them, as (NAME .
HEIGHT) pairs, which they have again at the next start.")

(defun resize-heights (high low offset)
  "Return the heights, in pixels, that two sections have when the line
between them is moved by OFFSET pixels, down when it is positive, from
where HIGH, the height of the one over the line, and LOW, that of the one
under it, were: the one over grows by what the other shrinks by, and
neither is left with less than +LEAST-HEIGHT+."
  (let* ((total (+ high low))
         (most (- total +least-height+))
         (new (max +least-height+ (min most (+ high offset)))))
    (values new (- total new))))

(defstruct (claim (:copier nil))
  "What the sharing of room needs to know of a section, its claim. OPEN is
true when it is drawn open and shown, DRAWN-OPEN when it is drawn open,
FIXED when the user gave it a height, and ROLE what BASKET-ROOM-ROLE says
of its basket."
  open drawn-open fixed role)

(defun plan-room (claims)
  "Return, for each of CLAIMS, the sections of a nested basket from the top
down, what it does with the room of the page: :GROW to take what is left,
:THIRD to be a third of the page high, and NIL to be as high as its rows.
Those that have a height of their own are left out of the plan, as NIL.
The last section that is open and has none takes what is left. The
graph (role :GRAPH), when a section is open over it and it has none, is a
third of the page high, and the section over it takes the room. The room
goes to the drives (role :DRIVES), even when shut, when no section under
them is open to take it, so that they stay by the favorites and the shut
sections are at the bottom. The main section (role :MAIN) takes it when it
is open, as the tree of Scribe does, and when it is shut and no other is
open, so that the others are at the bottom."
  (let* ((open (remove-if-not #'claim-open claims))
         (free (remove-if #'claim-fixed open))
         (capped (and (rest open)
                      (find :graph free :key #'claim-role)))
         (found (find-if (lambda (claim) (not (eq claim capped)))
                         free :from-end t))
         (drives (find :drives claims :key #'claim-role))
         (main (find :main claims :key #'claim-role))
         (grower (cond ((and main (not (claim-fixed main))
                             (or (claim-open main) (null found)))
                        main)
                       ((and drives
                             (or (null found) (eq found (first claims)))
                             (not (claim-drawn-open drives))
                             (not (claim-fixed drives)))
                        drives)
                       (t found))))
    (mapcar (lambda (claim)
              (cond ((claim-fixed claim) nil)
                    ((eq claim grower) :grow)
                    ((and (eq claim capped) grower) :third)))
            claims)))

(defun order-sections (sections position pinned open-p)
  "Return SECTIONS in the order they are drawn: the first PINNED of them,
in the order of their baskets, which stay on top, shut or not, and then
those that OPEN-P says are drawn open, and then those that are drawn shut,
each in the order of the baskets, whatever order they were in. POSITION
returns the place of a section in its basket."
  (let* ((sorted (stable-sort (copy-list sections) #'< :key position))
         (rest (nthcdr pinned sorted)))
    (append (subseq sorted 0 (min pinned (length sorted)))
            (remove-if-not open-p rest)
            (remove-if open-p rest))))

(defun section-height-key (page title)
  "Return the name that the height of the section called TITLE, of the page
called PAGE, is kept under in the setting :SECTION-HEIGHTS."
  (format nil "~A/~A" page (string-downcase title)))

(defun remember-section-height (key height)
  "Keep that the user gave the section called KEY the height HEIGHT."
  (setf (setting :section-heights)
        (acons key height
               (remove key (setting :section-heights)
                       :key #'car :test #'string=))))

(defun saved-section-height (key)
  "Return the height that the user left the section called KEY with, or NIL
when there is none to give it."
  (let ((saved (cdr (assoc key (setting :section-heights)
                           :test #'string=))))
    (and (integerp saved) (>= saved +least-height+) saved)))
