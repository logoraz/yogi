(defpackage :yogi/ui/gtk/basket-sections
  (:use :cl)
  (:import-from :gtk
                #:+policy-type-automatic+
                #:+policy-type-external+
                #:+policy-type-never+
                #:connect
                #:make-gesture-drag
                #:scrolled-window-policy
                #:widget-add-controller
                #:widget-height
                #:widget-translate-coordinates
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/workbench/sections
                #:+least-body+
                #:make-claim
                #:plan-room
                #:remember-section-height
                #:resize-heights
                #:saved-section-height
                #:section-height-key)
  (:import-from :yogi/core/basket
                #:basket-raising-p
                #:basket-room-role
                #:basket-busy-p
                #:basket-open-p
                #:basket-title)
  (:import-from :yogi/workbench/basket
                #:fill-page
                #:frame-pages
                #:page
                #:page-basket
                #:page-name)
  (:import-from :yogi/ui/gtk/basket-page
                #:basket-page
                #:page-widget
                #:page-scroller
                #:page-section
                #:page-footers
                #:page-open
                #:page-members-p
                #:page-progress
                #:page-pulse
                #:page-sash
                #:page-heights)
  (:export #:footer-open-p
           #:section-parts
           #:part-widget
           #:part-open-p
           #:visible-parts
           #:update-dividers
           #:part-key
           #:remember-height
           #:restore-heights
           #:fix-height
           #:resize-sections
           #:sash-start
           #:window-y
           #:attach-sash
           #:footer-claim
           #:share-room
           #:reset-sections
           #:update-progress
           #:footer-drawn-open-p)
  (:documentation "How the sections of a page are laid out in the window: which
are shown, the lines between them, the heights the user gave them by dragging a
line, and the sharing of the room that is left. What to do is said by
YOGI/WORKBENCH/SECTIONS; this does it to the widgets."))

(in-package :yogi/ui/gtk/basket-sections)


;;; Code:

(defun footer-open-p (page footer)
  "True when the section of FOOTER, a footer of PAGE, is to be open: as
the user left it, for a member of a nested basket, or as its basket says."
  (if (and (page-members-p page) (not (eq (page-open footer) :unset)))
      (page-open footer)
      (basket-open-p (page-basket footer))))

(defun section-parts (page)
  "Return the pages that draw a section of PAGE, from the top down: PAGE
itself when it has a section, and then its footers."
  (append (and (page-section page) (list page)) (page-footers page)))

(defun part-widget (page part)
  "Return the section that PART, one of the SECTION-PARTS of PAGE, is
drawn in."
  (if (eq part page) (page-section page) (page-widget part)))

(defun part-open-p (part)
  "True when the section of PART shows its body."
  (widget-visible-p (page-scroller part)))

(defun visible-parts (page)
  "Return the SECTION-PARTS of PAGE whose sections are shown."
  (remove-if-not (lambda (part)
                   (widget-visible-p (part-widget page part)))
                 (section-parts page)))

(defun update-dividers (page)
  "Show the line over each section of PAGE that is shown, except over the
first, so that the lines sit only between the sections."
  (let ((first t))
    (dolist (part (section-parts page))
      (when (page-sash part)
        (let ((shown (widget-visible-p (part-widget page part))))
          (setf (widget-visible-p (page-sash part)) (and shown (not first)))
          (when shown
            (setf first nil)))))))

(defun part-key (page part)
  "Return the name that the height of PART, a section of PAGE, is kept
under in the setting :SECTION-HEIGHTS."
  (section-height-key (page-name page)
                      (basket-title (page-basket part))))

(defun remember-height (page part height)
  "Keep that the user gave the section PART of PAGE the height HEIGHT."
  (remember-section-height (part-key page part) height))

(defun restore-heights (page)
  "Give the sections of PAGE the heights that the user left them with."
  (dolist (part (section-parts page))
    (let ((saved (saved-section-height (part-key page part))))
      (when saved
        (fix-height page part saved nil)))))

(defun fix-height (page part height &optional (remember t))
  "Give the body of PART, a section of PAGE, the height HEIGHT, which it
keeps until it is given another, and scrolls if its rows are more. It is
kept for the next start, unless REMEMBER is NIL."
  (when remember
    (remember-height page part height))
  (let ((scroller (page-scroller part)))
    (setf (gethash part (page-heights page)) height
          (scrolled-window-policy scroller)
          (list +policy-type-external+ +policy-type-automatic+)
          (gir:property scroller "height-request") height
          (widget-vexpand-p (part-widget page part)) nil)))

(defun resize-sections (page start offset)
  "Move the line over a section of PAGE by OFFSET pixels, down when it is
positive, from where it was when the drag START, as SASH-START made it.
The section over the line grows by what the one under it shrinks by. A
section that fills the room that is left, as the tree of a project does,
takes up what is left over, and keeps no height of its own."
  (destructuring-bind (above below high low) start
    (multiple-value-bind (new-high new-low)
        (resize-heights high low offset)
      (cond ((eq above page)
             (fix-height page below new-low))
            ((eq below page)
             (fix-height page above new-high))
            (t (fix-height page above new-high)
               (fix-height page below new-low))))))

(defun sash-start (page part)
  "Return what a drag of the line over PART, a section of PAGE, needs to
know: the section over it, PART, and the heights of the bodies of both, or
NIL when either of them is shut, which a line does not move."
  (let* ((parts (visible-parts page))
         (at (position part parts))
         (above (and at (plusp at) (nth (1- at) parts))))
    (and above
         (part-open-p above)
         (part-open-p part)
         (list above part
               (widget-height (page-scroller above))
               (widget-height (page-scroller part))))))

(defun window-y (widget x y)
  "Return the height, in the window, of the point (X, Y) of WIDGET. A line
that is dragged moves with the sections it sets, so what the drag says, as
a distance from where it began in the line, is not the distance that the
pointer went; the window does not move."
  (multiple-value-bind (found at-x at-y)
      (widget-translate-coordinates widget (gtk:widget-root widget) x y)
    (declare (ignore at-x))
    (if found at-y y)))

(defun attach-sash (page part)
  "Let the user drag the line over the section of PART, one of the
SECTION-PARTS of PAGE, to change the height of that section and of the one
over it."
  (let ((sash (page-sash part))
        (drag (make-gesture-drag))
        (start nil)
        (from nil))
    (when sash
      (connect drag "drag-begin"
               (lambda (gesture x y)
                 (declare (ignore gesture))
                 (setf start (sash-start page part)
                       from (list x y (window-y sash x y)))))
      (connect drag "drag-update"
               (lambda (gesture x y)
                 (declare (ignore gesture))
                 (when start
                   (destructuring-bind (begin-x begin-y begin-window) from
                     (resize-sections
                      page start
                      (- (window-y sash (+ begin-x x) (+ begin-y y))
                         begin-window))))))
      (widget-add-controller sash drag))))

(defun footer-claim (page footer)
  "Return what the sharing of room needs to know of FOOTER, a section of
PAGE."
  (make-claim :open (and (footer-drawn-open-p page footer)
                        (widget-visible-p (page-widget footer)))
             :drawn-open (footer-drawn-open-p page footer)
             :fixed (and (gethash footer (page-heights page)) t)
             :role (basket-room-role (page-basket footer))))

(defun share-room (page)
  "Give the room that the window has left to one of the sections of PAGE,
a nested basket, as PLAN-ROOM says: it scrolls its rows, and the sections
under it are pushed to the bottom when it is shut, as the sections of VS
Code are."
  (let ((footers (page-footers page)))
    (loop :for footer :in footers
          :for plan :in (plan-room
                         (mapcar (lambda (footer)
                                   (footer-claim page footer))
                                 footers))
          :unless (gethash footer (page-heights page))
            :do (let* ((scroller (page-scroller footer))
                       (body (gir:invoke (scroller 'get-parent)))
                       (grow (eq plan :grow))
                       (third (and (eq plan :third)
                                   (max +least-body+
                                        (floor (widget-height
                                                (page-widget page))
                                               3)))))
                  (setf (widget-vexpand-p (page-widget footer)) grow
                        (widget-vexpand-p body) grow
                        (widget-vexpand-p scroller) grow
                        (scrolled-window-policy scroller)
                        (list +policy-type-external+
                              (if (or grow third)
                                  +policy-type-automatic+
                                  +policy-type-never+))
                        (gir:property scroller "height-request")
                        (or third -1)
                        (gir:property scroller "min-content-height")
                        (if grow +least-body+ 0))))))

(defun reset-sections (frame)
  "Give the sections of every page of FRAME the heights they have by
default, which forgets what the user gave them by dragging."
  (dolist (page (frame-pages frame))
    (when (typep page 'basket-page)
      (clrhash (page-heights page))
      (dolist (part (section-parts page))
        (setf (gir:property (page-scroller part) "height-request") -1
              (scrolled-window-policy (page-scroller part))
              (if (page-section part)
                  (list +policy-type-external+ +policy-type-never+)
                  (list +policy-type-external+ +policy-type-automatic+))))
      (fill-page page))))

(defun update-progress (page)
  "Show the line under the header of the section of PAGE, and move it,
while its basket is busy, and hide it when it is not."
  (let* ((bar (page-progress page))
         (busy (and bar (basket-busy-p (page-basket page)) t)))
    (when bar
      (setf (widget-visible-p bar) busy)
      (cond ((and busy (null (page-pulse page)))
             (let ((mark (gensym "PULSE")))
               (setf (page-pulse page) mark)
               (glib:timeout-add 50
                                 (lambda ()
                                   (when (eq mark (page-pulse page))
                                     (gir:invoke (bar 'pulse))
                                     t)))))
            ((and (not busy) (page-pulse page))
             (setf (page-pulse page) nil))))))

(defun footer-drawn-open-p (page footer)
  "True when the section of FOOTER, a footer of PAGE, is drawn open. In
the places and the buffers that is whether its body is shown, which an
empty section has not, though it is to be open; elsewhere it is whether it
is to be open."
  (if (and (basket-raising-p (page-basket page))
           (page-scroller footer))
      (widget-visible-p (page-scroller footer))
      (footer-open-p page footer)))
