(defpackage :yogi/ui/gtk/basket-rows
  (:use :cl)
  (:import-from :gtk
                #:+policy-type-automatic+
                #:+policy-type-external+
                #:connect
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-index
                #:list-box-select-row
                #:list-box-selected-row
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:scrolled-window-min-content-width
                #:scrolled-window-policy
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-height
                #:widget-translate-coordinates
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-vexpand-p)
  (:import-from :yogi/workbench/rows
                #:row-space)
  (:import-from :yogi/core/basket
                #:basket-rows
                #:item-heading-p
                #:item-key
                #:item-name
                #:item-peek
                #:row-item)
  (:import-from :yogi/workbench/basket
                #:activate-item
                #:do-action
                #:heading-rows
                #:page
                #:page-basket
                #:page-keep
                #:page-rows)
  (:import-from :yogi/ui/gtk/basket-page
                #:after-fill
                #:page-clicked
                #:page-list-box
                #:page-scroller
                #:page-buttons)
  (:import-from :yogi/ui/gtk/basket-items
                #:make-item-widget)
  (:import-from :yogi/ui/gtk/basket-widgets
                #:make-heading-row)
  (:export #:item-row-widget
           #:focused-key
           #:scroll-state
           #:restore-scroll
           #:scroll-to-row
           #:fill-rows
           #:+row-space-priority+
           #:fit-row-space
           #:watch-row-space
           #:make-rows-list)
  (:documentation "The rows of a page: making them again from the basket,
keeping the scroll and the chosen row, and the room under the last row."))

(in-package :yogi/ui/gtk/basket-rows)


;;; Code:

(defun item-row-widget (page pair)
  "Return the widget of a row of PAGE, from PAIR, a (ROW . OWNER)."
  (destructuring-bind (row . owner) pair
    (let ((item (row-item row)))
      (if (item-heading-p item)
          (make-heading-row (item-name item))
          (make-item-widget item page (or owner (page-basket page)) row)))))

(defun clicked-lately-p (page)
  "True when a heading of PAGE was toggled by a click a moment ago, whose
activation of the row is then not wanted."
  (< (- (get-internal-real-time) (page-clicked page))
     internal-time-units-per-second))

(defun focused-key (page)
  "Return the key of the item of the row of PAGE that has the focus, or NIL
when no row has it. The rows are made again more than once when a basket
is a member of another, and the focus must stay on the row it was on."
  (let* ((row (list-box-selected-row (page-list-box page)))
         (index (and row (list-box-row-index row)))
         (rows (page-rows page)))
    (and row
         (gir:property row "has-focus")
         (< -1 index (length rows))
         (item-key (row-item (car (aref rows index)))))))

(defun scroll-state (widget)
  "Return how far each scrolled window that holds WIDGET is scrolled, as
a list of (ADJUSTMENT . VALUE), for RESTORE-SCROLL."
  (loop :for parent := (gir:invoke (widget 'get-parent))
          :then (gir:invoke (parent 'get-parent))
        :while parent
        :when (equal (gir:invoke (parent 'get-css-name)) "scrolledwindow")
          :collect (let ((adjustment (gir:property parent "vadjustment")))
                     (cons adjustment (gir:property adjustment "value")))))

(defun restore-scroll (state)
  "Scroll the windows as STATE, from SCROLL-STATE, says they were. The
rows of a list are made again when a basket changes, and the list must not
go back to its top each time."
  (loop :for (adjustment . value) :in state
        :do (setf (gir:property adjustment "value") value)))

(defun scroll-to-row (page row)
  "Scroll the list of PAGE so that ROW is in the middle of what is seen."
  (multiple-value-bind (found x y)
      (widget-translate-coordinates row (page-list-box page) 0.0d0 0.0d0)
    (declare (ignore x))
    (when found
      (let* ((adjustment (gir:property (page-scroller page) "vadjustment"))
             (room (- (gir:property adjustment "page-size")
                      (widget-height row))))
        (setf (gir:property adjustment "value")
              (max 0d0 (- y (/ room 2))))))))

(defun fill-rows (page)
  "Make the rows of the list of PAGE again, from its basket. The list stays
scrolled where it was, unless the basket asks for a row to be kept, which is
brought to the middle."
  (let* ((list-box (page-list-box page))
         (basket (page-basket page))
         (pairs (heading-rows (basket-rows basket)))
         (asked (page-keep page))
         (keep (or asked (focused-key page)))
         (scrolled (scroll-state list-box))
         (chosen nil))
    (list-box-remove-all list-box)
    (setf (page-buttons page) '()
          (page-rows page) (coerce pairs 'vector))
    (loop :for pair :in pairs
          :for index :from 0
          :do (let ((widget (item-row-widget page pair))
                    (item (row-item (car pair))))
                (list-box-append list-box widget)
                (when (and keep (not (item-heading-p item))
                           (equal keep (item-key item)))
                  (setf chosen index))))
    (setf (page-keep page) nil)
    (when (some (lambda (pair) (item-peek (row-item (car pair)))) pairs)
      (setf (gir:property list-box "activate-on-single-click") nil))
    (restore-scroll scrolled)
    (when chosen
      (let ((row (list-box-get-row-at-index list-box chosen)))
        (when row
          (list-box-select-row list-box row)
          (widget-grab-focus row)
          (restore-scroll scrolled)
          (when asked
            (glib:idle-add (lambda ()
                             (scroll-to-row page row)
                             nil))))))
    (after-fill basket page)
    (not (null pairs))))

(defconstant +row-space-priority+ 100
  "The priority at which the room under the last row is fitted: once the
window has laid out what it shows, and before it draws it.")

(defun fit-row-space (scroller list-box)
  "Give LIST-BOX, in SCROLLER, the blank room under its last row that
ROW-SPACE says, so that the rows keep their place when the section changes
its height."
  (let* ((adjustment (gir:property scroller "vadjustment"))
         (first (list-box-get-row-at-index list-box 0))
         (margin (widget-margin-bottom list-box))
         (wanted (row-space
                  (gir:property adjustment "page-size")
                  (gir:property adjustment "upper")
                  margin
                  (and first (widget-height first))
                  (eql (nth-value 2 (gir:invoke (scroller 'get-policy)))
                       +policy-type-automatic+))))
    (unless (eql wanted margin)
      (setf (widget-margin-bottom list-box) wanted))))

(defun watch-row-space (scroller list-box)
  "Fit the room under the last row of LIST-BOX, in SCROLLER, whenever the
height of the section or of its rows changes, once for any number of
changes."
  (let* ((pending nil)
         (fit (lambda (&rest arguments)
                (declare (ignore arguments))
                (unless pending
                  (setf pending t)
                  (glib:idle-add
                   (lambda ()
                     (setf pending nil)
                     (fit-row-space scroller list-box)
                     nil)
                   +row-space-priority+))))
         (adjustment (gir:property scroller "vadjustment")))
    (connect adjustment "notify::page-size" fit)
    (connect adjustment "notify::upper" fit)))

(defun make-rows-list (page)
  "Return the scrolled window of the rows of PAGE, which sets its list."
  (let ((list-box (make-list-box))
        (scroller (make-scrolled-window)))
    (widget-add-css-class list-box "navigation-sidebar")
    (setf (page-list-box page) list-box
          (page-scroller page) scroller
          (scrolled-window-min-content-width scroller) 120
          (scrolled-window-policy scroller)
          (list +policy-type-external+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (widget-hexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (watch-row-space scroller list-box)
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let ((index (list-box-row-index row)))
                 (when (< -1 index (length (page-rows page)))
                   (let ((item (row-item (car (aref (page-rows page)
                                                    index)))))
                     (unless (and (item-heading-p item)
                                  (clicked-lately-p page))
                       (activate-item page item)))))))
    (connect list-box "row-selected"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when row
                 (let ((index (list-box-row-index row)))
                   (when (< -1 index (length (page-rows page)))
                     (let ((peek (item-peek
                                  (row-item (car (aref (page-rows page)
                                                       index))))))
                       (when peek
                         (do-action page peek))))))))
    scroller))
