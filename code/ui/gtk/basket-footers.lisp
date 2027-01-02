(defpackage :yogi/ui/gtk/basket-footers
  (:use :cl)
  (:import-from :gtk
                #:+policy-type-external+
                #:+policy-type-never+
                #:box-append
                #:box-remove
                #:scrolled-window-policy
                #:widget-add-css-class
                #:widget-margin-bottom
                #:widget-vexpand-p)
  (:import-from :yogi/workbench/sections
                #:order-sections)
  (:import-from :yogi/core/yogit
                #:yogit-section)
  (:import-from :yogi/core/dired-basket
                #:basket-owners
                #:quick-access)
  (:import-from :yogi/core/basket
                #:basket-pinned-count
                #:basket-raising-p
                #:basket-shares-room-p
                #:basket-actions
                #:basket-footers
                #:drives
                #:basket-members
                #:basket-open-p
                #:basket-title
                #:basket-toggled
                #:watch-basket)
  (:import-from :yogi/ui/gtk/watcher
                #:follow-mounts)
  (:import-from :yogi/workbench/basket
                #:fill-page
                #:page
                #:page-basket
                #:schedule-fill)
  (:import-from :yogi/ui/gtk/frame
                #:frame-lists)
  (:import-from :yogi/ui/gtk/basket-page
                #:basket-page
                #:page-widget
                #:page-list-box
                #:page-scroller
                #:page-heading
                #:page-badge
                #:page-show
                #:page-footers
                #:page-footer-box
                #:page-open
                #:page-members-p
                #:page-progress
                #:page-sash
                #:page-heights)
  (:import-from :yogi/ui/gtk/basket-widgets
                #:make-section)
  (:import-from :yogi/ui/gtk/basket-sections
                #:update-dividers
                #:restore-heights
                #:attach-sash
                #:share-room
                #:footer-drawn-open-p)
  (:import-from :yogi/ui/gtk/basket-rows
                #:make-rows-list)
  (:import-from :yogi/ui/gtk/basket-composer
                #:make-composed-body)
  (:import-from :yogi/ui/gtk/basket-inputs
                #:field-button)
  (:export #:make-footer
           #:raise-open-footers
           #:raise-footers
           #:sync-footers
           #:rebuild-footers)
  (:documentation "The sections under a page of a nested basket, each a page of
its own, and their order as they are opened and shut."))

(in-package :yogi/ui/gtk/basket-footers)


;;; Code:

(defun make-footer (frame name basket &optional remember toggled)
  "Return the page of BASKET, one of the footers of the page called NAME
in FRAME, as a section that can be shut. With REMEMBER true the page notes
whether the user has it open, for a basket that has no state of that.
TOGGLED, a function of no arguments, is called after the section is shut or
opened, once the page has noted it."
  (let* ((page (make-instance 'basket-page :frame frame :name name
                                           :basket basket))
         (body (make-rows-list page))
         (list-box (page-list-box page)))
    (declare (ignore body))
    (widget-add-css-class list-box "project-tree")
    (multiple-value-bind (section heading show sash progress badge)
        (make-section (string-upcase (basket-title basket))
                      (if (typep basket 'yogit-section)
                          (make-composed-body page (page-scroller page))
                          (page-scroller page))
                      (basket-open-p basket)
                      :on-toggle (lambda (open)
                                   (when remember
                                     (setf (page-open page) open))
                                   (basket-toggled basket open)
                                   (when toggled
                                     (funcall toggled)))
                      :hover-actions (typep basket 'quick-access)
                      :actions (mapcar (lambda (spec)
                                         (field-button page spec))
                                       (basket-actions basket)))
      (setf (page-heading page) heading
            (page-badge page) badge
            (widget-vexpand-p (page-scroller page)) nil
            (scrolled-window-policy (page-scroller page))
            (list +policy-type-external+ +policy-type-never+)
            (page-widget page) section
            (page-show page) show
            (page-progress page) progress
            (page-sash page) sash))
    (setf (gir:property list-box "activate-on-single-click") t)
    (unless remember
      ;; A footer of its own, as the BASKET of the editor, has room under
      ;; its last row, which is not a section of a nested basket.
      (setf (widget-margin-bottom (page-scroller page)) 24))
    (watch-basket basket (lambda () (schedule-fill page)))
    (when (typep basket 'drives)
      (follow-mounts basket (page-widget page)))
    (when (typep basket 'quick-access)
      (dolist (owner (basket-owners basket))
        (when (typep owner 'drives)
          (follow-mounts owner (page-widget page)))))
    page))

(defun raise-open-footers (page footers)
  "Return FOOTERS, the footers of PAGE, in the order they are drawn, as
ORDER-SECTIONS says."
  (let ((members (basket-members (page-basket page))))
    (order-sections footers
                    (lambda (footer)
                      (position (page-basket footer) members))
                    (basket-pinned-count (page-basket page))
                    (lambda (footer)
                      (footer-drawn-open-p page footer)))))

(defun raise-footers (page)
  "Put the sections of PAGE, a page of places, in the order that
RAISE-OPEN-FOOTERS gives, if they are not in it, after one was shut or
opened, or filled or emptied. The sections stay where they are in their
box, and only move, so the one that was clicked is never taken out while it
handles the click."
  (let ((footers (raise-open-footers page (page-footers page))))
    (unless (equal footers (page-footers page))
      (let ((box (page-footer-box page))
            (before nil))
        (setf (page-footers page) footers)
        (dolist (footer footers)
          (gir:invoke (box 'reorder-child-after) (page-widget footer)
                      before)
          (setf before (page-widget footer)))
        (update-dividers page)))))

(defun sync-footers (page frame name inner)
  "Make the footers of PAGE what its basket says: those of the baskets that
were footers keep their pages, and with them what the user did to them, a
page is made for each other, and the sections are put in INNER in the
order of the baskets. Return the pages that were made, and those that are
gone."
  (let* ((basket (page-basket page))
         (members-p (page-members-p page))
         (old (page-footers page))
         (fresh '())
         (footers
           (mapcar (lambda (member)
                     (or (find member old :key #'page-basket)
                         (let ((sub (make-footer
                                     frame name member members-p
                                     (and members-p
                                          (basket-shares-room-p basket)
                                          (lambda ()
                                            (when (basket-raising-p basket)
                                              (raise-footers page))
                                            (share-room page))))))
                           (push sub fresh)
                           sub)))
                   (if members-p
                       (basket-members basket)
                       (basket-footers basket)))))
    (when (and members-p (basket-raising-p basket))
      (setf footers (raise-open-footers page footers)))
    (dolist (footer old)
      (box-remove inner (page-widget footer)))
    (dolist (footer footers)
      (box-append inner (page-widget footer)))
    (setf (page-footers page) footers
          (page-footer-box page) inner)
    (values (nreverse fresh)
            (remove-if (lambda (footer) (member footer footers)) old))))

(defun rebuild-footers (page frame name inner)
  "Draw the sections of PAGE again, after its basket has others than it
had: the pages of the sections that are gone are let go, and the pages of
the new ones are made and filled."
  (multiple-value-bind (fresh gone) (sync-footers page frame name inner)
    (let ((lists (mapcar #'page-list-box gone)))
      (setf (frame-lists frame)
            (remove-if (lambda (entry) (member (cdr entry) lists))
                       (frame-lists frame))))
    (dolist (footer gone)
      (remhash footer (page-heights page)))
    (dolist (footer fresh)
      (attach-sash page footer)
      (push (cons name (page-list-box footer)) (frame-lists frame)))
    (restore-heights page)
    (fill-page page)
    (when (basket-shares-room-p (page-basket page))
      (share-room page))))
