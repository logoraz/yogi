(defpackage :yogi/ui/gtk/basket-page
  (:use :cl)
  (:import-from :gtk
                #:list-box-row-index
                #:list-box-selected-row)
  (:import-from :yogi/workbench/basket
                #:page
                #:selected-index)
  (:export #:basket-page
           #:after-make-page
           #:after-fill
           #:page-widget
           #:page-list-box
           #:page-scroller
           #:page-section
           #:page-heading
           #:page-badge
           #:page-show
           #:page-note
           #:page-splash
           #:page-status
           #:page-fields
           #:page-composer
           #:page-groups
           #:page-buttons
           #:page-footers
           #:page-footer-box
           #:page-open
           #:page-clicked
           #:page-members-p
           #:page-progress
           #:page-pulse
           #:page-sash
           #:page-heights)
  (:documentation "The page of a basket: what one basket drawn in a window
holds, the widgets of it, and the generics that a sort of item or of basket
specializes to draw itself."))

(in-package :yogi/ui/gtk/basket-page)


;;; Code:

(defclass basket-page (page)
  ((widget :initform nil :accessor page-widget
           :documentation "What the page is drawn in.")
   (list-box :initform nil :accessor page-list-box
             :documentation "The list box that holds the rows.")
   (scroller :initform nil :accessor page-scroller
             :documentation "The scrolled window that holds the list.")
   (section :initform nil :accessor page-section
            :documentation "The section the page is in, if it is in one.")
   (heading :initform nil :accessor page-heading
            :documentation "The label of the title.")
   (badge :initform nil :accessor page-badge
          :documentation "The round count in the header of the section,
which is hidden when the basket has none.")
   (show :initform nil :accessor page-show
         :documentation "The function that opens or shuts the section.")
   (note :initform nil :accessor page-note
         :documentation "What says that there is nothing to show.")
   (splash :initform nil :accessor page-splash
           :documentation "The box that says what the basket says in place
of all that it shows, when it has something of the sort to say.")
   (status :initform nil :accessor page-status
           :documentation "The label that says how the search is going.")
   (fields :initform (make-hash-table :test #'eq) :accessor page-fields
           :documentation "The widgets of the inputs, by key.")
   (composer :initform nil :accessor page-composer
             :documentation "The box over the rows that holds the box to
write a message in, for a basket that has a composer, or NIL.")
   (groups :initform (make-hash-table :test #'eq) :accessor page-groups
           :documentation "The widgets of each group of inputs, by name,
with whether it is shown: a list of that, the arrow and the widgets.")
   (buttons :initform '() :accessor page-buttons
            :documentation "The buttons of items that wait for a group, as
(BUTTON . GROUP).")
   (footers :initform '() :accessor page-footers
            :documentation "The pages under this one.")
   (footer-box :initform nil :accessor page-footer-box
               :documentation "The box that holds the sections of the
footers, in their order.")
   (open :initform :unset :accessor page-open
         :documentation "Whether the user has the section of this page
open or shut, as T or NIL, for a member of a nested basket, which has no
state of its own; :UNSET until the user has touched it.")
   (clicked :initform 0 :accessor page-clicked
            :documentation "When a heading was last toggled by a click, in
internal time units, so the activation that the same click brings to its
row is not taken for a second toggle.")
   (members-p :initform nil :accessor page-members-p
              :documentation "True when the footers of this page are the
members of its basket, each a section of its own.")
   (progress :initform nil :accessor page-progress
             :documentation "The line that moves under the header of the
section of this page while its basket is busy, or NIL.")
   (pulse :initform nil :accessor page-pulse
          :documentation "The mark of the timer that moves the line, or NIL
while it is still.")
   (sash :initform nil :accessor page-sash
         :documentation "The line over the section of this page, which the
user drags to change how high it is.")
   (heights :initform (make-hash-table :test #'eq) :accessor page-heights
            :documentation "The height that the user gave the body of each
section of the page, by the page that draws it, for those that have one."))
  (:documentation "One basket drawn in a window, with the widgets of it."))

(defgeneric after-make-page (basket page)
  (:documentation "Called when PAGE has been made for BASKET, to connect
what is special to the sort of basket. The default does nothing.")
  (:method (basket page)
    nil))

(defgeneric after-fill (basket page)
  (:documentation "Called when the rows of PAGE have been made again, for
what is special to the sort of basket. The default does nothing.")
  (:method (basket page)
    nil))


(defmethod selected-index ((page basket-page))
  (let ((row (and (page-list-box page)
                  (list-box-selected-row (page-list-box page)))))
    (and row (list-box-row-index row))))
