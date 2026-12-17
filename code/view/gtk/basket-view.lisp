(defpackage :yogi/view/gtk/basket-view
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:box-append
                #:button-icon-name
                #:connect
                #:label-text
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-activatable-p
                #:list-box-row-child
                #:list-box-row-index
                #:list-box-row-selectable-p
                #:list-box-select-row
                #:list-box-selected-row
                #:list-box-unselect-all
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-list-box
                #:make-list-box-row
                #:make-scrolled-window
                #:scrolled-window-child
                #:scrolled-window-min-content-width
                #:scrolled-window-policy
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-is-ancestor
                #:window-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-vexpand-p)
  (:import-from :yogi/core/basket
                #:basket-editable-p
                #:basket-ejectable-p
                #:basket-items
                #:basket-title
                #:item-icon
                #:item-name
                #:item-path
                #:shelf
                #:shelf-add
                #:shelf-member-p
                #:shelf-remove)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/files
                #:eject
                #:inside-p)
  (:import-from :yogi/core/files
                #:home-directory)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-load
                #:browser-view-basket-list
                #:browser-view-basket-rows
                #:browser-view-baskets
                #:browser-view-bookmark-button
                #:browser-view-directory
                #:browser-view-status-label
                #:focus-entries
                #:focus-zone
                #:resolve-view)
  (:export #:make-basket-sidebar
           #:show-baskets
           #:focus-baskets
           #:connect-basket-keys
           #:make-bookmark-button)
  (:documentation "The sidebar: the baskets of a window, each as a
heading over its places. A click goes to a place, and the place the
window is at is marked. Control+D, or the bookmark button, puts the
current place among the bookmarks, or takes it off. Control+C o gives the
sidebar the focus; there N and Control+N, and P and Control+P, choose the
next place and the one before, Enter goes to the chosen place, and
Escape, or Control+G, gives the focus back to the pane, as the :BASKET
keymap has it."))

(in-package :yogi/view/gtk/basket-view)


;;; Code:

(defun bookmarks (view)
  "Return the basket of VIEW that holds the bookmarks, if it has one."
  (find-if (lambda (basket) (typep basket 'shelf))
           (browser-view-baskets view)))

(defun toggle-bookmark (view)
  "Put the location of the browser of VIEW among the bookmarks, or take
it off if it is there. Say nothing when there is no basket for them."
  (let ((shelf (bookmarks view))
        (location (directory-location (browser-view-directory view))))
    (when shelf
      (act view (lambda ()
                  (if (shelf-member-p shelf location)
                      (shelf-remove shelf location)
                      (shelf-add shelf location)))))))

(defun make-heading-row (basket)
  "Return a row that names BASKET, which no click does anything to."
  (let ((label (make-label :str (basket-title basket)))
        (row (make-list-box-row)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 12
          (widget-margin-top label) 12
          (widget-margin-bottom label) 4
          (list-box-row-child row) label
          (list-box-row-activatable-p row) nil
          (list-box-row-selectable-p row) nil)
    (widget-add-css-class label "dim-label")
    (widget-add-css-class label "caption-heading")
    row))

(defun finish-eject (view item problem)
  "Say how it went with ejecting ITEM, which PROBLEM tells, in VIEW, and
show the places again. When VIEW was in the drive, it goes home."
  (let ((browser (browser-view-directory view)))
    (act view (lambda ()
                (when (and (null problem)
                           (inside-p (directory-location browser)
                                     (item-path item)))
                  (navigate browser (home-directory)))))
    (setf (label-text (browser-view-status-label view))
          (if problem
              (format nil "Could not eject ~A: ~A" (item-name item) problem)
              (format nil "Ejected ~A" (item-name item))))))

(defun start-eject (view item)
  "Unmount the drive ITEM, in the background, and tell VIEW when done."
  (setf (label-text (browser-view-status-label view))
        (format nil "Ejecting ~A..." (item-name item)))
  (bt2:make-thread
   (lambda ()
     (let ((problem (eject (item-path item))))
       (glib:idle-add (lambda ()
                        (finish-eject view item problem)
                        nil))))
   :name "yogi eject"))

(defun make-eject-button (view item)
  "Return a button that unmounts the drive ITEM."
  (let ((button (make-button :icon-name "media-eject-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "circular")
    (setf (widget-tooltip-text button) "Eject")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (start-eject view item)))
    button))

(defun make-item-row (view basket item)
  "Return a row for ITEM of BASKET: its icon and name, and a button to
take it out of BASKET when the user can, or to eject it when it is a
drive."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 10))
        (icon (make-image :icon-name (item-icon item)))
        (label (make-label :str (item-name item)))
        (row (make-list-box-row)))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-top box) (if (or (basket-editable-p basket)
                                          (basket-ejectable-p basket))
                                      0
                                      6)
          (widget-margin-bottom box) (if (or (basket-editable-p basket)
                                             (basket-ejectable-p basket))
                                         0
                                         6)
          (widget-margin-start box) 8
          (widget-margin-end box) 4
          (widget-tooltip-text row) (item-path item))
    (box-append box icon)
    (box-append box label)
    (when (basket-editable-p basket)
      (let ((button (make-button :icon-name "window-close-symbolic")))
        (widget-add-css-class button "flat")
        (widget-add-css-class button "circular")
        (setf (widget-tooltip-text button) "Remove bookmark")
        (connect button "clicked"
                 (lambda (button)
                   (declare (ignore button))
                   (act view (lambda ()
                               (shelf-remove basket (item-path item))))))
        (box-append box button)))
    (when (basket-ejectable-p basket)
      (box-append box (make-eject-button view item)))
    (setf (list-box-row-child row) box)
    row))

(defun show-star (view)
  "Fill the star of VIEW when its location is among the bookmarks."
  (let ((button (browser-view-bookmark-button view))
        (shelf (bookmarks view)))
    (when (and button shelf)
      (let ((starred (shelf-member-p
                      shelf (directory-location
                             (browser-view-directory view)))))
        (setf (button-icon-name button)
              (if starred "starred-symbolic" "non-starred-symbolic")
              (widget-tooltip-text button)
              (if starred
                  "Remove this folder from the bookmarks (Ctrl+D)"
                  "Bookmark this folder (Ctrl+D)"))))))

(defun show-baskets (view)
  "Make the sidebar of VIEW list what its baskets hold now, with the
place the browser is at marked, and the star of the address bar filled
if that is a bookmark. A basket with nothing in it is left out."
  (let* ((list-box (browser-view-basket-list view))
         (location (directory-location (browser-view-directory view)))
         (rows '())
         (marked nil))
    (show-star view)
    (when list-box
      (list-box-remove-all list-box)
      (dolist (basket (browser-view-baskets view))
        (let ((items (basket-items basket)))
          (when items
            (let ((heading (make-heading-row basket)))
              (list-box-append list-box heading)
              (push (cons nil nil) rows))
            (dolist (item items)
              (let ((row (make-item-row view basket item)))
                (list-box-append list-box row)
                (when (and (null marked) (string= (item-path item) location))
                  (setf marked row))
                (push (cons basket item) rows))))))
      (setf (browser-view-basket-rows view)
            (coerce (nreverse rows) 'vector))
      (if marked
          (list-box-select-row list-box marked)
          (list-box-unselect-all list-box)))))

(defun make-basket-sidebar (source)
  "Return the sidebar for the window of the view that SOURCE stands for:
a list of places in a scrolled window. A click on a place goes there, in
the view SOURCE stands for then."
  (let ((list-box (make-list-box))
        (scroller (make-scrolled-window)))
    (widget-add-css-class list-box "navigation-sidebar")
    (setf (browser-view-basket-list (resolve-view source)) list-box
          (scrolled-window-min-content-width scroller) 120
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let* ((view (resolve-view source))
                      (entry (aref (browser-view-basket-rows view)
                                   (list-box-row-index row))))
                 (when (cdr entry)
                   (act-load view (item-path (cdr entry))
                             (lambda ()
                               (navigate (browser-view-directory view)
                                         (item-path (cdr entry)))))))))
    scroller))

(defun make-bookmark-button (view)
  "Return a button, a star, that puts the current place of VIEW among the
bookmarks, or takes it off."
  (let ((button (make-button :icon-name "non-starred-symbolic")))
    (widget-add-css-class button "flat")
    (setf (browser-view-bookmark-button view) button
          (widget-tooltip-text button) "Bookmark this folder (Ctrl+D)")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (toggle-bookmark view)))
    button))

(define-command :toggle-bookmark (view)
  "Put the current place among the bookmarks, or take it off."
  (toggle-bookmark view))

(bind-key :pane "C-d" :toggle-bookmark)

(defun place-row (view index)
  "Return the row of the sidebar of VIEW at INDEX if it holds a place,
and not a heading, or NIL."
  (let ((rows (browser-view-basket-rows view)))
    (and (< -1 index (length rows))
         (cdr (aref rows index))
         (list-box-get-row-at-index (browser-view-basket-list view)
                                    index))))

(defun choose-place (view row)
  "Choose ROW in the sidebar of VIEW and give it the focus."
  (list-box-select-row (browser-view-basket-list view) row)
  (widget-grab-focus row))

(defun focus-baskets (view)
  "Give the focus to the sidebar of VIEW: to the place chosen, or to the
first one. Return true when there is a place to give it to."
  (let* ((list-box (browser-view-basket-list view))
         (row (and list-box
                   (or (list-box-selected-row list-box)
                       (loop :for index :from 0
                             :below (length (browser-view-basket-rows
                                             view))
                             :thereis (place-row view index))))))
    (when row
      (choose-place view row)
      (focus-zone view :shelf)
      t)))

(defun step-place (view step)
  "Choose the place of the sidebar of VIEW STEP rows from the chosen one,
which is 1 or -1, passing over the headings."
  (let* ((list-box (browser-view-basket-list view))
         (selected (list-box-selected-row list-box)))
    (when selected
      (loop :for index := (+ (list-box-row-index selected) step)
              :then (+ index step)
            :while (< -1 index (length (browser-view-basket-rows view)))
            :do (let ((row (place-row view index)))
                  (when row
                    (choose-place view row)
                    (return)))))))

(define-command :basket-next (view)
  "Choose the place below the chosen one in the sidebar."
  (step-place view 1))

(define-command :basket-previous (view)
  "Choose the place above the chosen one in the sidebar."
  (step-place view -1))

(define-command :basket-open (view)
  "Go to the chosen place of the sidebar, and give the focus back to the
pane."
  (let* ((selected (list-box-selected-row (browser-view-basket-list view)))
         (entry (and selected
                     (aref (browser-view-basket-rows view)
                           (list-box-row-index selected)))))
    (if (cdr entry)
        (progn (act-load view (item-path (cdr entry))
                         (lambda ()
                           (navigate (browser-view-directory view)
                                     (item-path (cdr entry)))))
               (focus-entries view)
               (focus-zone view :pane))
        :pass)))

(define-command :basket-leave (view)
  "Give the focus back to the pane."
  (focus-entries view)
  (focus-zone view :pane))

(bind-key :basket "n" :basket-next)
(bind-key :basket "C-n" :basket-next)
(bind-key :basket "p" :basket-previous)
(bind-key :basket "C-p" :basket-previous)
(bind-key :basket "Return" :basket-open)
(bind-key :basket "Escape" :basket-leave)
(bind-key :basket "C-g" :basket-leave)

(defun connect-basket-keys (source window)
  "Make the keys of the :BASKET keymap work in WINDOW for the view that
SOURCE stands for, while the sidebar has the focus."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (list-box (browser-view-basket-list view))
                         (focus (window-focus window)))
                    (and list-box
                         focus
                         (widget-is-ancestor focus list-box)
                         (run-key :basket keyval state view))))))
