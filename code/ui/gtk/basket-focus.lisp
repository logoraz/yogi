(defpackage :yogi/ui/gtk/basket-focus
  (:use :cl)
  (:import-from :gtk
                #:list-box-get-row-at-index
                #:list-box-row-index
                #:list-box-row-selectable-p
                #:list-box-select-row
                #:list-box-selected-row
                #:stack-visible-child-name
                #:widget-grab-focus
                #:widget-is-ancestor
                #:window-focus)
  (:import-from :yogi/workbench/rows
                #:find-selectable)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-refresh
                #:file-item
                #:item-action
                #:item-operation
                #:row-item)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket
                #:toggle-scribe-hidden)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/core/buffer
                #:buffer-keymap)
  (:import-from :yogi/core/basket-buffer
                #:basket-buffer
                #:basket-buffer-for)
  (:import-from :yogi/workbench/special
                #:special-leave
                #:special-next
                #:special-open
                #:special-previous
                #:special-refresh
                #:view-special-buffer)
  (:import-from :yogi/workbench/pane
                #:*sidebar-typing*
                #:pane
                #:focus-entries
                #:focus-zone
                #:pane-buffer
                #:pane-frame
                #:resolve-view)
  (:import-from :yogi/workbench/basket
                #:activate-item
                #:do-action
                #:fill-scheduled
                #:find-page
                #:page
                #:page-basket
                #:page-rows
                #:selected-item)
  (:import-from :yogi/ui/gtk/frame
                #:frame-sidebar)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/workbench/frame
                #:pane-selected
                #:set-zone
                #:frame-active
                #:frame-prefix)
  (:import-from :yogi/core/buffers-basket
                #:buffer-item
                #:buffer-item-buffer)
  (:import-from :yogi/ui/gtk/basket-page
                #:page-list-box
                #:page-fields
                #:page-footers)
  (:export #:row-state
           #:choose-row
           #:selectable-row
           #:first-selectable
           #:shown-buffer-row
           #:shown-footer-row
           #:focus-page
           #:visible-page
           #:focused-list
           #:step-row
           #:key-page
           #:reselect-row
           #:run-item-operation
           #:connect-sidebar-keys)
  (:documentation "Where the keys of the sidebar go: which page and which row
has the focus, the methods of the special buffers of the baskets and the
commands of the rows."))

(in-package :yogi/ui/gtk/basket-focus)


;;; Code:

(defun row-state (list-box)
  "Return the function of an index that FIND-SELECTABLE asks about the rows
of LIST-BOX."
  (lambda (index)
    (let ((row (list-box-get-row-at-index list-box index)))
      (if row
          (list-box-row-selectable-p row)
          :none))))

(defun choose-row (list-box index)
  "Choose the row of LIST-BOX at INDEX and give it the focus."
  (let ((row (list-box-get-row-at-index list-box index)))
    (list-box-select-row list-box row)
    (widget-grab-focus row)))

(defun selectable-row (list-box index)
  "Return the row of LIST-BOX at INDEX if it can be chosen, or NIL."
  (let ((row (list-box-get-row-at-index list-box index)))
    (and row (list-box-row-selectable-p row) row)))

(defun first-selectable (list-box)
  "Return the first row of LIST-BOX that can be chosen, or NIL."
  (let ((at (find-selectable (row-state list-box) 0 1)))
    (and at (list-box-get-row-at-index list-box at))))

(defun shown-buffer-row (page frame)
  "Return the row of the list of PAGE that holds the buffer that the
active pane of FRAME shows, which only the list of the buffers has, or
NIL."
  (let* ((buffer (pane-buffer (frame-active frame)))
         (at (position-if (lambda (pair)
                            (let ((item (row-item (car pair))))
                              (and (typep item 'buffer-item)
                                   (eq buffer (buffer-item-buffer item)))))
                          (page-rows page))))
    (and at (selectable-row (page-list-box page) at))))

(defun shown-footer-row (page frame)
  "Return the row of a section of PAGE that holds the buffer that the
active pane of FRAME shows, and the page of that section, or NIL."
  (dolist (footer (page-footers page))
    (let ((row (shown-buffer-row footer frame)))
      (when row
        (return (values row footer))))))

(defun focus-page (frame name)
  "Give the focus to the page called NAME of FRAME: to the line of a
search, or to the row of the buffer that is shown, or the row chosen, or
the first one. Return true when there was something to give it to."
  (let* ((page (let ((page (find-page frame name)))
                 (when page
                   (fill-scheduled page))
                 page))
         (line (and page (gethash :query (page-fields page))))
         (list-box (and page (page-list-box page)))
         (row (and list-box (or (shown-buffer-row page frame)
                                (list-box-selected-row list-box)
                                (first-selectable list-box)))))
    (cond (line (set-zone frame :sidebar)
                (widget-grab-focus line)
                t)
          (row (set-zone frame :sidebar)
               (list-box-select-row list-box row)
               (widget-grab-focus row)
               t)
          ((and page (shown-footer-row page frame))
           (multiple-value-bind (row footer) (shown-footer-row page frame)
             (set-zone frame :sidebar)
             (list-box-select-row (page-list-box footer) row)
             (widget-grab-focus row)
             t))
          (t (let ((footer (find-if
                            (lambda (footer)
                              (first-selectable (page-list-box footer)))
                            (page-footers page))))
               (when footer
                 (let ((row (first-selectable (page-list-box footer))))
                   (set-zone frame :sidebar)
                   (list-box-select-row (page-list-box footer) row)
                   (widget-grab-focus row)
                   t)))))))

(defun visible-page (frame)
  "Return the page of FRAME that the sidebar shows, or NIL."
  (let ((sidebar (frame-sidebar frame)))
    (and sidebar
         (find-page frame (stack-visible-child-name sidebar)))))

(defun focused-list (frame window)
  "Return the list of the visible page of FRAME that has the focus of
WINDOW inside it, or NIL, with the page as the second value."
  (let ((page (visible-page frame))
        (focus (window-focus window)))
    (when (and page focus)
      (dolist (candidate (cons page (page-footers page)))
        (when (widget-is-ancestor focus (page-list-box candidate))
          (return (values (page-list-box candidate) candidate)))))))

(defun step-row (page step)
  "Choose the row of PAGE STEP rows from the chosen one, which is 1 or
-1, passing over those that cannot be chosen, and give it the focus. With
none chosen, the first is."
  (let* ((list-box (page-list-box page))
         (selected (list-box-selected-row list-box))
         (at (find-selectable (row-state list-box)
                              (if selected
                                  (+ (list-box-row-index selected) step)
                                  0)
                              step)))
    (when at
      (choose-row list-box at))
    t))

(defun key-page (view)
  "Return the page that the keys of the sidebar are for, and the list in
it that has the focus, for VIEW."
  (let* ((frame (pane-frame view))
         (window (and frame (gtk:widget-root (frame-sidebar frame)))))
    (when window
      (multiple-value-bind (list-box page) (focused-list frame window)
        (declare (ignore list-box))
        page))))

(defmethod view-special-buffer ((view pane))
  "The special buffer of the basket that has the focus in the sidebar of
VIEW, when one has it."
  (let ((page (key-page view)))
    (and page (basket-buffer-for (page-basket page)))))

(defmethod special-next ((buffer basket-buffer) view)
  "Choose the row below the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page 1) :pass)))

(defmethod special-previous ((buffer basket-buffer) view)
  "Choose the row above the chosen one in the list of the sidebar."
  (let ((page (key-page view)))
    (if page (step-row page -1) :pass)))

(defmethod special-leave ((buffer basket-buffer) view)
  "Give the focus back to the pane."
  (let ((frame (pane-frame view)))
    (focus-entries view)
    (when frame
      (set-zone frame :pane)
      (pane-selected frame))
    t))

(defmethod special-open ((buffer basket-buffer) view)
  "Do what the chosen row of the sidebar says, and give the focus back to
the pane when that goes to a place, a file or a buffer."
  (let* ((page (key-page view))
         (item (and page (selected-item page))))
    (cond ((null item) :pass)
          ((member (first (item-action item)) '(:toggle)) :pass)
          (t (activate-item page item)
             (when (member (first (item-action item))
                           '(:visit :open :buffer))
               (focus-entries view)
               (focus-zone view :pane))
             t))))

(defmethod special-refresh ((buffer basket-buffer) view)
  "Make the basket that has the focus in the sidebar work its rows out
again, so that the tree shows what is on disk."
  (let ((page (key-page view)))
    (cond ((null page) :pass)
          (t (basket-refresh (page-basket page))
             t))))

(defun reselect-row (page index)
  "Choose the row of PAGE at INDEX, or the nearest one above it that can
be chosen, and give it the focus, so that the keys go on from where they
were when the rows were made again."
  (let* ((list-box (page-list-box page))
         (at (find-selectable (row-state list-box) index -1
                              :skip-missing t)))
    (when at
      (choose-row list-box at))))

(defun run-item-operation (view operation)
  "Do OPERATION, such as :STAGE, to the chosen row of the sidebar, when it
has such an operation. Return true when it did, and :PASS when not, so
that the key is for something else. The rows are made again by what was
done, and the one at the place of the chosen row is chosen then."
  (let* ((page (key-page view))
         (item (and page (selected-item page)))
         (action (and item (item-operation item operation)))
         (selected (and action
                        (list-box-selected-row (page-list-box page))))
         (index (and selected (list-box-row-index selected))))
    (cond (action
           (do-action page action item)
           (glib:idle-add (lambda ()
                            (reselect-row page index)
                            nil))
           t)
          (t :pass))))

(define-command :yogit-stage (view)
  "Stage the chosen change of the list of changes."
  (run-item-operation view :stage))

(define-command :yogit-unstage (view)
  "Unstage the chosen change of the list of changes."
  (run-item-operation view :unstage))

(define-command :yogit-discard (view)
  "Discard the chosen change of the list of changes, after asking."
  (run-item-operation view :discard))

(define-command :yogit-fetch (view)
  "Fetch from every remote, from a commit of the graph, as Magit does."
  (run-item-operation view :fetch))

(define-command :yogit-pull (view)
  "Pull, from a commit of the graph, as Magit does."
  (run-item-operation view :pull))

(define-command :yogit-push (view)
  "Push, from a commit of the graph, as Magit does."
  (run-item-operation view :push))

(define-command :yogit-current (view)
  "Go to the commit at HEAD, from a commit of the graph."
  (run-item-operation view :current))

(define-command :scribe-rename (view)
  "Type a new name for the chosen row of the project tree, in the row."
  (let* ((page (key-page view))
         (item (and page (selected-item page))))
    (cond ((not (typep item 'file-item)) :pass)
          (t (basket-act (page-basket page) :rename item)
             t))))

(define-command :scribe-toggle-hidden (view)
  "List the files that start with a dot in the project tree, or leave
them out."
  (let* ((page (key-page view))
         (basket (and page (page-basket page))))
    (cond ((typep basket 'scribe-basket)
           (toggle-scribe-hidden basket)
           t)
          (t :pass))))

(bind-key :yogit-basket "s" :yogit-stage)
(bind-key :yogit-basket "u" :yogit-unstage)
(bind-key :yogit-basket "k" :yogit-discard)
(bind-key :yogit-basket "f" :yogit-fetch)
(bind-key :yogit-basket "F" :yogit-pull)
(bind-key :yogit-basket "P" :yogit-push)
(bind-key :yogit-basket "j" :yogit-current)
(bind-key :scribe-basket "F2" :scribe-rename)
(bind-key :scribe-basket "r" :scribe-rename)
(bind-key :scribe-basket "." :scribe-toggle-hidden)
(bind-key :places-basket "F2" :scribe-rename)
(bind-key :places-basket "r" :scribe-rename)

(defun connect-sidebar-keys (source window)
  "Make the keys of the keymap of the basket that has the focus in the
sidebar work in WINDOW, for the view that SOURCE stands for, while a list
of the sidebar has the focus, except after the keys of a prefix, such as
C-x, which the key that goes with it is awaited for."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (pane-frame view))
                         (list-box (and frame
                                        (frame-sidebar frame)
                                        (focused-list frame window))))
                    (and list-box
                         (not *sidebar-typing*)
                         (not (frame-prefix frame))
                         (let ((buffer (view-special-buffer view)))
                           (and buffer
                                (buffer-keymap buffer)
                                (run-key (buffer-keymap buffer)
                                         keyval state view))))))))
