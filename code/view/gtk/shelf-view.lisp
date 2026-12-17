(defpackage :yogi/view/gtk/shelf-view
  (:use :cl)
  (:import-from :gtk
                #:list-box-get-row-at-index
                #:list-box-row-index
                #:list-box-select-row
                #:list-box-selected-row
                #:stack-visible-child-name
                #:widget-grab-focus
                #:widget-is-ancestor
                #:window-focus)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/view/gtk/browser-view
                #:*shelf-typing*
                #:browser-view-frame
                #:focus-entries
                #:resolve-view)
  (:import-from :yogi/view/gtk/frame
                #:frame-lists
                #:frame-shelf
                #:pane-selected
                #:set-zone)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:export #:connect-shelf-keys)
  (:documentation "The Emacs keys of the lists of the sidebar that are not
the places: the buffers and the tree of the project. n and C-n choose the
row below the chosen one, p and C-p the row above, and Escape and C-g
give the focus back to the pane. Return is what GTK does with a row, which
is to open it. In the Buffers list, choosing a row shows the buffer in the
pane, to look at it."))

(in-package :yogi/view/gtk/shelf-view)


;;; Code:

(defun shelf-list (frame)
  "Return the list of the page of the sidebar of FRAME that is shown, when
it is one of these, or NIL."
  (let ((shelf (frame-shelf frame)))
    (and shelf
         (cdr (assoc (stack-visible-child-name shelf) (frame-lists frame)
                     :test #'equal)))))

(defun step-row (view step)
  "Choose the row of the list of the sidebar STEP rows from the chosen
one, which is 1 or -1, and give it the focus. With none chosen, the first
is."
  (let* ((frame (browser-view-frame view))
         (list-box (and frame (shelf-list frame))))
    (when list-box
      (let* ((selected (list-box-selected-row list-box))
             (index (if selected
                        (+ (list-box-row-index selected) step)
                        0))
             (row (and (>= index 0)
                       (list-box-get-row-at-index list-box index))))
        (when row
          (list-box-select-row list-box row)
          (widget-grab-focus row)))
      t)))

(define-command :shelf-next (view)
  "Choose the row below the chosen one in the list of the sidebar."
  (step-row view 1))

(define-command :shelf-previous (view)
  "Choose the row above the chosen one in the list of the sidebar."
  (step-row view -1))

(define-command :shelf-leave (view)
  "Give the focus back to the pane."
  (let ((frame (browser-view-frame view)))
    (focus-entries view)
    (when frame
      (set-zone frame :pane)
      (pane-selected frame))
    t))

(bind-key :shelf-list "n" :shelf-next)
(bind-key :shelf-list "C-n" :shelf-next)
(bind-key :shelf-list "p" :shelf-previous)
(bind-key :shelf-list "C-p" :shelf-previous)
(bind-key :shelf-list "Escape" :shelf-leave)
(bind-key :shelf-list "C-g" :shelf-leave)

(defun connect-shelf-keys (source window)
  "Make the keys of the :SHELF-LIST keymap work in WINDOW for the view that
SOURCE stands for, while a list of the sidebar has the focus."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (browser-view-frame view))
                         (list-box (and frame (shelf-list frame)))
                         (focus (window-focus window)))
                    (and list-box
                         (not *shelf-typing*)
                         focus
                         (widget-is-ancestor focus list-box)
                         (run-key :shelf-list keyval state view))))))
