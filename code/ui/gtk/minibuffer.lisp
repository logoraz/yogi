(defpackage :yogi/ui/gtk/minibuffer
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+policy-type-external+
                #:+policy-type-never+
                #:adjustment-page-size
                #:adjustment-upper
                #:adjustment-value
                #:box-append
                #:box-remove
                #:connect
                #:editable-position
                #:editable-text
                #:make-box
                #:make-button
                #:make-entry
                #:make-label
                #:make-event-controller-focus
                #:make-scrolled-window
                #:make-stack
                #:scrolled-window-child
                #:scrolled-window-hadjustment
                #:scrolled-window-policy
                #:stack-add-named
                #:stack-visible-child-name
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-first-child
                #:widget-grab-focus
                #:widget-hexpand-p)
  (:import-from :yogi/core/files
                #:path-segments)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/keymap
                #:run-key)
  (:import-from :yogi/workbench/faces
                #:nord-color)
  (:import-from :yogi/workbench/pane
                #:act-load
                #:pane-directory
                #:resolve-view)
  (:import-from :yogi/workbench/minibuffer
                #:minibuffer-focused-p
                #:begin-minibuffer-task
                #:minibuffer-kind
                #:minibuffer-text
                #:edit-minibuffer
                #:fit-minibuffer
                #:go-typed
                #:pane-key
                #:put-minibuffer-text
                #:replace-minibuffer
                #:set-minibuffer-question
                #:show-minibuffer)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-crumbs
                #:pane-view-minibuffer-entry
                #:pane-view-minibuffer-stack)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/ui/gtk/field-keys
                #:entry-key-handler)
  (:import-from :yogi/workbench/prompt
                #:ask-in-minibuffer)
  (:export #:make-minibuffer
           #:show-crumbs
           #:connect-pane-keys)
  (:documentation "The minibuffer of a pane, shown as the Command Palette in
its header: buttons for the places on the way to the current directory, with
a mark between them, and a text entry, with completion, to type one."))

(in-package :yogi/ui/gtk/minibuffer)


;;; Code:

(defvar *chevron-lists* nil
  "The attribute lists that color the chevron of the minibuffer, as a
list of (STATE . LIST), made when first asked for, as Pango has to be
loaded first.")

(defparameter *chevron-idle* "#7b88a1"
  "The color of the chevron while the minibuffer does not have the
focus, a gray.")

(defun chevron-list (state)
  "Return the Pango attribute list that colors the first character of
the minibuffer for STATE, in bold, :ACTIVE for the nord green, :IDLE for
gray, or :NONE for no color and weight at all."
  (let ((found (assoc state *chevron-lists*)))
    (unless found
      (let ((pango (gir:require-namespace "Pango")))
        (setf found
              (cons state
                    (if (eq state :none)
                        (gir:invoke (pango "AttrList" 'new))
                        (gir:invoke (pango 'attr-list-from-string)
                                    (format nil
                                            "0 1 foreground ~A~%~
                                             0 1 weight bold"
                                            (if (eq state :active)
                                                (nord-color :nord14)
                                                *chevron-idle*))))))
        (push found *chevron-lists*)))
    (cdr found)))

(defun paint-chevron (entry active)
  "Color the chevron of ENTRY, the > that makes what is typed in it a
command: the nord green when ACTIVE, which is when the entry has the
focus, else gray. Text that is not a command has no chevron."
  (let ((text (editable-text entry)))
    (gir:invoke (entry 'set-attributes)
                (chevron-list (cond ((not (and (plusp (length text))
                                               (char= (char text 0) #\>)))
                                     :none)
                                    (active :active)
                                    (t :idle))))))

(defvar *focused-bars* (make-hash-table :test #'eq :weakness :key)
  "The minibuffer entries that have the focus now.")

(defun watch-chevron (entry)
  "Keep the chevron of ENTRY colored as what is typed in it and the
focus change."
  (let ((active nil)
        (focus (make-event-controller-focus)))
    (flet ((paint ()
             (paint-chevron entry active)))
      (connect entry "changed"
               (lambda (entry)
                 (declare (ignore entry))
                 (paint)))
      (connect focus "enter"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf active t
                       (gethash entry *focused-bars*) t)
                 (paint)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf active nil
                       (gethash entry *focused-bars*) nil)
                 (paint)))
      (widget-add-controller entry focus))))

(defun make-crumb (view name path)
  "Return a flat button labelled NAME that goes to the directory PATH."
  (let ((button (make-button :label name)))
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act-load view path
                         (lambda ()
                           (navigate (pane-directory view) path)))))
    button))

(defun make-separator ()
  "Return the dim mark that goes between two path buttons."
  (let ((label (make-label :str (string (code-char 8250)))))
    (widget-add-css-class label "crumb-separator")
    label))

(defun show-crumbs (view)
  "Fill the path buttons of VIEW anew, one for each place on the way to
the location, the last in bold, and make the bar fit what the pane
shows."
  (fit-minibuffer view)
  (let ((box (pane-view-crumbs view)))
    (loop :for child := (widget-first-child box)
          :while child
          :do (box-remove box child))
    (loop :for (segment . more) :on (path-segments
                                     (directory-location
                                      (pane-directory view)))
          :for index :from 0
          :for button := (make-crumb view (car segment) (cdr segment))
          :do (when (> index 1)
                (box-append box (make-separator)))
              (unless more
                (widget-add-css-class button "crumb-current"))
              (box-append box button))))

(defun make-minibuffer (view)
  "Return the minibuffer of VIEW: buttons for the places on the way to
the location, which Control+L, a slash or a ~ turns into a text entry.
In the entry Tab completes, Enter goes there and Escape gives up."
  (let ((stack (make-stack))
        (crumbs (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (scroller (make-scrolled-window))
        (entry (make-entry)))
    (setf (scrolled-window-child scroller) crumbs
          (scrolled-window-policy scroller)
          (list +policy-type-external+ +policy-type-never+)
          (widget-hexpand-p scroller) t
          (widget-hexpand-p entry) t)
    (let ((adjustment (scrolled-window-hadjustment scroller)))
      (connect adjustment "changed"
               (lambda (adjustment)
                 (setf (adjustment-value adjustment)
                       (- (adjustment-upper adjustment)
                          (adjustment-page-size adjustment))))))
    (watch-chevron entry)
    (stack-add-named stack scroller "crumbs")
    (stack-add-named stack entry "entry")
    (setf (pane-view-minibuffer-stack view) stack
          (pane-view-crumbs view) crumbs
          (pane-view-minibuffer-entry view) entry
          (stack-visible-child-name stack) "crumbs")
    (connect entry "activate"
             (lambda (entry)
               (declare (ignore entry))
               (go-typed view)))
    (let ((editing (entry-key-handler entry)))
      (connect-keys entry
                    (lambda (keyval state)
                      (or (run-key :minibuffer keyval state view)
                          (funcall editing keyval state)))))
    stack))

(defun connect-pane-keys (source window)
  "Make the keys of the :PANE keymap work in WINDOW for the view that
SOURCE stands for, except while a question is open."
  (connect-keys window
                (lambda (keyval state)
                  (pane-key (resolve-view source) keyval state))))

(defmethod ask-in-minibuffer ((view pane-view) question text function
                       &key (kind :directories) choices)
  (begin-minibuffer-task view question text function
                  :kind kind :choices choices))

(defmethod set-minibuffer-question ((view pane-view) text)
  (setf (gir:property (pane-view-minibuffer-entry view)
                      "placeholder-text")
        text))

(defmethod minibuffer-text ((view pane-view))
  (editable-text (pane-view-minibuffer-entry view)))

(defmethod minibuffer-kind ((view pane-view))
  (if (equal (stack-visible-child-name (pane-view-minibuffer-stack view))
             "entry")
      :entry
      :crumbs))

(defmethod minibuffer-focused-p ((view pane-view))
  (gethash (pane-view-minibuffer-entry view) *focused-bars*))

(defmethod put-minibuffer-text ((view pane-view) text)
  (setf (editable-text (pane-view-minibuffer-entry view)) text))

(defmethod replace-minibuffer ((view pane-view) text)
  (let ((entry (pane-view-minibuffer-entry view)))
    (setf (editable-text entry) text
          (editable-position entry) -1)))

(defmethod edit-minibuffer ((view pane-view) text)
  (let ((entry (pane-view-minibuffer-entry view)))
    (setf (editable-text entry) text
          (stack-visible-child-name (pane-view-minibuffer-stack view))
          "entry")
    (widget-grab-focus entry)
    (setf (editable-position entry) -1)))

(defmethod show-minibuffer ((view pane-view) kind)
  (setf (stack-visible-child-name (pane-view-minibuffer-stack view))
        (if (eq kind :entry) "entry" "crumbs")))
