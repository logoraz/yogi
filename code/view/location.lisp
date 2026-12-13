(defpackage :yogi/view/location
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+policy-type-external+
                #:+policy-type-never+
                #:+propagation-phase-capture+
                #:adjustment-page-size
                #:adjustment-upper
                #:adjustment-value
                #:box-append
                #:box-remove
                #:connect
                #:editable-position
                #:editable-text
                #:event-controller-propagation-phase
                #:label-text
                #:make-box
                #:make-button
                #:make-entry
                #:make-label
                #:make-event-controller-key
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
  (:import-from :yogi/base/files
                #:complete-path)
  (:import-from :yogi/base/paths
                #:path-segments
                #:resolve-path)
  (:import-from :yogi/base/browser
                #:browser-location
                #:navigate)
  (:import-from :yogi/base/keymap
                #:bind-key
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/view/browser-view
                #:act
                #:act-load
                #:browser-view-browser
                #:browser-view-crumbs
                #:focus-entries
                #:browser-view-listing-p
                #:shelf-list-focused-p
                #:browser-view-location-entry
                #:browser-view-location-stack
                #:browser-view-prompt
                #:browser-view-status-label
                #:focus-zone
                #:resolve-view)
  (:export #:matches-text
           #:make-location-bar
           #:show-crumbs
           #:connect-keys
           #:typing-p
           #:start-typing
           #:stop-typing
           #:connect-pane-keys)
  (:documentation "The location bar: buttons for the places on the way to
the current directory, with a mark between them, and a text entry, with
completion, to type one."))

(in-package :yogi/view/location)


;;; Code:

(defun matches-text (matches)
  "Return the names MATCHES as a line for the status bar, no more than
eight of them."
  (format nil "~{~A~^  ~}~:[~; ...~]"
          (subseq matches 0 (min 8 (length matches)))
          (> (length matches) 8)))

(defun typing-p (view)
  "True when the location bar of VIEW is a text entry."
  (equal (stack-visible-child-name (browser-view-location-stack view))
         "entry"))

(defun start-typing (view &optional text)
  "Change the location bar of VIEW into a text entry holding TEXT, which
defaults to the location with a slash after it, and put the cursor at
its end."
  (let ((entry (browser-view-location-entry view))
        (location (browser-location (browser-view-browser view))))
    (setf (editable-text entry)
          (or text (if (string= location "/")
                       location
                       (concatenate 'string location "/")))
          (stack-visible-child-name (browser-view-location-stack view))
          "entry")
    (widget-grab-focus entry)
    (focus-zone view :bar)
    (setf (editable-position entry) -1)))

(defun stop-typing (view)
  "Change the location bar of VIEW back into the path buttons, and give
the focus to the list."
  (setf (stack-visible-child-name (browser-view-location-stack view))
        "crumbs")
  (focus-entries view)
  (focus-zone view :pane))

(defun make-crumb (view name path)
  "Return a flat button labelled NAME that goes to the directory PATH."
  (let ((button (make-button :label name))
        (browser (browser-view-browser view)))
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act-load view path
                         (lambda () (navigate browser path)))))
    button))

(defun make-separator ()
  "Return the dim mark that goes between two path buttons."
  (let ((label (make-label :str (string (code-char 8250)))))
    (widget-add-css-class label "crumb-separator")
    label))

(defun show-crumbs (view)
  "Fill the path buttons of VIEW anew, one for each place on the way to
the location, the last in bold."
  (let ((box (browser-view-crumbs view)))
    (loop :for child := (widget-first-child box)
          :while child
          :do (box-remove box child))
    (loop :for (segment . more) :on (path-segments
                                     (browser-location
                                      (browser-view-browser view)))
          :for index :from 0
          :for button := (make-crumb view (car segment) (cdr segment))
          :do (when (> index 1)
                (box-append box (make-separator)))
              (unless more
                (widget-add-css-class button "crumb-current"))
              (box-append box button))))

(defun connect-keys (widget handler)
  "Call HANDLER with the key value and modifiers of each key pressed on
WIDGET, before the widgets inside it see it. The key is used up when
HANDLER returns true."
  (let ((keys (make-event-controller-key)))
    (setf (event-controller-propagation-phase keys)
          +propagation-phase-capture+)
    (connect keys "key-pressed"
             (lambda (controller keyval keycode state)
               (declare (ignore controller keycode))
               (and (funcall handler keyval state) t)))
    (widget-add-controller widget keys)))

(defun complete-location (view)
  "Complete the text in the location bar of VIEW, as Tab does, and list
the directories that match on the status line."
  (let ((entry (browser-view-location-entry view)))
    (multiple-value-bind (text matches)
        (complete-path (editable-text entry)
                       (browser-location (browser-view-browser view)))
      (setf (editable-text entry) text
            (editable-position entry) -1
            (label-text (browser-view-status-label view))
            (if (rest matches) (matches-text matches) ""))
      (values text matches))))

(defun go-typed (view)
  "Go to the place typed in the location bar of VIEW, and change the
bar back to buttons if that worked."
  (let* ((browser (browser-view-browser view))
         (text (string-trim " " (editable-text
                                 (browser-view-location-entry view)))))
    (if (string= text "")
        (stop-typing view)
        (let ((path (resolve-path text (browser-location browser))))
          (act-load view path
                    (lambda () (navigate browser path))
                    :on-success (lambda () (stop-typing view)))))))

(defun make-location-bar (view)
  "Return the location bar of VIEW: buttons for the places on the way to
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
    (stack-add-named stack scroller "crumbs")
    (stack-add-named stack entry "entry")
    (setf (browser-view-location-stack view) stack
          (browser-view-crumbs view) crumbs
          (browser-view-location-entry view) entry
          (stack-visible-child-name stack) "crumbs")
    (connect entry "activate"
             (lambda (entry)
               (declare (ignore entry))
               (go-typed view)))
    (connect-keys entry
                  (lambda (keyval state)
                    (run-key :location-entry keyval state view)))
    stack))

(define-command :complete-location (view)
  "Complete the text in the location entry as far as it goes, and list
the directories that match. When nothing has been typed yet, or there is
nothing more to complete, show the history, to choose a place from."
  (let* ((location (browser-location (browser-view-browser view)))
         (start (if (string= location "/")
                    location
                    (concatenate 'string location "/")))
         (before (editable-text (browser-view-location-entry view))))
    (if (string= before start)
        (run-command :show-history view)
        (when (string= before (complete-location view))
          (run-command :show-history view)))))

(define-command :stop-typing (view)
  "Give up typing a location, and show the buttons again."
  (stop-typing view))

(define-command :edit-location (view)
  "Type a location, starting from the current one."
  (start-typing view))

(define-command :edit-location-root (view)
  "Type a location, starting at the root, unless one is being typed."
  (if (typing-p view)
      :pass
      (start-typing view "/")))

(define-command :edit-location-home (view)
  "Type a location, starting at the home directory, unless one is being
typed."
  (if (typing-p view)
      :pass
      (start-typing view "~/")))

(bind-key :location-entry "Tab" :complete-location)
(bind-key :location-entry "Escape" :stop-typing)
(bind-key :location-entry "C-g" :stop-typing)

(bind-key :pane "C-l" :edit-location)
(bind-key :pane "/" :edit-location-root)
(bind-key :pane "~" :edit-location-home)

(defun connect-pane-keys (source window)
  "Make the keys of the :PANE keymap work in WINDOW for the view that
SOURCE stands for, except while a question is open."
  (connect-keys window
                (lambda (keyval state)
                  (let ((view (resolve-view source)))
                    (unless (or (browser-view-prompt view)
                                (shelf-list-focused-p view)
                                (not (browser-view-listing-p view)))
                      (run-key :pane keyval state view))))))
