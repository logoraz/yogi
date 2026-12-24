(defpackage :yogi/ui/gtk/location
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
                #:make-event-controller-focus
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
  (:import-from :yogi/core/files
                #:complete-path
                #:path-segments
                #:resolve-path)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:chord-string
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/faces
                #:nord-color)
  (:import-from :yogi/workbench/echelon
                #:ask-in-bar
                #:matches-text)
  (:import-from :yogi/workbench/window
                #:act
                #:act-load
                #:focus-entries
                #:focus-zone
                #:pane-directory
                #:pane-listing-p
                #:pane-prompt
                #:resolve-view
                #:shelf-list-focused-p)
  (:import-from :yogi/workbench/location
                #:address-focused-p
                #:begin-bar-task
                #:address-kind
                #:address-text
                #:command-bar-p
                #:edit-address
                #:fit-bar
                #:go-typed
                #:pane-key
                #:put-address-text
                #:replace-address
                #:setting-bar-p
                #:show-address
                #:stop-typing
                #:typing-p)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-crumbs
                #:browser-view-location-entry
                #:browser-view-location-stack
                #:browser-view-status-label)
  (:export #:make-location-bar
           #:show-crumbs
           #:claim-keys
           #:keys-claimed-p
           #:connect-keys
           #:cycle-key-handler
           #:connect-pane-keys)
  (:documentation "The location bar: buttons for the places on the way to
the current directory, with a mark between them, and a text entry, with
completion, to type one."))

(in-package :yogi/ui/gtk/location)


;;; Code:

(defvar *chevron-lists* nil
  "The attribute lists that color the chevron of the address bar, as a
list of (STATE . LIST), made when first asked for, as Pango has to be
loaded first.")

(defparameter *chevron-idle* "#7b88a1"
  "The color of the chevron while the address bar does not have the
focus, a gray.")

(defun chevron-list (state)
  "Return the Pango attribute list that colors the first character of
the address bar for STATE, in bold, :ACTIVE for the nord green, :IDLE for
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
  "The address bar entries that have the focus now.")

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
  (fit-bar view)
  (let ((box (browser-view-crumbs view)))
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

(defvar *key-owners* (make-hash-table :test #'eq :weakness :key)
  "The widgets that claimed their keys and have the focus now.")

(defun claim-keys (widget)
  "Have the keys typed while WIDGET has the focus be its own: the key
handlers of a window that are connected with CONNECT-KEYS do not see
them, so that what WIDGET takes as text is not taken for commands."
  (let ((focus (make-event-controller-focus)))
    (connect focus "enter"
             (lambda (controller)
               (declare (ignore controller))
               (setf (gethash widget *key-owners*) t)))
    (connect focus "leave"
             (lambda (controller)
               (declare (ignore controller))
               (remhash widget *key-owners*)))
    (widget-add-controller widget focus)))

(defun keys-claimed-p ()
  "True when a widget that claimed its keys has the focus."
  (plusp (hash-table-count *key-owners*)))

(defun connect-keys (widget handler &key (owned t))
  "Call HANDLER with the key value and modifiers of each key pressed on
WIDGET, before the widgets inside it see it. The key is used up when
HANDLER returns true. No key goes to HANDLER while a widget that claimed
its keys has the focus, unless OWNED is NIL."
  (let ((keys (make-event-controller-key)))
    (setf (event-controller-propagation-phase keys)
          +propagation-phase-capture+)
    (connect keys "key-pressed"
             (lambda (controller keyval keycode state)
               (declare (ignore controller keycode))
               (and (not (and owned (keys-claimed-p)))
                    (funcall handler keyval state)
                    t)))
    (widget-add-controller widget keys)))

(defvar *cycle-pending* (make-hash-table :test #'eq :weakness :key)
  "The widgets that have had C-x typed on them, and nothing since.")

(defparameter *jump-keys*
  '(("o" . :cycle-focus) ("b" . :focus-sidebar) ("w" . :focus-pane)
    ("l" . :focus-dock) ("a" . :focus-address))
  "The keys that go after C-x, in a widget that takes its own keys, with
the command of each.")

(defparameter *rail-jump-keys*
  '(("d" . :jump-places) ("s" . :jump-search) ("b" . :jump-buffers)
    ("p" . :jump-scribe) ("g" . :jump-yogit) ("e" . :jump-extensions))
  "The keys that go after C-x v, in a widget that takes its own keys, with
the command of each.")

(defparameter *ring-keys*
  '(("C-Tab" . :next-rail-view) ("C-S-Tab" . :previous-rail-view))
  "The keys that go round the rail, in a widget that takes its own keys,
with the command of each.")

(defun cycle-key-handler (widget frame &optional replay)
  "Return a key handler, for CONNECT-KEYS, for WIDGET, which takes its own
keys: C-x and a key of *JUMP-KEYS*, C-x v and a key of *RAIL-JUMP-KEYS*,
and the keys of *RING-KEYS* run the command of FRAME for them, as
anywhere else in the window, and the handler returns true for them and
for the C-x and the v that it held back. Any other key after C-x is not
used up, after REPLAY, a function, was called to give the widget the
C-x."
  (lambda (keyval state)
    (let* ((chord (chord-string keyval state))
           (pending (gethash widget *cycle-pending*))
           (command (cdr (assoc chord
                                (case pending
                                  ((nil) *ring-keys*)
                                  (:prefix *jump-keys*)
                                  (:rail *rail-jump-keys*))
                                :test #'equal))))
      (remhash widget *cycle-pending*)
      (cond (command
             (run-command command frame)
             t)
            ((and (eq pending :prefix) (equal chord "v"))
             (setf (gethash widget *cycle-pending*) :rail)
             t)
            ((and (not pending) (equal chord "C-x"))
             (setf (gethash widget *cycle-pending*) :prefix)
             t)
            (t
             (when (and pending replay)
               (funcall replay))
             nil)))))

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
    (watch-chevron entry)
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

(defun connect-pane-keys (source window)
  "Make the keys of the :PANE keymap work in WINDOW for the view that
SOURCE stands for, except while a question is open."
  (connect-keys window
                (lambda (keyval state)
                  (pane-key (resolve-view source) keyval state))))

(defmethod ask-in-bar ((view browser-view) question text function)
  (begin-bar-task view question text function))

(defmethod address-text ((view browser-view))
  (editable-text (browser-view-location-entry view)))

(defmethod address-kind ((view browser-view))
  (if (equal (stack-visible-child-name (browser-view-location-stack view))
             "entry")
      :entry
      :crumbs))

(defmethod address-focused-p ((view browser-view))
  (gethash (browser-view-location-entry view) *focused-bars*))

(defmethod put-address-text ((view browser-view) text)
  (setf (editable-text (browser-view-location-entry view)) text))

(defmethod replace-address ((view browser-view) text)
  (let ((entry (browser-view-location-entry view)))
    (setf (editable-text entry) text
          (editable-position entry) -1)))

(defmethod edit-address ((view browser-view) text)
  (let ((entry (browser-view-location-entry view)))
    (setf (editable-text entry) text
          (stack-visible-child-name (browser-view-location-stack view))
          "entry")
    (widget-grab-focus entry)
    (setf (editable-position entry) -1)))

(defmethod show-address ((view browser-view) kind)
  (setf (stack-visible-child-name (browser-view-location-stack view))
        (if (eq kind :entry) "entry" "crumbs")))
