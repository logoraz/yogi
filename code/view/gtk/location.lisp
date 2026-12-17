(defpackage :yogi/view/gtk/location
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
                #:complete-path)
  (:import-from :yogi/core/files
                #:path-segments
                #:resolve-path)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/view/palette
                #:nord-color)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-load
                #:browser-view-directory
                #:browser-view-crumbs
                #:focus-entries
                #:browser-view-listing-p
                #:shelf-list-focused-p
                #:browser-view-location-entry
                #:browser-view-listing-p
                #:browser-view-location-stack
                #:browser-view-prompt
                #:browser-view-status-label
                #:focus-zone
                #:resolve-view)
  (:export #:matches-text
           #:make-location-bar
           #:show-crumbs
           #:fit-bar
           #:setting-bar-p
           #:connect-keys
           #:typing-p
           #:start-typing
           #:stop-typing
           #:connect-pane-keys)
  (:documentation "The location bar: buttons for the places on the way to
the current directory, with a mark between them, and a text entry, with
completion, to type one."))

(in-package :yogi/view/gtk/location)


;;; Code:

(defun matches-text (matches)
  "Return the names MATCHES as a line for the status bar, no more than
eight of them."
  (format nil "~{~A~^  ~}~:[~; ...~]"
          (subseq matches 0 (min 8 (length matches)))
          (> (length matches) 8)))

(defvar *setting-bar* nil
  "True while the program sets the text of an address bar, as against the
user typing in it.")

(defvar *command-bars* (make-hash-table :test #'eq :weakness :key)
  "The views whose address bar is for commands, as they show a text and
not a directory, which a path is no use for.")

(defun setting-bar-p ()
  "True while the text of an address bar is being set by the program."
  *setting-bar*)

(defun command-bar-p (view)
  "True when the address bar of VIEW is for commands, not for places."
  (gethash view *command-bars*))

(defun set-bar-text (view text)
  "Put TEXT in the address bar of VIEW, as the program and not the user
typing it, so that nothing reacts to it."
  (let ((*setting-bar* t))
    (setf (editable-text (browser-view-location-entry view)) text)))

(defun fit-bar (view)
  "Make the address bar of VIEW fit what the pane shows. A directory has
the buttons of its path. Anything else, a text or the messages, has no
path to show, so the bar is the entry for commands, holding > until one
is typed. It is not given the focus."
  (cond ((browser-view-listing-p view)
         (when (command-bar-p view)
           (remhash view *command-bars*)
           (setf (stack-visible-child-name
                  (browser-view-location-stack view))
                 "crumbs")))
        ((not (command-bar-p view))
         (setf (gethash view *command-bars*) t)
         (set-bar-text view ">")
         (setf (stack-visible-child-name
                (browser-view-location-stack view))
               "entry"))))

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

(defun typing-p (view)
  "True when the location bar of VIEW is a text entry that is being
typed in. The entry for commands that a text pane has is not, until it
has the focus."
  (and (equal (stack-visible-child-name
               (browser-view-location-stack view))
              "entry")
       (or (not (command-bar-p view))
           (gethash (browser-view-location-entry view) *focused-bars*))
       t))

(defun start-typing (view &optional text)
  "Change the location bar of VIEW into a text entry holding TEXT, which
defaults to the location with a slash after it, and put the cursor at
its end."
  (let ((entry (browser-view-location-entry view))
        (location (directory-location (browser-view-directory view))))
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
  "Change the location bar of VIEW back into the path buttons, or when it
is for commands, to the empty entry for them, and give the focus to the
list."
  (if (command-bar-p view)
      (set-bar-text view ">")
      (setf (stack-visible-child-name (browser-view-location-stack view))
            "crumbs"))
  (focus-entries view)
  (focus-zone view :pane))

(defun make-crumb (view name path)
  "Return a flat button labelled NAME that goes to the directory PATH."
  (let ((button (make-button :label name)))
    (widget-add-css-class button "flat")
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (act-load view path
                         (lambda ()
                           (navigate (browser-view-directory view) path)))))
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
                                      (browser-view-directory view)))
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
                       (directory-location (browser-view-directory view)))
      (setf (editable-text entry) text
            (editable-position entry) -1
            (label-text (browser-view-status-label view))
            (if (rest matches) (matches-text matches) ""))
      (values text matches))))

(defun go-typed (view)
  "Go to the place typed in the location bar of VIEW, and change the
bar back to buttons if that worked. A command is not a place, and is
left to the list of commands."
  (let* ((browser (browser-view-directory view))
         (text (string-trim " " (editable-text
                                 (browser-view-location-entry view)))))
    (cond
      ((and (plusp (length text)) (char= (char text 0) #\>))
       nil)
      ((string= text "")
       (stop-typing view))
      (t
       (let ((path (resolve-path text (directory-location browser))))
         (act-load view path
                   (lambda () (navigate browser path))
                   :on-success (lambda () (stop-typing view))))))))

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

(define-command :complete-location (view)
  "Complete the text in the location entry as far as it goes, and list
the directories that match. When nothing has been typed yet, or there is
nothing more to complete, show the history, to choose a place from."
  (let* ((location (directory-location (browser-view-directory view)))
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
