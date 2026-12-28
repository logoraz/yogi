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
                #:editable-select-region
                #:editable-selection-bounds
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
                #:text-view-buffer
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
  (:import-from :yogi/core/kill
                #:current-kill
                #:kill-new
                #:kill-receive)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:chord-string
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/editor
                #:*clipboard-stale*
                #:use-clipboard)
  (:import-from :yogi/workbench/find
                #:field-edit
                #:text-edit)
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
                #:set-address-question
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
  (:export #:entry-key-handler
           #:view-key-handler
           #:make-location-bar
           #:show-crumbs
           #:claim-keys
           #:keys-claimed-p
           #:connect-keys
           #:cancel-key-p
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

(defun cancel-key-p (keyval state)
  "True when the key KEYVAL, pressed with the modifiers STATE, is one that
gives up what is being typed: Escape, or Control+G as in Emacs."
  (or (= keyval 65307)
      (and (member keyval '(103 71))
           (if (integerp state)
               (logtest state 4)
               (member :control-mask state))
           t)))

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

(defvar *entry-marks* (make-hash-table :test #'eq :weakness :key)
  "For each entry that has a mark, as C-SPC sets it, the place of it.")

(defvar *editing-entry* nil
  "True while an Emacs key changes the text of an entry, as against the
user typing in it.")

(defparameter *entry-actions*
  '(("C-f" . :forward-char) ("C-b" . :backward-char)
    ("C-a" . :line-start) ("C-e" . :line-end)
    ("M-f" . :forward-word) ("M-b" . :backward-word)
    ("C-d" . :delete-char) ("C-k" . :kill-line)
    ("M-d" . :kill-word) ("M-BackSpace" . :backward-kill-word)
    ("C-SPC" . :set-mark) ("C-w" . :kill-region) ("C-y" . :yank))
  "The keys that edit an entry as Emacs does, with the action of each.
They are the ones of the entries of the find bar.")

(defparameter *motions*
  '(:forward-char :backward-char :line-start :line-end :forward-word
    :backward-word)
  "The actions that only move the cursor, which keep the mark.")

(defun entry-region (entry)
  "Return the start and the end of the region of ENTRY: between the mark
and the cursor, or what is selected with the pointer. NIL when none."
  (let ((mark (gethash entry *entry-marks*))
        (position (editable-position entry)))
    (if mark
        (values (min mark position) (max mark position))
        (multiple-value-bind (selected start end)
            (editable-selection-bounds entry)
          (and selected (< start end) (values start end))))))

(defun put-entry (entry text position mark)
  "Make TEXT what ENTRY holds, with the cursor at POSITION and the text
between MARK and POSITION selected when MARK is not NIL."
  (let ((*editing-entry* t))
    (unless (string= text (editable-text entry))
      (setf (editable-text entry) text))
    (setf (editable-position entry) position)
    (when mark
      (editable-select-region entry mark position))))

(defun insert-in-entry (entry string)
  "Put STRING in ENTRY at the cursor, in place of the region if there is
one, and leave the cursor after it."
  (let ((text (editable-text entry)))
    (multiple-value-bind (start end) (entry-region entry)
      (let ((start (or start (editable-position entry)))
            (end (or end (editable-position entry))))
        (remhash entry *entry-marks*)
        (put-entry entry
                   (concatenate 'string (subseq text 0 start) string
                                (subseq text end))
                   (+ start (length string))
                   nil)))))

(defun emit-paste (entry)
  "Have the text inside ENTRY paste what is on the clipboard, as Control+V
does, by emitting its paste-clipboard signal. GtkEntry has no such action
of its own; the text widget that it holds does."
  (let ((pointer (gir::this-of (gir:invoke (entry 'get-delegate))))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (cffi:foreign-funcall-pointer name () :pointer pointer
                                          :string "paste-clipboard"
                                          :void)))

(defun paste-from-program (entry)
  "Have GTK put in ENTRY what another program put on the clipboard, and
take that text onto the kill ring when it has come in, so that it can be
yanked again."
  (let ((before (editable-text entry))
        (start (editable-position entry)))
    (setf *clipboard-stale* nil)
    (emit-paste entry)
    (glib:timeout-add
     150
     (lambda ()
       (let ((grew (- (length (editable-text entry)) (length before))))
         (when (plusp grew)
           (kill-receive (subseq (editable-text entry) start
                                 (+ start grew)))))
       nil))))

(defun yank-in-entry (entry)
  "Put the newest entry of the kill ring in ENTRY, or, when another
program put something on the clipboard since, that."
  (use-clipboard entry)
  (if *clipboard-stale*
      (paste-from-program entry)
      (let ((kill (current-kill 0)))
        (when kill
          (insert-in-entry entry kill)))))

(defun edit-entry (entry action)
  "Do the Emacs key ACTION in ENTRY: one that FIELD-EDIT does, or
:SET-MARK, :KILL-REGION or :YANK. Kills go on the kill ring, and so on
the clipboard. Return true."
  (use-clipboard entry)
  (let* ((text (editable-text entry))
         (position (editable-position entry))
         (mark (let ((mark (gethash entry *entry-marks*)))
                 (and mark (<= mark (length text)) mark)))
         (new text) (new-position position) (new-mark mark))
    (case action
      (:set-mark (setf new-mark position))
      (:kill-region
       (multiple-value-bind (start end) (entry-region entry)
         (when (and start (< start end))
           (kill-new (subseq text start end))
           (setf new (concatenate 'string (subseq text 0 start)
                                  (subseq text end))
                 new-position start)))
       (setf new-mark nil))
      (:yank
       (remhash entry *entry-marks*)
       (yank-in-entry entry)
       (setf new-mark :done))
      (t
       (multiple-value-bind (edited at killed)
           (field-edit text position action)
         (setf new edited
               new-position at)
         (cond (killed (kill-new killed)
                       (setf new-mark nil))
               ((not (member action *motions*))
                (setf new-mark nil))))))
    (unless (eq new-mark :done)
      (if new-mark
          (setf (gethash entry *entry-marks*) new-mark)
          (remhash entry *entry-marks*))
      (put-entry entry new new-position
                 (and new-mark (min new-mark (length new)))))
    t))

(defun entry-key-handler (entry)
  "Return a key handler, for CONNECT-KEYS, that edits ENTRY with the keys
of *ENTRY-ACTIONS*, as Emacs does, and uses them up. An entry that hides
what is typed in it takes none, as what it holds is not for the kill ring.
Typing in ENTRY gives up the mark."
  (connect entry "changed"
           (lambda (entry)
             (unless *editing-entry*
               (remhash entry *entry-marks*))))
  (lambda (keyval state)
    (let ((action (cdr (assoc (chord-string keyval state) *entry-actions*
                              :test #'equal))))
      (and action
           (gir:property entry "visibility")
           (edit-entry entry action)))))

;;; Text views

(defvar *view-marks* (make-hash-table :test #'eq :weakness :key)
  "For each text view that has a mark, as C-SPC sets it, the place of it.")

(defparameter *view-actions*
  (append *entry-actions*
          '(("C-n" . :next-line) ("C-p" . :previous-line)
            ("M-w" . :copy-region)))
  "The keys that edit a text view as Emacs does: those of the entries, and
the keys for the lines and for copying.")

(defun view-text (view)
  "Return the text that VIEW holds."
  (gir:property (text-view-buffer view) "text"))

(defun view-position (view)
  "Return the offset of the cursor of VIEW."
  (gir:property (text-view-buffer view) "cursor-position"))

(defun view-iter (view offset)
  "Return the iterator of VIEW at the character OFFSET."
  (nth-value 1 (gir:invoke ((text-view-buffer view) 'get-iter-at-offset)
                           offset)))

(defun view-region (view)
  "Return the start and the end of the region of VIEW: between the mark
and the cursor, or what is selected with the pointer. NIL when none."
  (let ((mark (gethash view *view-marks*))
        (position (view-position view)))
    (if mark
        (values (min mark position) (max mark position))
        (let ((bounds (multiple-value-list
                       (gir:invoke ((text-view-buffer view)
                                    'get-selection-bounds)))))
          (when (first bounds)
            (let ((one (gir:invoke ((second bounds) 'get-offset)))
                  (two (gir:invoke ((third bounds) 'get-offset))))
              (and (< one two) (values (min one two) (max one two)))))))))

(defun put-view (view text position mark)
  "Make TEXT what VIEW holds, changing only the part that differs, with the
cursor at POSITION and the text between MARK and POSITION selected when
MARK is not NIL."
  (let* ((*editing-entry* t)
         (buffer (text-view-buffer view))
         (old (view-text view))
         (start (mismatch old text)))
    (when start
      (let* ((old-end (mismatch old text :from-end t :start1 start
                                         :start2 start))
             (new-end (- (length text) (- (length old) old-end))))
        (gir:invoke (buffer 'delete) (view-iter view start)
                    (view-iter view old-end))
        (gir:invoke (buffer 'insert) (view-iter view start)
                    (subseq text start new-end) -1)))
    (if mark
        (gir:invoke (buffer 'select-range) (view-iter view position)
                    (view-iter view mark))
        (gir:invoke (buffer 'place-cursor) (view-iter view position)))
    (gir:invoke (view 'scroll-mark-onscreen)
                (gir:invoke (buffer 'get-insert)))))

(defun insert-in-view (view string)
  "Put STRING in VIEW at the cursor, in place of the region if there is
one, and leave the cursor after it."
  (let ((text (view-text view)))
    (multiple-value-bind (start end) (view-region view)
      (let ((start (or start (view-position view)))
            (end (or end (view-position view))))
        (remhash view *view-marks*)
        (put-view view
                  (concatenate 'string (subseq text 0 start) string
                               (subseq text end))
                  (+ start (length string))
                  nil)))))

(defun emit-view (view signal &rest integers)
  "Emit SIGNAL, a string, on the text view VIEW, with INTEGERS as its
arguments, of which there are none or three."
  (let ((pointer (gir::this-of view))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (if integers
        (cffi:foreign-funcall-pointer name () :pointer pointer
                                              :string signal
                                              :int (first integers)
                                              :int (second integers)
                                              :int (third integers)
                                              :void)
        (cffi:foreign-funcall-pointer name () :pointer pointer
                                              :string signal :void))))

(defun paste-in-view (view)
  "Have GTK put in VIEW what another program put on the clipboard, and
take that text onto the kill ring when it has come in."
  (let ((before (view-text view))
        (start (view-position view)))
    (setf *clipboard-stale* nil)
    (emit-view view "paste-clipboard")
    (glib:timeout-add
     150
     (lambda ()
       (let ((grew (- (length (view-text view)) (length before))))
         (when (plusp grew)
           (kill-receive (subseq (view-text view) start (+ start grew)))))
       nil))))

(defun yank-in-view (view)
  "Put the newest entry of the kill ring in VIEW, or, when another program
put something on the clipboard since, that."
  (use-clipboard view)
  (if *clipboard-stale*
      (paste-in-view view)
      (let ((kill (current-kill 0)))
        (when kill
          (insert-in-view view kill)))))

(defun move-view-lines (view step)
  "Move the cursor of VIEW STEP lines, 1 or -1, keeping the mark."
  (emit-view view "move-cursor" 3 step 0)
  (let ((mark (gethash view *view-marks*)))
    (when mark
      (put-view view (view-text view) (view-position view)
                (min mark (length (view-text view)))))))

(defun edit-view (view action)
  "Do the Emacs key ACTION in VIEW, a text view: one that TEXT-EDIT does,
or :SET-MARK, :KILL-REGION, :COPY-REGION, :YANK, :NEXT-LINE or
:PREVIOUS-LINE. Kills and copies go on the kill ring, and so on the
clipboard. Return true."
  (use-clipboard view)
  (let* ((text (view-text view))
         (position (view-position view))
         (mark (let ((mark (gethash view *view-marks*)))
                 (and mark (<= mark (length text)) mark)))
         (new text) (new-position position) (new-mark mark))
    (case action
      (:next-line (move-view-lines view 1) (setf new-mark :done))
      (:previous-line (move-view-lines view -1) (setf new-mark :done))
      (:set-mark (setf new-mark position))
      (:copy-region
       (multiple-value-bind (start end) (view-region view)
         (when (and start (< start end))
           (kill-new (subseq text start end))))
       (setf new-mark nil))
      (:kill-region
       (multiple-value-bind (start end) (view-region view)
         (when (and start (< start end))
           (kill-new (subseq text start end))
           (setf new (concatenate 'string (subseq text 0 start)
                                  (subseq text end))
                 new-position start)))
       (setf new-mark nil))
      (:yank
       (remhash view *view-marks*)
       (yank-in-view view)
       (setf new-mark :done))
      (t
       (multiple-value-bind (edited at killed)
           (text-edit text position action)
         (setf new edited
               new-position at)
         (cond ((and killed (plusp (length killed)))
                (kill-new killed)
                (setf new-mark nil))
               ((not (member action *motions*))
                (setf new-mark nil))))))
    (unless (eq new-mark :done)
      (if new-mark
          (setf (gethash view *view-marks*) new-mark)
          (remhash view *view-marks*))
      (put-view view new new-position
                (and new-mark (min new-mark (length new)))))
    t))

(defun view-key-handler (view)
  "Return a key handler, for the key controller of the text view VIEW,
that edits it with the keys of *VIEW-ACTIONS*, as Emacs does, and uses
them up. Typing in VIEW gives up the mark."
  (connect (text-view-buffer view) "changed"
           (lambda (buffer)
             (declare (ignore buffer))
             (unless *editing-entry*
               (remhash view *view-marks*))))
  (lambda (keyval state)
    (let ((action (cdr (assoc (chord-string keyval state) *view-actions*
                              :test #'equal))))
      (and action
           (edit-view view action)))))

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
    (let ((editing (entry-key-handler entry)))
      (connect-keys entry
                    (lambda (keyval state)
                      (or (run-key :location-entry keyval state view)
                          (funcall editing keyval state)))))
    stack))

(defun connect-pane-keys (source window)
  "Make the keys of the :PANE keymap work in WINDOW for the view that
SOURCE stands for, except while a question is open."
  (connect-keys window
                (lambda (keyval state)
                  (pane-key (resolve-view source) keyval state))))

(defmethod ask-in-bar ((view browser-view) question text function
                       &key (kind :directories) choices)
  (begin-bar-task view question text function
                  :kind kind :choices choices))

(defmethod set-address-question ((view browser-view) text)
  (setf (gir:property (browser-view-location-entry view)
                      "placeholder-text")
        text))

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
