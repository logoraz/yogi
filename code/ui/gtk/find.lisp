(defpackage :yogi/ui/gtk/find
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:editable-position
                #:editable-select-region
                #:editable-selection-bounds
                #:editable-text
                #:label-text
                #:make-box
                #:make-entry
                #:make-event-controller-focus
                #:make-label
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-end
                #:widget-margin-start
                #:widget-tooltip-text
                #:widget-visible-p)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/workbench/editor
                #:editor-state)
  (:import-from :yogi/workbench/find
                #:apply-find-setting
                #:close-find
                #:close-find-panel
                #:find-field
                #:find-field-position
                #:find-field-selection
                #:find-focused
                #:find-key
                #:find-replace-all
                #:find-replace-one
                #:find-step
                #:find-typed
                #:finding-replace-p
                #:focus-find-field
                #:mark-matches
                #:note-field-change
                #:open-find-panel
                #:pane-finding
                #:set-find-field
                #:show-find)
  (:import-from :yogi/workbench/window
                #:resolve-view)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-find-panel)
  (:import-from :yogi/ui/gtk/basket
                #:make-icon-button
                #:make-toggle
                #:widget-of)
  (:import-from :yogi/ui/gtk/buffer
                #:*window-functions*
                #:iter-at
                #:offset-in-window-p
                #:sbuf-of)
  (:import-from :yogi/ui/gtk/location
                #:connect-keys)
  (:export #:make-find-panel
           #:connect-find-keys)
  (:documentation "The find bar of a pane of the GTK window: a line along
the bottom of the pane with the Find entry, the toggles of the case, of
whole words and of a regular expression, the count of the matches, the
buttons for the next and the one before, and one to close it, and under
it, when it is asked for, a line to replace with. What it does is in
YOGI/WORKBENCH/FIND, and the matches are shown in the text with tags."))

(in-package :yogi/ui/gtk/find)


;;; Code:

(defstruct (bar (:copier nil))
  "The widgets of a find bar: the BOX of it, the ROW of the replace
entry, the entries FIND and REPLACE, the COUNT label, the TOGGLES, a list
of (SETTING . BUTTON), the CHEVRON button that shows the replace row, and
FOCUSED, the entries that have the focus."
  box row find replace count toggles chevron (focused '()))

(defvar *quiet* nil
  "True while the bar is being set from the state, so that what that
changes is not taken for what the user did.")

(defun bar-of (view)
  "Return the find bar of VIEW."
  (browser-view-find-panel view))

(defun track-focus (bar entry key)
  "Note in BAR whether ENTRY has the focus, as KEY, :FIND or :REPLACE."
  (let ((focus (make-event-controller-focus)))
    (connect focus "enter"
             (lambda (controller)
               (declare (ignore controller))
               (pushnew key (bar-focused bar))))
    (connect focus "leave"
             (lambda (controller)
               (declare (ignore controller))
               (setf (bar-focused bar)
                     (remove key (bar-focused bar)))))
    (widget-add-controller entry focus)))

(defun make-count ()
  "Return the label that says how many matches there are."
  (let ((label (make-label :str "")))
    (widget-add-css-class label "find-count")
    (widget-add-css-class label "dim-label")
    label))

(defun show-replace-row (bar shown)
  "Show the line of the replace entry of BAR when SHOWN, and say which
chevron it is."
  (setf (widget-visible-p (bar-row bar)) (and shown t))
  (setf (gir:property (bar-chevron bar) "icon-name")
        (if shown
            "yogi-chevron-down-symbolic"
            "yogi-chevron-right-symbolic")))

(defun make-find-panel (view)
  "Return the find bar of VIEW, hidden, and keep it in VIEW."
  (let* ((box (make-box :orientation +orientation-vertical+ :spacing 4))
         (top (make-box :orientation +orientation-horizontal+ :spacing 4))
         (row (make-box :orientation +orientation-horizontal+ :spacing 4))
         (find (make-entry))
         (replace (make-entry))
         (count (make-count))
         (bar (make-bar :box box :row row :find find :replace replace
                        :count count))
         (chevron (make-icon-button
                   "yogi-chevron-right-symbolic" "Show replace"
                   (lambda ()
                     (let ((state (pane-finding view)))
                       (setf (finding-replace-p state)
                             (not (finding-replace-p state)))
                       (show-replace-row bar (finding-replace-p state))
                       (when (finding-replace-p state)
                         (focus-find-field view :replace)))))))
    (setf (bar-chevron bar) chevron
          (widget-hexpand-p find) t
          (widget-hexpand-p replace) t
          (widget-visible-p box) nil
          (widget-visible-p row) nil
          (widget-margin-start row) 0)
    (setf (gir:property find "placeholder-text") "Find"
          (gir:property replace "placeholder-text") "Replace")
    (widget-add-css-class box "find-panel")
    (box-append top chevron)
    (box-append top find)
    (loop :for (name label tooltip) :in
          '((:find-match-case "Aa" "Match case (M-c)")
            (:find-whole-word "ab" "Whole word (M-w)")
            (:find-regex ".*" "Regular expression (M-r)"))
          :do (let ((name name))
                (let ((toggle (make-toggle
                               label tooltip (setting name)
                               (lambda (on)
                                 (unless *quiet*
                                   (apply-find-setting view name on))))))
                  (push (cons name toggle) (bar-toggles bar))
                  (box-append top (widget-of toggle)))))
    (box-append top count)
    (box-append top (make-icon-button
                     "yogi-arrow-up-symbolic" "Previous match (C-r)"
                     (lambda () (find-step view t))))
    (box-append top (make-icon-button
                     "yogi-arrow-down-symbolic" "Next match (C-s)"
                     (lambda () (find-step view nil))))
    (box-append top (make-icon-button
                     "yogi-clear-symbolic" "Close (Escape)"
                     (lambda () (close-find view))))
    (let ((spacer (make-label :str "")))
      (setf (gir:property spacer "width-request") 24)
      (box-append row spacer))
    (box-append row replace)
    (box-append row (make-icon-button
                     "yogi-replace-symbolic" "Replace (Enter)"
                     (lambda () (find-replace-one view))))
    (box-append row (make-icon-button
                     "yogi-collapse-symbolic" "Replace all (C-M-Return)"
                     (lambda () (find-replace-all view))))
    (box-append box top)
    (box-append box row)
    (connect find "changed"
             (lambda (entry)
               (declare (ignore entry))
               (unless *quiet*
                 (note-field-change view :find)
                 (find-typed view))))
    (connect replace "changed"
             (lambda (entry)
               (declare (ignore entry))
               (unless *quiet*
                 (note-field-change view :replace))))
    (track-focus bar find :find)
    (track-focus bar replace :replace)
    (setf (browser-view-find-panel view) bar)
    box))


;;; What the toolkit does for YOGI/WORKBENCH/FIND

(defmethod open-find-panel ((view browser-view) text replace-p)
  (let ((bar (bar-of view)))
    (let ((*quiet* t))
      (setf (editable-text (bar-find bar)) text)
      (show-replace-row bar replace-p))
    (setf (widget-visible-p (bar-box bar)) t)
    (widget-grab-focus (bar-find bar))
    (editable-select-region (bar-find bar) 0 -1)))

(defmethod close-find-panel ((view browser-view))
  (let ((bar (bar-of view)))
    (setf (widget-visible-p (bar-box bar)) nil
          (bar-focused bar) '())))

(defmethod find-field ((view browser-view) which)
  (let ((bar (bar-of view)))
    (editable-text (if (eq which :replace)
                       (bar-replace bar)
                       (bar-find bar)))))

(defun field-entry (view which)
  "Return the entry WHICH, :FIND or :REPLACE, of the find bar of VIEW."
  (let ((bar (bar-of view)))
    (if (eq which :replace) (bar-replace bar) (bar-find bar))))

(defmethod find-field-position ((view browser-view) which)
  (editable-position (field-entry view which)))

(defmethod find-field-selection ((view browser-view) which)
  (multiple-value-bind (selected start end)
      (editable-selection-bounds (field-entry view which))
    (and selected (< start end) (values start end))))

(defmethod set-find-field ((view browser-view) which text position mark)
  (let ((entry (field-entry view which)))
    (unless (string= text (editable-text entry))
      (setf (editable-text entry) text))
    (setf (editable-position entry) position)
    (when mark
      (editable-select-region entry mark position))))

(defmethod find-focused ((view browser-view))
  (let ((focused (bar-focused (bar-of view))))
    (cond ((member :replace focused) :replace)
          ((member :find focused) :find))))

(defmethod focus-find-field ((view browser-view) which)
  (let ((bar (bar-of view)))
    (when (eq which :replace)
      (show-replace-row bar t))
    (let ((entry (if (eq which :replace)
                     (bar-replace bar)
                     (bar-find bar))))
      (widget-grab-focus entry)
      (editable-select-region entry 0 -1))))

(defmethod show-find ((view browser-view) text problem-p)
  (let* ((bar (bar-of view))
         (*quiet* t))
    (setf (label-text (bar-count bar)) text)
    (if problem-p
        (widget-add-css-class (bar-count bar) "error")
        (gir:invoke ((bar-count bar) 'remove-css-class) "error"))
    (loop :for (name . toggle) :in (bar-toggles bar)
          :do (gir:invoke (toggle 'set-active) (and (setting name) t)))))


;;; The matches in the text

(defconstant +marked-around+ 2500
  "How many matches on each side of the current one are shown, so that a
text with a hundred thousand of them is not slowed down.")

(defvar *marks* (make-hash-table)
  "What each GtkSource buffer shows of a find, as (MATCHES . INDEX), by
the address of the buffer, so that it is shown again when the window of
a big text is made again.")

(defun buffer-key (sbuf)
  "Return the key of SBUF in *MARKS*."
  (cffi:pointer-address (gir::this-of sbuf)))

(defun find-tag (sbuf name properties)
  "Return the tag called NAME of SBUF, made with PROPERTIES, a list of a
property name and its value each, when it is not there yet."
  (let ((table (gir:invoke (sbuf 'get-tag-table))))
    (or (gir:invoke (table 'lookup) name)
        (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
               (tag (gir:invoke (gtk "TextTag" 'new) name)))
          (loop :for (key value) :on properties :by #'cddr
                :do (setf (gir:property tag key) value))
          (gir:invoke (table 'add) tag)
          tag))))

(defun clear-marks (sbuf)
  "Take the tags of the matches off all the text of SBUF."
  (let ((end (gir:invoke (sbuf 'get-char-count))))
    (dolist (name '("yogi-find" "yogi-find-current"))
      (let ((tag (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'lookup)
                             name)))
        (when tag
          (gir:invoke (sbuf 'remove-tag) tag
                      (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset) 0))
                      (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset)
                                               end))))))))

(defun apply-marks (sbuf matches index)
  "Put the tags of the matches on the text of SBUF: the one at INDEX in
the color of the current match, and about it the rest."
  (let ((all (find-tag sbuf "yogi-find" '("background" "#4c5f78")))
        (current (find-tag sbuf "yogi-find-current"
                           '("background" "#ebcb8b"
                             "foreground" "#2e3440")))
        (from (max 0 (- (or index 0) +marked-around+)))
        (to (min (length matches) (+ (or index 0) +marked-around+ 1))))
    (loop :for position :from from :below to
          :do (let ((match (svref matches position)))
                (when (and (offset-in-window-p sbuf (car match))
                           (offset-in-window-p sbuf (cdr match)))
                  (gir:invoke (sbuf 'apply-tag)
                              (if (eql position index) current all)
                              (iter-at sbuf (car match))
                              (iter-at sbuf (cdr match))))))))

(defun scroll-to-cursor (editor)
  "Scroll EDITOR to its cursor, which is at the current match."
  (let ((mark (gir:invoke ((sbuf-of editor) 'get-insert))))
    (gir:invoke (editor 'scroll-to-mark) mark 0.1d0 t 0d0 0.4d0)))

(defmethod mark-matches (editor matches index)
  (let ((sbuf (sbuf-of editor)))
    (clear-marks sbuf)
    (cond ((zerop (length matches))
           (remhash (buffer-key sbuf) *marks*))
          (t
           (setf (gethash (buffer-key sbuf) *marks*)
                 (cons matches index))
           (apply-marks sbuf matches index)
           (when index
             (scroll-to-cursor editor)
             (glib:idle-add (lambda ()
                              (scroll-to-cursor editor)
                              nil)))))))

(defun mark-again (sbuf)
  "Show the find in SBUF again, after the window of a big text was
made again, which took the tags off."
  (let ((marks (gethash (buffer-key sbuf) *marks*)))
    (when marks
      (apply-marks sbuf (car marks) (cdr marks)))))

(pushnew 'mark-again *window-functions*)


;;; Keys

(defun connect-find-keys (source window)
  "Make the keys of the find bar work in WINDOW for the view that SOURCE
stands for, while one of its entries has the focus."
  (connect-keys window
                (lambda (keyval state)
                  (find-key (resolve-view source) keyval state))))
