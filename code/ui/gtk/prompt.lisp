(defpackage :yogi/ui/gtk/prompt
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:box-append
                #:connect
                #:editable-position
                #:editable-text
                #:label-text
                #:make-box
                #:make-entry
                #:make-label
                #:make-stack
                #:stack-add-named
                #:stack-visible-child-name
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-visible-p)
  (:import-from :yogi/workbench/pane
                #:refresh-status-line
                #:resolve-view)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-prompt-bar
                #:pane-view-prompt-entry
                #:pane-view-prompt-label
                #:pane-view-status-label)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/ui/gtk/field-keys
                #:entry-key-handler)
  (:import-from :yogi/workbench/prompt
                #:close-prompt
                #:finish-prompt
                #:open-prompt
                #:prompt-input
                #:prompt-key
                #:prompt-kind
                #:prompt-question
                #:show-completion
                #:typed-prompt-p)
  (:export #:make-prompt-bar
           #:connect-prompt-keys)
  (:documentation "The prompt of a pane in GTK: the entry at the bottom
where a question is answered, drawn in place of the status line while one is
asked."))

(in-package :yogi/ui/gtk/prompt)


;;; Code:

(defun fit-prompt-bar (view)
  "Show the prompt of VIEW only while a question is being asked in
it. What the status line says is said in the status line."
  (let ((stack (pane-view-prompt-bar view)))
    (setf (widget-visible-p stack)
          (equal (stack-visible-child-name stack) "prompt"))))

(defun make-prompt-bar (view)
  "Return the prompt of VIEW, which shows the status line of VIEW
until a question is asked."
  (let ((stack (make-stack))
        (box (make-box :orientation +orientation-horizontal+ :spacing 8))
        (label (make-label :str ""))
        (entry (make-entry)))
    (setf (widget-margin-start box) 12
          (widget-margin-end box) 12
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2
          (widget-hexpand-p entry) t)
    (widget-add-css-class entry "prompt-entry")
    (connect-keys entry (entry-key-handler entry))
    (box-append box label)
    (box-append box entry)
    (stack-add-named stack (pane-view-status-label view) "status")
    (stack-add-named stack box "prompt")
    (setf (stack-visible-child-name stack) "status"
          (pane-view-prompt-bar view) stack
          (pane-view-prompt-label view) label
          (pane-view-prompt-entry view) entry)
    (flet ((fit (&rest arguments)
             (declare (ignore arguments))
             (fit-prompt-bar view)))
      (connect (pane-view-status-label view) "notify::label"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (refresh-status-line view)))
      (connect stack "notify::visible-child-name" #'fit))
    (fit-prompt-bar view)
    (connect entry "activate"
             (lambda (entry)
               (finish-prompt view t (editable-text entry))))
    stack))

(defun hide-letters (entry hidden)
  "Make ENTRY show dots in place of the letters typed in it when HIDDEN,
and the letters when not."
  (setf (gir:property entry "visibility") (not hidden)))

(defmethod open-prompt ((view pane-view) prompt text)
  (let ((entry (pane-view-prompt-entry view))
        (path-p (typed-prompt-p prompt)))
    (hide-letters entry (eq (prompt-kind prompt) :secret))
    (setf (label-text (pane-view-prompt-label view))
          (prompt-question prompt)
          (widget-visible-p entry) path-p
          (stack-visible-child-name (pane-view-prompt-bar view))
          "prompt")
    (when path-p
      (setf (editable-text entry) text)
      (widget-grab-focus entry)
      (setf (editable-position entry) -1))))

(defmethod close-prompt ((view pane-view) prompt)
  (when (eq (prompt-kind prompt) :secret)
    (setf (editable-text (pane-view-prompt-entry view)) "")
    (hide-letters (pane-view-prompt-entry view) nil))
  (setf (stack-visible-child-name (pane-view-prompt-bar view))
        "status"))

(defmethod prompt-input ((view pane-view))
  (editable-text (pane-view-prompt-entry view)))

(defmethod show-completion ((view pane-view) text question)
  (let ((entry (pane-view-prompt-entry view)))
    (setf (editable-text entry) text
          (editable-position entry) -1
          (label-text (pane-view-prompt-label view)) question)))

(defun connect-prompt-keys (source window)
  "Make the keys in WINDOW answer the question being asked in the view
that SOURCE stands for, with YOGI/WORKBENCH/STATUS-LINE:PROMPT-KEY. Without a
question, no key is used."
  (connect-keys window
                (lambda (keyval state)
                  (prompt-key (resolve-view source) keyval state))))
