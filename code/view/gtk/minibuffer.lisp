(defpackage :yogi/view/gtk/minibuffer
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
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-visible-p)
  (:import-from :yogi/view/pane
                #:refresh-echelon
                #:resolve-view)
  (:import-from :yogi/view/minibuffer
                #:close-prompt
                #:finish-prompt
                #:open-prompt
                #:prompt-input
                #:prompt-key
                #:prompt-kind
                #:prompt-question
                #:show-completion
                #:typed-prompt-p)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view
                #:browser-view-minibuffer
                #:browser-view-prompt-entry
                #:browser-view-prompt-label
                #:browser-view-status-label)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:export #:make-minibuffer
           #:connect-minibuffer-keys)
  (:documentation "The line at the bottom of the GTK window, which is the
status line until a question needs asking, and shows the questions of
YOGI/VIEW/MINIBUFFER."))

(in-package :yogi/view/gtk/minibuffer)


;;; Code:

;;; Code:

(defun fit-minibuffer (view)
  "Show the minibuffer of VIEW only while a question is being asked in
it. What the status line says is said in the echelon."
  (let ((stack (browser-view-minibuffer view)))
    (setf (widget-visible-p stack)
          (equal (stack-visible-child-name stack) "prompt"))))

(defun make-minibuffer (view)
  "Return the minibuffer of VIEW, which shows the status line of VIEW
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
    (box-append box label)
    (box-append box entry)
    (stack-add-named stack (browser-view-status-label view) "status")
    (stack-add-named stack box "prompt")
    (setf (stack-visible-child-name stack) "status"
          (browser-view-minibuffer view) stack
          (browser-view-prompt-label view) label
          (browser-view-prompt-entry view) entry)
    (flet ((fit (&rest arguments)
             (declare (ignore arguments))
             (fit-minibuffer view)))
      (connect (browser-view-status-label view) "notify::label"
               (lambda (&rest arguments)
                 (declare (ignore arguments))
                 (refresh-echelon view)))
      (connect stack "notify::visible-child-name" #'fit))
    (fit-minibuffer view)
    (connect entry "activate"
             (lambda (entry)
               (finish-prompt view t (editable-text entry))))
    stack))

(defun hide-letters (entry hidden)
  "Make ENTRY show dots in place of the letters typed in it when HIDDEN,
and the letters when not."
  (setf (gir:property entry "visibility") (not hidden)))

(defmethod open-prompt ((view browser-view) prompt text)
  (let ((entry (browser-view-prompt-entry view))
        (path-p (typed-prompt-p prompt)))
    (hide-letters entry (eq (prompt-kind prompt) :secret))
    (setf (label-text (browser-view-prompt-label view))
          (prompt-question prompt)
          (widget-visible-p entry) path-p
          (stack-visible-child-name (browser-view-minibuffer view))
          "prompt")
    (when path-p
      (setf (editable-text entry) text)
      (widget-grab-focus entry)
      (setf (editable-position entry) -1))))

(defmethod close-prompt ((view browser-view) prompt)
  (when (eq (prompt-kind prompt) :secret)
    (setf (editable-text (browser-view-prompt-entry view)) "")
    (hide-letters (browser-view-prompt-entry view) nil))
  (setf (stack-visible-child-name (browser-view-minibuffer view))
        "status"))

(defmethod prompt-input ((view browser-view))
  (editable-text (browser-view-prompt-entry view)))

(defmethod show-completion ((view browser-view) text question)
  (let ((entry (browser-view-prompt-entry view)))
    (setf (editable-text entry) text
          (editable-position entry) -1
          (label-text (browser-view-prompt-label view)) question)))

(defun connect-minibuffer-keys (source window)
  "Make the keys in WINDOW answer the question being asked in the view
that SOURCE stands for, with YOGI/VIEW/MINIBUFFER:PROMPT-KEY. Without a
question, no key is used."
  (connect-keys window
                (lambda (keyval state)
                  (prompt-key (resolve-view source) keyval state))))
