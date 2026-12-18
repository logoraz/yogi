(defpackage :yogi/view/gtk/echo
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:box-append
                #:button-label
                #:connect
                #:label-ellipsize
                #:label-text
                #:label-xalign
                #:make-box
                #:make-button
                #:make-label
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-tooltip-text
                #:widget-visible-p)
  (:import-from :yogi/view/pane
                #:resolve-view)
  (:import-from :yogi/view/echo
                #:segment-click
                #:segment-name
                #:segment-tooltip
                #:segment-text
                #:side-segments)
  (:export #:make-echo-area)
  (:documentation "The echo area of the GTK window: a bar along the
bottom with a label or a button for each segment of YOGI/VIEW/ECHO."))

(in-package :yogi/view/gtk/echo)


;;; Code:

(defconstant +ellipsize-end+ 3
  "The value of Pango's ellipsize mode that cuts a long text at its end.")

;;; The Widget

(defun make-segment-widget (segment source)
  "Return the widget of SEGMENT, and a function that sets its text. It is
a flat button when SEGMENT has a function for a click, which is called
with the view that SOURCE stands for then, else a label."
  (let ((click (segment-click segment)))
    (if click
        (let ((button (make-button :label "")))
          (widget-add-css-class button "flat")
          (widget-add-css-class button "echo-segment")
          (connect button "clicked"
                   (lambda (button)
                     (declare (ignore button))
                     (funcall click (resolve-view source))))
          (values button (lambda (text) (setf (button-label button) text))))
        (let ((label (make-label :str "")))
          (widget-add-css-class label "echo-segment")
          (setf (label-ellipsize label) +ellipsize-end+
                (label-xalign label) 0.0)
          (values label (lambda (text) (setf (label-text label) text)))))))

(defun make-echo-area (source)
  "Return the echo area for the window of the view that SOURCE stands
for, and a function of no arguments that makes it say what it should of
that view now. The segments of the left side are at the left, and those
of the right side at the right."
  (let ((bar (make-box :orientation +orientation-horizontal+ :spacing 2))
        (left (make-box :orientation +orientation-horizontal+ :spacing 6))
        (right (make-box :orientation +orientation-horizontal+
                         :spacing 6))
        (spacer (make-box :orientation +orientation-horizontal+ :spacing 0))
        (shown '()))
    (setf (widget-hexpand-p spacer) t
          (widget-hexpand-p left) t)
    (widget-add-css-class bar "echo-area")
    (flet ((add (box segment)
             (multiple-value-bind (widget setter)
                 (make-segment-widget segment source)
               (when (segment-tooltip segment)
                 (setf (widget-tooltip-text widget)
                       (segment-tooltip segment)))
               (setf (widget-visible-p widget) nil)
               (box-append box widget)
               (push (list segment widget setter) shown))))
      (dolist (segment (side-segments :left))
        (add left segment))
      (dolist (segment (side-segments :right))
        (add right segment)))
    (box-append bar left)
    (box-append bar spacer)
    (box-append bar right)
    (values bar
            (lambda ()
              (let ((view (resolve-view source)))
                (dolist (item shown)
                  (destructuring-bind (segment widget setter) item
                    (let ((text (segment-text (segment-name segment)
                                              view)))
                      (setf (widget-visible-p widget) (and text t))
                      (when text
                        (funcall setter text))))))))))
