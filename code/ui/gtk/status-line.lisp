(defpackage :yogi/ui/gtk/status-line
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:button-child
                #:connect
                #:image-pixel-size
                #:label-ellipsize
                #:label-text
                #:label-wrap-p
                #:label-xalign
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-popover
                #:popover-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:widget-add-css-class
                #:widget-remove-css-class
                #:widget-hexpand-p
                #:widget-parent
                #:widget-tooltip-text
                #:widget-unparent
                #:widget-visible-p)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/core/process
                #:running-jobs)
  (:import-from :yogi/workbench/pane
                #:pane-frame
                #:resolve-view)
  (:import-from :yogi/workbench/status-line
                #:*echo-functions*
                #:*notice-functions*
                #:clear-echo
                #:notice-text
                #:notice-time
                #:notices
                #:read-notices
                #:segment-click
                #:segment-icon-name
                #:segment-name
                #:segment-text
                #:segment-tooltip
                #:segment-warning-p
                #:segment-silver-p
                #:side-segments
                #:unread-notices)
  (:export #:make-status-line)
  (:documentation "The status line of the GTK window: a bar along the bottom
with the segments of the pane in focus, a bell that lists the last notices,
and the echo of a command."))

(in-package :yogi/ui/gtk/status-line)


;;; Code:

(defconstant +ellipsize-end+ 3
  "The value of Pango's ellipsize mode that cuts a long text at its end.")

(defconstant +position-top+ 2
  "The value of GTK's position that puts a popover over its widget.")

(defvar *notice-seconds* 4
  "How many seconds a notice stays over the bell.")

(defvar *listed-notices* 12
  "How many of the last notices the bell lists.")


;;; The Segments

(defun make-segment-widget (segment source)
  "Return the widget of SEGMENT, and a function of the words and the icon
name that sets them. It is a flat button when SEGMENT has a function for a
click, which is called with the view that SOURCE stands for then, else a
box. An icon comes before the words, and each is shown only when there
is one."
  (let* ((click (segment-click segment))
         (box (make-box :orientation +orientation-horizontal+ :spacing 4))
         (image (make-image))
         (label (make-label :str "")))
    (setf (image-pixel-size image) 14
          (widget-visible-p image) nil
          (label-ellipsize label) +ellipsize-end+
          (label-xalign label) 0.0)
    (box-append box image)
    (box-append box label)
    (flet ((setter (text icon)
             (setf (widget-visible-p label) (and text t)
                   (widget-visible-p image) (and icon t))
             (when text
               (setf (label-text label) text))
             (when icon
               (setf (gir:property image "icon-name") icon))))
      (cond (click
             (let ((button (make-button)))
               (setf (button-child button) box)
               (widget-add-css-class button "flat")
               (widget-add-css-class button "status-line-segment")
               (connect button "clicked"
                        (lambda (button)
                          (declare (ignore button))
                          (funcall click (resolve-view source))))
               (values button #'setter)))
            (t
             (widget-add-css-class box "status-line-segment")
             (values box #'setter))))))


;;; The Bell

(defun clock-text (time)
  "Return the hour and the minute of the universal TIME, as 14:05."
  (multiple-value-bind (second minute hour) (decode-universal-time time)
    (declare (ignore second))
    (format nil "~2,'0D:~2,'0D" hour minute)))

(defun make-notice-popover (bell)
  "Return a popover over BELL, with no arrow, that is for the notices
to show in, and set its place over the bell."
  (let ((popover (make-popover)))
    (setf (widget-parent popover) bell
          (popover-has-arrow-p popover) nil
          (gir:property popover "position") +position-top+)
    popover))

(defun make-notice-label (text)
  "Return a label with TEXT that wraps."
  (let ((label (make-label :str text)))
    (setf (label-xalign label) 0.0
          (label-wrap-p label) t)
    label))

(defun fill-notice-list (popover source)
  "Put the last notices in POPOVER, newest first, with a button for all
the messages that yogi keeps, and tell that they were read."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 4)))
    (widget-add-css-class box "notice-list")
    (let ((last (notices)))
      (if last
          (loop :for notice :in last
                :repeat *listed-notices*
                :do (let ((row (make-box :orientation
                                         +orientation-horizontal+
                                         :spacing 10))
                          (time (make-label
                                 :str (clock-text (notice-time notice)))))
                      (widget-add-css-class time "dim-label")
                      (box-append row time)
                      (box-append row (make-notice-label
                                       (notice-text notice)))
                      (box-append box row)))
          (let ((none (make-label :str "Nothing was said yet")))
            (widget-add-css-class none "dim-label")
            (box-append box none))))
    (let ((all (make-button :label "All messages")))
      (widget-add-css-class all "flat")
      (connect all "clicked"
               (lambda (button)
                 (declare (ignore button))
                 (popover-popdown popover)
                 (let ((frame (pane-frame (resolve-view source))))
                   (when frame
                     (run-command :show-messages frame)))))
      (box-append box all))
    (setf (popover-child popover) box)
    (read-notices)))

(defun make-bell (source)
  "Return the bell of the status line: a button that lists the last notices,
a function of no arguments that sets its icon, with a dot when there are
notices that were not read, a function of a notice that shows it over the
bell for a few seconds, and the popover that the notices show in, which
is to be taken off the bell when it goes."
  (let* ((bell (make-button :icon-name "yogi-bell-symbolic"))
         (list (make-notice-popover bell))
         (toast (make-notice-popover bell))
         (shown 0))
    (widget-add-css-class bell "flat")
    (widget-add-css-class bell "status-line-segment")
    (widget-add-css-class bell "bell")
    (widget-add-css-class toast "notice-toast")
    (setf (widget-tooltip-text bell) "What yogi said"
          (gir:property toast "autohide") nil
          (gir:property toast "can-target") nil
          (gir:property toast "focusable") nil)
    (flet ((paint ()
             (setf (gir:property bell "icon-name")
                   (if (plusp (unread-notices))
                       "yogi-bell-dot-symbolic"
                       "yogi-bell-symbolic"))))
      (connect bell "clicked"
               (lambda (bell)
                 (declare (ignore bell))
                 (popover-popdown toast)
                 (fill-notice-list list source)
                 (popover-popup list)
                 (paint)))
      (values bell
              #'paint
              (lambda (notice)
                (let ((mine (incf shown)))
                  (setf (popover-child toast)
                        (make-notice-label (notice-text notice)))
                  (paint)
                  (unless (gir:property list "visible")
                    (popover-popup toast))
                  (glib:timeout-add (* 1000 *notice-seconds*)
                                    (lambda ()
                                      (when (= mine shown)
                                        (popover-popdown toast))
                                      nil))))
              (list list toast)))))


;;; The Status Line

(defun make-status-line (source)
  "Return the status line for the window of the view that SOURCE stands
for, and a function of no arguments that makes it say what it should of
that view now. The segments of the left side are at the left, and those
of the right side at the right, the bell last of all."
  (let ((bar (make-box :orientation +orientation-horizontal+ :spacing 2))
        (left (make-box :orientation +orientation-horizontal+ :spacing 2))
        (right (make-box :orientation +orientation-horizontal+
                         :spacing 2))
        (spacer (make-box :orientation +orientation-horizontal+ :spacing 0))
        (shown '())
        (alive t))
    (setf (widget-hexpand-p spacer) t
          (widget-hexpand-p left) t)
    (widget-add-css-class bar "status-line")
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
    (multiple-value-bind (bell paint show popovers) (make-bell source)
      (box-append right bell)
      (box-append bar left)
      (box-append bar spacer)
      (box-append bar right)
      (let ((say (lambda ()
                   (let ((view (resolve-view source)))
                     (dolist (item shown)
                       (destructuring-bind (segment widget setter) item
                         (let ((text (segment-text (segment-name segment)
                                                   view))
                               (icon (segment-icon-name
                                      (segment-name segment) view)))
                           (when (equal text "")
                             (setf text nil))
                           (setf (widget-visible-p widget)
                                 (and (or text icon) t))
                           (when (or text icon)
                             (funcall setter text icon))
                           (if (segment-silver-p (segment-name segment) view)
                               (widget-add-css-class
                                widget "status-line-silver")
                               (widget-remove-css-class
                                widget "status-line-silver"))
                           (if (segment-warning-p (segment-name segment)
                                                  view)
                               (widget-add-css-class widget
                                                     "status-line-warning")
                               (widget-remove-css-class
                                widget "status-line-warning")))))
                     (funcall paint))))
            (jobs 0)
            (echoed nil))
        (setf echoed
              (lambda (echo)
                (when alive
                  (funcall say)
                  (let ((seconds (setting :echo-seconds)))
                    (when (and echo seconds)
                      (glib:timeout-add (ceiling (* 1000 seconds))
                                        (lambda ()
                                          (clear-echo echo)
                                          nil)))))))
        (push show *notice-functions*)
        (push echoed *echo-functions*)
        (connect bar "destroy"
                 (lambda (bar)
                   (declare (ignore bar))
                   (setf alive nil
                         *notice-functions*
                         (remove show *notice-functions*)
                         *echo-functions*
                         (remove echoed *echo-functions*))
                   (dolist (popover popovers)
                     (widget-unparent popover))))
        ;; Jobs end without anyone telling the status line, so it looks.
        (glib:timeout-add 500
                          (lambda ()
                            (when alive
                              (let ((count (length (running-jobs))))
                                (unless (= count jobs)
                                  (setf jobs count)
                                  (funcall say)))
                              t)))
        (values bar say)))))
