(defpackage :yogi/ui/gtk/diff
  (:use :cl)
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:+propagation-phase-capture+
                #:box-append
                #:connect
                #:event-controller-propagation-phase
                #:label-xalign
                #:make-box
                #:make-gesture-click
                #:make-label
                #:make-scrolled-window
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-policy
                #:stack-add-named
                #:text-buffer-text
                #:text-view-buffer
                #:widget-add-controller
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-start
                #:widget-margin-top
                #:widget-vexpand-p)
  (:import-from :yogi/core/diff
                #:diff-buffer-left-title
                #:diff-buffer-right-title
                #:diff-buffer-rows
                #:diff-row-kind
                #:diff-row-left-number
                #:diff-row-left-text
                #:diff-row-right-number
                #:diff-buffer-path
                #:diff-row-right-text
                #:diff-side-tokens)
  (:import-from :yogi/workbench/diff
                #:open-diff-line)
  (:import-from :yogi/workbench/faces
                #:nord-color
                #:syntax-palette
                #:theme-color)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view-entry-stack)
  (:export #:make-diff-page
           #:diff-side-lines)
  (:documentation "The page of a difference in a pane: the old file on the
left and the new on the right, side by side, read only, as the source
control view of VS Code shows it. Both sides have a line for each row of
the difference, an empty one where a side has none, so that they line up,
and both scroll up and down together. Lines that were removed or changed
are tinted red on the left, those that were added or changed green on the
right, and the numbers of the lines are dim. A double click on a line goes
to that line of the file, as a buffer that edits it."))

(in-package :yogi/ui/gtk/diff)

;;; Code:

(defun gtk-namespace ()
  "Return the Gtk namespace of gir."
  (gir:require-namespace "Gtk" "4.0"))

(defun number-width (rows)
  "Return how many characters the greatest line number of ROWS takes, at
the least 3."
  (max 3 (length (princ-to-string
                  (loop :for row :in rows
                        :maximize (max (or (diff-row-left-number row) 0)
                                       (or (diff-row-right-number row)
                                           0)))))))

(defun diff-side-lines (rows side width)
  "Return the lines of the SIDE, :LEFT or :RIGHT, of ROWS, as strings of
the number of the line, in WIDTH characters, and its text. A side that has
no line for a row has the spaces of the number."
  (mapcar (lambda (row)
            (let ((number (if (eq side :left)
                              (diff-row-left-number row)
                              (diff-row-right-number row)))
                  (text (if (eq side :left)
                            (diff-row-left-text row)
                            (diff-row-right-text row))))
              (cond ((and (null number) (eq (diff-row-kind row) :note)
                          (eq side :left))
                     text)
                    ((and number text)
                     (format nil "~vD  ~A" width number text))
                    (t (make-string (+ width 2)
                                    :initial-element #\Space)))))
          rows))

(defun mix (base color amount)
  "Return the CSS text of the color that is AMOUNT, from 0 to 1, of COLOR
and the rest of BASE, both CSS text of the form #rrggbb."
  (flet ((channels (text)
           (loop :for start :in '(1 3 5)
                 :collect (parse-integer text :start start
                                              :end (+ start 2)
                                              :radix 16))))
    (format nil "#~{~2,'0X~}"
            (loop :for b :in (channels base)
                  :for c :in (channels color)
                  :collect (round (+ (* b (- 1 amount)) (* c amount)))))))

(defun make-line-tag (buffer name property color)
  "Add to the text BUFFER the tag called NAME that sets PROPERTY, a
string, to COLOR, and return it."
  (let ((tag (gir:invoke ((gtk-namespace) "TextTag" 'new) name)))
    (setf (gir:property tag property) color)
    (gir:invoke ((gir:invoke (buffer 'get-tag-table)) 'add) tag)
    tag))

(defun paint-line (buffer line tag &optional end-offset)
  "Apply TAG to LINE of BUFFER, counted from zero: all of it, or the
characters before END-OFFSET."
  (let ((start (nth-value 1 (gir:invoke (buffer 'get-iter-at-line) line)))
        (end (if end-offset
                 (nth-value 1 (gir:invoke (buffer 'get-iter-at-line-offset)
                                          line end-offset))
                 (nth-value 1 (gir:invoke (buffer 'get-iter-at-line)
                                          (1+ line))))))
    (gir:invoke (buffer 'apply-tag) tag start end)))

(defun fill-side (view rows side width diff)
  "Put the lines of the SIDE of ROWS in the text view VIEW, tint them for
what happened to them, and color the code as the file of the diff buffer
DIFF is read."
  (let* ((buffer (text-view-buffer view))
         (base (theme-color :editor-bg))
         (changed (make-line-tag
                   buffer (format nil "~A-changed" side)
                   "paragraph-background"
                   (mix base (nord-color (if (eq side :left)
                                             :nord11
                                             :nord14))
                        0.3)))
         (empty (make-line-tag buffer (format nil "~A-empty" side)
                               "paragraph-background"
                               (mix base (nord-color :nord3) 0.35)))
         (dim (make-line-tag buffer (format nil "~A-number" side)
                             "foreground" "#7b88a1")))
    (setf (text-buffer-text buffer)
          (format nil "~{~A~^~%~}" (diff-side-lines rows side width)))
    (loop :for row :in rows
          :for line :from 0
          :for kind := (diff-row-kind row)
          :for has := (if (eq side :left)
                          (diff-row-left-number row)
                          (diff-row-right-number row))
          :do (cond ((eq kind :note))
                    ((and has (not (eq kind :context)))
                     (paint-line buffer line changed))
                    ((and (not has) (not (eq kind :context)))
                     (paint-line buffer line empty)))
              (when has
                (paint-line buffer line dim (+ width 2))))
    (color-syntax buffer diff rows side width)))

(defun make-syntax-tag (buffer kind spec side)
  "Add to the text BUFFER the tag that colors the tokens of KIND on SIDE,
by SPEC, a color or a list of a color and the words :BOLD and :ITALIC, and
return it."
  (let ((tag (make-line-tag buffer
                            (format nil "~A-syntax-~(~A~)" side kind)
                            "foreground"
                            (if (consp spec) (first spec) spec))))
    (when (and (consp spec) (member :bold spec))
      (setf (gir:property tag "weight") 700))
    (when (and (consp spec) (member :italic spec))
      (setf (gir:property tag "style") 2))
    tag))

(defun color-syntax (buffer diff rows side width)
  "Color the code of the SIDE of ROWS, shown in the text BUFFER, as the
lexer of the file of the diff buffer DIFF reads it, with the colors of the
theme."
  (let ((tags (loop :for (kind . spec) :in (syntax-palette)
                    :collect (cons kind
                                   (make-syntax-tag buffer kind spec
                                                    side)))))
    (loop :for (start end kind)
            :in (diff-side-tokens (diff-buffer-path diff) rows side
                                  (diff-side-lines rows side width)
                                  (+ width 2))
          :for tag := (cdr (assoc kind tags))
          :when tag
            :do (gir:invoke (buffer 'apply-tag) tag
                            (nth-value 1 (gir:invoke
                                          (buffer 'get-iter-at-offset)
                                          start))
                            (nth-value 1 (gir:invoke
                                          (buffer 'get-iter-at-offset)
                                          end))))))

(defun row-at-point (view x y)
  "Return the index of the row that is at X and Y, in the coordinates of
the text view VIEW, which is the number of the line there. The view does
not scroll by itself, as the window round both sides does, so the
coordinates of the text are those of the view."
  (let ((iter (nth-value 1 (gir:invoke (view 'get-iter-at-location)
                                       (round x) (round y)))))
    (gir:invoke (iter 'get-line))))

(defun make-side (pane buffer rows side width)
  "Return the scrolled window of the text view for the SIDE of ROWS of the
diff BUFFER, shown in PANE. A double click on it opens the file."
  (let ((view (make-text-view))
        (scroller (make-scrolled-window))
        (click (make-gesture-click)))
    (setf (gir:property view "editable") nil
          (gir:property view "cursor-visible") nil
          (gir:property view "monospace") t
          (gir:property view "wrap-mode") 0
          (gir:property view "left-margin") 6
          (gir:property view "right-margin") 6
          (scrolled-window-child scroller) view
          (scrolled-window-policy scroller)
          (list +policy-type-automatic+ +policy-type-never+)
          (widget-hexpand-p scroller) t
          (event-controller-propagation-phase click)
          +propagation-phase-capture+)
    (widget-add-css-class view "diff-text")
    (fill-side view rows side width buffer)
    (connect click "pressed"
             (lambda (gesture presses x y)
               (declare (ignore gesture))
               (when (= presses 2)
                 (open-diff-line pane buffer (row-at-point view x y)))))
    (widget-add-controller view click)
    scroller))

(defun make-caption (text)
  "Return a small dim label that says TEXT, to go over a side."
  (let ((label (make-label :str (or text ""))))
    (setf (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-margin-start label) 10
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4)
    (widget-add-css-class label "diff-caption")
    label))

(defun make-diff-page (view buffer name)
  "Make the page of the diff BUFFER for the pane VIEW, add it to the stack
of VIEW as NAME, and return it."
  (let* ((rows (or (diff-buffer-rows buffer)
                   (list (yogi/core/diff:make-diff-row
                          :kind :note :left-text "No textual changes"))))
         (width (number-width rows))
         (page (make-box :orientation +orientation-vertical+ :spacing 0))
         (captions (make-box :orientation +orientation-horizontal+
                             :spacing 0))
         (sides (make-box :orientation +orientation-horizontal+
                          :spacing 1))
         (scroller (make-scrolled-window)))
    (setf (gir:property captions "homogeneous") t
          (gir:property sides "homogeneous") t
          (scrolled-window-child scroller) sides
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-automatic+)
          (widget-vexpand-p scroller) t
          (widget-hexpand-p page) t
          (widget-vexpand-p page) t)
    (box-append captions (make-caption (diff-buffer-left-title buffer)))
    (box-append captions (make-caption (diff-buffer-right-title buffer)))
    (box-append sides (make-side view buffer rows :left width))
    (box-append sides (make-side view buffer rows :right width))
    (box-append page captions)
    (box-append page scroller)
    (stack-add-named (browser-view-entry-stack view) page name)
    page))
