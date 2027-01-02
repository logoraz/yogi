(defpackage :yogi/ui/gtk/search-panel
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:+orientation-horizontal+
                #:box-append
                #:image-pixel-size
                #:label-xalign
                #:list-box-get-row-at-index
                #:make-box
                #:make-image
                #:make-label
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-valign)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:hit-places)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-field-value
                #:item-count
                #:item-detail
                #:item-name
                #:item-path
                #:row-depth
                #:row-open-p)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap
                #:run-key)
  (:import-from :yogi/core/regex
                #:file-hit-name
                #:line-hit-number
                #:line-hit-ranges
                #:line-hit-text)
  (:import-from :yogi/core/buffer
                #:find-text-buffer)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/core/search-basket
                #:hit-item
                #:hit-item-hit
                #:match-item
                #:match-item-line
                #:name-item
                #:name-item-hit
                #:search-basket
                #:search-basket-file-count
                #:search-basket-matches
                #:search-basket-messenger
                #:search-files-found
                #:search-replace)
  (:import-from :yogi/workbench/basket
                #:open-hit
                #:perform-action
                #:select-match)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view)
  (:import-from :yogi/ui/gtk/basket
                #:find-page
                #:page-frame
                #:show-page)
  (:import-from :yogi/workbench/pane
                #:focus-entries
                #:pane-directory
                #:pane-editors)
  (:import-from :yogi/workbench/buffer
                #:line-offset
                #:open-text-file)
  (:import-from :yogi/ui/gtk/buffer
                #:sbuf-of
                #:sliced-editor-p)
  (:import-from :yogi/workbench/editor
                #:select-offsets)
  (:import-from :yogi/workbench/faces
                #:file-icon-name
                #:theme-color)
  (:import-from :yogi/ui/gtk/search-view
                #:escape-markup)
  (:import-from :yogi/ui/gtk/icons
                #:make-icon)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:import-from :yogi/workbench/prompt
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:alert
                #:set-zone
                #:frame-active
                #:frame-rail)
  (:import-from :yogi/ui/gtk/basket-page
                #:after-make-page
                #:page-fields
                #:page-list-box)
  (:import-from :yogi/ui/gtk/basket-items
                #:add-item-buttons
                #:make-item-widget)
  (:import-from :yogi/ui/gtk/basket-inputs
                #:reveal-group)
  (:import-from :yogi/ui/gtk/basket-focus
                #:focus-page)
  (:export #:snippet)
  (:documentation "The Search view of the sidebar, as the Search view of
VS Code has it: a line to type what to look for, with buttons for the
case, whole words and regular expressions, a line for what to put in
its place, and under them what was found, grouped by file, each file
with the number of matches in it and under it the lines, with what
matched marked. A click on a line opens the file at the match, and one
on a file shuts or opens its lines.

The basket of the search does the work and the page of the basket draws
the lines and the buttons, so this is what is special to a search: the
look of what it found, going to a match, and the keys of the lines."))

(in-package :yogi/ui/gtk/search-panel)


;;; Code:

(defparameter *highlight*
  "background=\"#613214\""
  "The Pango attributes of the part of a line that matched.")


;;; Rows

(defun snippet (text ranges)
  "Return what to show of the line TEXT, which RANGES, a list of (START .
END), mark: the line with the white space at its start gone, and the
start of it cut away, for an ellipsis, when the first match is far in,
and the ranges as they are in what is shown. The text is the first
value, the ranges the second."
  (let* ((trim (or (position-if-not (lambda (char)
                                      (member char '(#\Space #\Tab)))
                                    text)
                   0))
         (first-start (if ranges (car (first ranges)) 0))
         (cut (if (> (- first-start trim) 30)
                  (- first-start 25)
                  trim))
         (shown (concatenate 'string (if (> cut trim) "..." "")
                             (subseq text cut)))
         (shift (- (if (> cut trim) 3 0) cut)))
    (values shown
            (loop :for (start . end) :in ranges
                  :when (>= start cut)
                    :collect (cons (+ start shift) (+ end shift))))))

(defun line-markup (text ranges)
  "Return the line TEXT as markup, with the parts that RANGES mark, as
SNIPPET gives them, set off."
  (with-output-to-string (out)
    (let ((from 0))
      (loop :for (start . end) :in ranges
            :do (write-string (escape-markup (subseq text from start)) out)
                (format out "<span ~A>~A</span>" *highlight*
                        (escape-markup (subseq text start end)))
                (setf from end))
      (write-string (escape-markup (subseq text from)) out))))

(defun make-markup-label (markup tooltip)
  "Return a label of MARKUP, that is cut with an ellipsis at its end when
it is too long, and that shows TOOLTIP when the pointer rests on it."
  (let ((label (make-label :str "")))
    (setf (gir:property label "use-markup") t
          (gir:property label "label") markup
          (gir:property label "ellipsize") 3
          (label-xalign label) 0.0
          (widget-hexpand-p label) t
          (widget-tooltip-text label) tooltip)
    label))

(defmethod make-item-widget ((item hit-item) page owner row)
  "A file with matches: the icon of its kind, its name in orange, the
directory it is in, dimmed, the number of matches in a green bubble and a
button to replace in it."
  (declare (ignore owner row))
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (icon (make-image :icon-name (file-icon-name (item-name item))))
         (name (make-label :str (item-name item)))
         (directory (make-label :str (or (item-detail item) "")))
         (count (make-label :str (format nil "~D" (item-count item)))))
    (setf (image-pixel-size icon) 14
          (label-xalign name) 0.0
          (gir:property name "ellipsize") 2
          (label-xalign directory) 0.0
          (gir:property directory "ellipsize") 1
          (widget-hexpand-p directory) t
          (widget-valign count) +align-center+
          (widget-margin-start box) 8
          (widget-margin-end box) 6
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box) (item-path item))
    (widget-add-css-class name "search-file")
    (widget-add-css-class directory "dim-label")
    (widget-add-css-class directory "caption")
    (widget-add-css-class count "group-count")
    (widget-add-css-class count "match-count")
    (box-append box icon)
    (box-append box name)
    (box-append box directory)
    (box-append box count)
    (add-item-buttons box page item)
    box))

(defmethod make-item-widget ((item match-item) page owner row)
  "A line with a match: the text, as far as it is shown, with what
matched set off, and a button to replace that match."
  (declare (ignore owner row))
  (let ((line (match-item-line item))
        (box (make-box :orientation +orientation-horizontal+
                       :spacing 4)))
    (multiple-value-bind (text ranges) (snippet (line-hit-text line)
                                                (line-hit-ranges line))
      (setf (widget-margin-start box) 32
            (widget-margin-end box) 6
            (widget-margin-top box) 0
            (widget-margin-bottom box) 0)
      (box-append box (make-markup-label
                       (line-markup text ranges)
                       (format nil "~D: ~A" (line-hit-number line)
                               (line-hit-text line))))
      (add-item-buttons box page item)
      box)))

(defun name-markup (hit start end)
  "Return the part of the name of HIT from START to END as markup, with
the letters that the query matched set off in the color of the matches."
  (let ((name (hit-name hit))
        (places (hit-places hit)))
    (with-output-to-string (out)
      (loop :for index :from start :below end
            :for char := (char name index)
            :for marked := (member index places)
            :do (when marked
                  (format out "<span foreground=\"~A\" weight=\"bold\">"
                          (theme-color :match)))
                (write-string (escape-markup (string char)) out)
                (when marked (write-string "</span>" out))))))

(defun name-split (hit)
  "Return where the last part of the name of HIT starts, and where the
name ends, without the slash that ends a directory."
  (let* ((name (string-right-trim "/" (hit-name hit)))
         (slash (position #\/ name :from-end t)))
    (values (if slash (1+ slash) 0) (length name))))

(defmethod make-item-widget ((item name-item) page owner row)
  "A name that matched: the icon of its kind, its name, in orange for a
file and in the color of folders for a folder, and the directory it is
in, dimmed, as a file with matches has them. The letters that matched are
set off in both."
  (declare (ignore page owner row))
  (let* ((hit (name-item-hit item))
         (box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (icon (make-icon (if (hit-directory-p hit)
                              "yogi-folder-symbolic"
                              (file-icon-name (item-name item)))))
         (name (make-label :str ""))
         (directory (make-label :str "")))
    (multiple-value-bind (start end) (name-split hit)
      (setf (gir:property name "label") (name-markup hit start end)
            (gir:property directory "label")
            (name-markup hit 0 (max 0 (1- start)))))
    (setf (image-pixel-size icon) 14
          (gir:property name "use-markup") t
          (gir:property directory "use-markup") t
          (label-xalign name) 0.0
          (gir:property name "ellipsize") 2
          (label-xalign directory) 0.0
          (gir:property directory "ellipsize") 1
          (widget-hexpand-p directory) t
          (widget-margin-start box) 8
          (widget-margin-end box) 6
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box) (hit-path hit))
    (widget-add-css-class name (if (hit-directory-p hit)
                                   "search-folder"
                                   "search-file"))
    (widget-add-css-class directory "dim-label")
    (widget-add-css-class directory "caption")
    (box-append box icon)
    (box-append box name)
    (box-append box directory)
    box))


;;; Opening

(defmethod select-match ((view pane-view) path line start end)
  (let* ((buffer (find-text-buffer path))
         (editor (and buffer (gethash buffer (pane-editors view))))
         (sbuf (and editor (sbuf-of editor))))
    (when (and sbuf editor)
      (if (sliced-editor-p sbuf)
          (let ((origin (line-offset buffer (1- line))))
            (select-offsets editor (+ origin end) (+ origin start)))
          (let ((from (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                               (1- line) start)))
                (to (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                             (1- line) end))))
            (gir:invoke (sbuf 'select-range) to from)))
        (gir:invoke (editor 'scroll-to-mark)
                    (gir:invoke (sbuf 'get-insert))
                    0.1d0 t 0.0d0 0.4d0))))

;;; The page

(defmethod after-make-page ((basket search-basket) page)
  (let ((frame (page-frame page)))
    (setf (search-basket-messenger basket)
          (lambda (text) (alert frame text)))
    (dolist (key '(:query :replace))
      (let ((entry (gethash key (page-fields page))))
        (when entry
          (connect-keys entry
                        (lambda (keyval state)
                          (run-key :search-panel keyval state frame))))))
    (connect-keys (page-list-box page)
                  (lambda (keyval state)
                    (run-key :search-panel-list keyval state frame)))))


;;; Commands

