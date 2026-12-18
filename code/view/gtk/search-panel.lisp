(defpackage :yogi/view/gtk/search-panel
  (:use :cl)
  (:import-from :gtk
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
                #:widget-tooltip-text)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:hit-path)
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
  (:import-from :yogi/view/gtk/basket-view
                #:add-item-buttons
                #:after-make-page
                #:focus-page
                #:find-page
                #:make-item-widget
                #:page-fields
                #:page-frame
                #:page-list-box
                #:perform-action
                #:reveal-group
                #:show-page)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-directory
                #:browser-view-editors
                #:focus-entries)
  (:import-from :yogi/view/gtk/buffer-view
                #:open-text-file
                #:sbuf-of)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:frame-rail
                #:say
                #:set-zone)
  (:import-from :yogi/view/gtk/icons
                #:file-icon-name)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:import-from :yogi/view/gtk/minibuffer
                #:ask-yes-or-no)
  (:import-from :yogi/view/gtk/search-view
                #:escape-markup
                #:hit-markup
                #:open-hit)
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

(in-package :yogi/view/gtk/search-panel)


;;; Code:

(define-keymap :search-panel
  "Keys in the lines of the Search view of the sidebar. The context is
the frame.")

(define-keymap :search-panel-list
  "Keys in the list of what the Search view found. The context is the
frame.")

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
  "A file with matches: the arrow, the icon of its kind, its name, the
directory it is in, dimmed, the number of matches and a button to replace
in it."
  (declare (ignore owner))
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (arrow (make-image
                 :icon-name (if (row-open-p row)
                                "yogi-chevron-down-symbolic"
                                "yogi-chevron-right-symbolic")))
         (icon (make-image :icon-name (file-icon-name (item-name item))))
         (name (make-label :str (item-name item)))
         (directory (make-label :str (or (item-detail item) "")))
         (count (make-label :str (format nil "~D" (item-count item)))))
    (setf (image-pixel-size icon) 14
          (image-pixel-size arrow) 12
          (label-xalign name) 0.0
          (label-xalign directory) 0.0
          (gir:property directory "ellipsize") 1
          (widget-hexpand-p directory) t
          (widget-margin-start box) 4
          (widget-margin-end box) 6
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box) (item-path item))
    (widget-add-css-class arrow "dim-label")
    (widget-add-css-class directory "dim-label")
    (widget-add-css-class directory "caption")
    (widget-add-css-class count "search-badge")
    (box-append box arrow)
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

(defmethod make-item-widget ((item name-item) page owner row)
  "A name that matched: the icon of its kind and its name, with what
matched in bold."
  (declare (ignore page owner row))
  (let* ((hit (name-item-hit item))
         (box (make-box :orientation +orientation-horizontal+
                        :spacing 6))
         (icon (make-image :icon-name (if (hit-directory-p hit)
                                          "yogi-folder-symbolic"
                                          (file-icon-name
                                           (item-name item))))))
    (setf (image-pixel-size icon) 14
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 3
          (widget-margin-bottom box) 3)
    (box-append box icon)
    (box-append box (make-markup-label (hit-markup hit) (hit-path hit)))
    box))


;;; Opening

(defun go-to-match (view path line start end)
  "Select the text from column START to column END of the LINE of the
file at PATH, where LINE counts from one, in the text that the pane VIEW
shows, and scroll it into sight."
  (let* ((buffer (find-text-buffer path))
         (editor (and buffer (gethash buffer (browser-view-editors view))))
         (sbuf (and editor (sbuf-of editor))))
    (when (and sbuf editor)
      (let ((from (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                           (1- line) start)))
            (to (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                         (1- line) end))))
        (gir:invoke (sbuf 'select-range) to from)
        (gir:invoke (editor 'scroll-to-mark)
                    (gir:invoke (sbuf 'get-insert))
                    0.1d0 t 0.0d0 0.4d0)))))

(defmethod perform-action ((kind (eql :match)) frame &rest arguments)
  (destructuring-bind (path line start end) arguments
    (let ((view (frame-active frame)))
      (when (open-text-file view path)
        (go-to-match view path line start end)))))

(defmethod perform-action ((kind (eql :name)) frame &rest arguments)
  (let ((view (frame-active frame))
        (hit (first arguments)))
    (unless (and (not (hit-directory-p hit))
                 (open-text-file view (hit-path hit)))
      (open-hit view hit))))


;;; The page

(defun search-of (frame)
  "Return the search basket of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "search"))

(defmethod after-make-page ((basket search-basket) page)
  (let ((frame (page-frame page)))
    (setf (search-basket-messenger basket)
          (lambda (text) (say frame text)))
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

(defun search-page (frame)
  "Show the Search view in the sidebar of FRAME, which is shown if it was
hidden, and return its page, or NIL when there is no sidebar."
  (show-page frame "search"))

(define-command :search-text (frame)
  "Show the Search view of the sidebar, to look for text in the files of
the project, and give the focus to the line to type in."
  (if (search-page frame)
      (focus-page frame "search")
      (say frame "There is no sidebar")))

(define-command :search-text-here (frame)
  "Search for text in the files of the directory of the active pane, and
not in those of the whole project."
  (let ((page (search-page frame)))
    (cond ((null page) (say frame "There is no sidebar"))
          (t
           (basket-act (search-of frame) :scope-here)
           (reveal-group page :details t)
           (focus-page frame "search")))))

(define-command :search-panel-results (frame)
  "Go from the line to type in to the list of what was found."
  (let* ((page (find-page frame "search"))
         (row (and page
                   (list-box-get-row-at-index (page-list-box page) 0))))
    (if row
        (widget-grab-focus row)
        :pass)))

(define-command :search-panel-leave (frame)
  "Leave the Search view, and give the focus back to the active pane."
  (set-zone frame :pane)
  (focus-entries (frame-active frame)))

(define-command :search-panel-line (frame)
  "Go back from the list of what was found to the line to type in."
  (if (find-page frame "search")
      (focus-page frame "search")
      :pass))

(define-command :search-replace-all (frame)
  "Ask whether to put the replacement in place of every match that was
found, and do it when the answer is yes."
  (let* ((basket (search-of frame))
         (files (and basket (reverse (search-files-found basket)))))
    (if (null files)
        (say frame "Nothing found to replace")
        (ask-yes-or-no
         (frame-active frame)
         (format nil "Replace ~:D match~:P in ~:D file~:P?"
                 (search-basket-matches basket)
                 (search-basket-file-count basket))
         (lambda () (search-replace basket files))))))

(bind-key :search-panel "Down" :search-panel-results)
(bind-key :search-panel "C-n" :search-panel-results)
(bind-key :search-panel "Escape" :search-panel-leave)
(bind-key :search-panel "C-g" :search-panel-leave)
(bind-key :search-panel-list "C-s" :search-panel-line)
(bind-key :search-panel-list "Escape" :search-panel-leave)
(bind-key :search-panel-list "C-g" :search-panel-leave)
(bind-key :frame "M-s g" :search-text)
(bind-key :frame "M-s d" :search-text-here)
