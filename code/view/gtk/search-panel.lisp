(defpackage :yogi/view/gtk/search-panel
  (:use :cl)
  (:import-from :gtk
                #:+align-start+
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:editable-text
                #:image-pixel-size
                #:label-text
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-index
                #:make-box
                #:make-button
                #:make-entry
                #:make-image
                #:make-label
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:stack-visible-child-name
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-vexpand-p
                #:widget-visible-p)
  (:import-from :yogi/core/dired
                #:browser-location)
  (:import-from :yogi/core/buffer
                #:find-text-buffer
                #:read-text-file
                #:text-buffer-modified-p)
  (:import-from :yogi/core/regex
                #:file-hit-count
                #:file-hit-lines
                #:file-hit-name
                #:file-hit-path
                #:line-hit-number
                #:line-hit-ranges
                #:line-hit-text
                #:make-matcher
                #:parse-globs
                #:replace-in-file
                #:search-content)
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:start-job)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap
                #:run-key)
  (:import-from :yogi/core/files
                #:resolve-path)
  (:import-from :yogi/core/basket
                #:directory-p)
  (:import-from :yogi/core/regex
                #:regex-error)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:hit-score
                #:merge-hits
                #:search-files)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-browser
                #:browser-view-editors
                #:focus-entries)
  (:import-from :yogi/view/gtk/buffer-view
                #:emit
                #:open-text-file
                #:source-buffer)
  (:import-from :yogi/view/gtk/frame
                #:frame-active
                #:frame-focusers
                #:frame-lists
                #:frame-shelf
                #:frame-toggle
                #:say
                #:set-zone)
  (:import-from :yogi/view/gtk/icons
                #:file-icon-name)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:import-from :yogi/view/gtk/minibuffer
                #:ask-yes-or-no)
  (:import-from :yogi/view/gtk/project-view
                #:*project-root*)
  (:import-from :yogi/view/gtk/search-view
                #:escape-markup
                #:hit-markup
                #:open-hit)
  (:export #:make-search-panel
           #:snippet)
  (:documentation "The Search view of the sidebar, as the Search view of
VS Code has it: a line to type what to look for, with buttons for the
case, whole words and regular expressions, a line for what to put in
its place, and under them what was found, grouped by file, each file
with the number of matches in it and under it the lines, with what
matched marked. A click on a line opens the file at the match, and one
on a file shuts or opens its lines.

The search is of the text in the files of the project, or of the
directory the pane is in when there is no project, and it can be
narrowed to a directory in the details, and to files by globs for what to
include and what to leave out. The Names button changes it to a search
for the names of files, as the fuzzy search of M-s f does, and Folders
then leaves the files out.

The search goes on in the background, and what it finds is added as it
comes. Typing starts it again after a pause."))

(in-package :yogi/view/gtk/search-panel)


;;; Code:

(define-setting :search-match-case nil
  :type 'boolean
  :documentation "True when the search of the text in files tells capital
letters from small ones.")

(define-setting :search-whole-word nil
  :type 'boolean
  :documentation "True when the search of the text in files finds only
whole words.")

(define-setting :search-regex nil
  :type 'boolean
  :documentation "True when the text to look for in files is a regular
expression.")

(define-keymap :search-panel
  "Keys in the lines of the Search view of the sidebar. The context is
the frame.")

(define-keymap :search-panel-list
  "Keys in the list of what the Search view found. The context is the
frame.")

(defparameter *search-delay* 300
  "The milliseconds to wait after a key before the search starts, so that
what is typed fast is searched once.")

(defparameter *row-limit* 3000
  "The most rows the list of what was found holds, so that a search that
finds very much does not slow the window.")

(defparameter *match-limit* 10000
  "The most matches a search of text looks for.")

(defparameter *highlight*
  "background=\"#613214\""
  "The Pango attributes of the part of a line that matched.")

(defstruct (panel (:copier nil))
  "The Search view of the sidebar of one frame, with its widgets and what
it found."
  (frame nil :read-only t)
  (page nil)
  (query nil)
  (replacement nil)
  (replace-row nil)
  (include nil)
  (exclude nil)
  (scope nil)
  (details nil)
  (status nil)
  (list-box nil)
  (folders nil)
  (names-p nil)
  (folders-only-p nil)
  (rows (make-array 0 :adjustable t :fill-pointer t))
  (files '())
  (matches 0)
  (file-count 0)
  (truncated-p nil)
  (limited-p nil)
  (problem nil)
  (hits '())
  (replace-buttons '())
  (job nil)
  (token 0)
  (names-scheduled-p nil))

(defstruct (row (:copier nil))
  "What a row of the list stands for. KIND is :FILE, :MATCH or :NAME,
DATA the file hit, the line hit with its file hit, or the name hit,
and CHILDREN, for a file, the widgets of its lines. COLLAPSED-P tells
whether those are hidden, and ARROW is the image at the start of the
row of a file."
  (kind :file)
  (data nil)
  (file nil)
  (children '())
  (collapsed-p nil)
  (arrow nil))

(defvar *panels* (make-hash-table :test #'eq :weakness :key)
  "The Search view of each frame.")


;;; Looking

(defun frame-panel (frame)
  "Return the Search view of FRAME, or NIL when it has none."
  (gethash frame *panels*))

(defun default-root (frame)
  "Return the directory a search is of when none is given: the root of
the project, or the directory of the active pane."
  (or *project-root*
      (browser-location (browser-view-browser (frame-active frame)))))

(defun scope-root (panel)
  "Return the directory that PANEL searches: the one typed in the details,
which a relative name is taken from the default, or the default."
  (let ((default (default-root (panel-frame panel)))
        (text (string-trim " " (editable-text (panel-scope panel)))))
    (if (zerop (length text))
        default
        (resolve-path text default))))

(defun panel-matcher (panel)
  "Return the matcher for what is typed in PANEL, as its buttons say, or
NIL when nothing is typed. Signal REGEX-ERROR when a regular expression
is wrong."
  (make-matcher (editable-text (panel-query panel))
                :case-sensitive (setting :search-match-case)
                :whole-word (setting :search-whole-word)
                :regex (setting :search-regex)))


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

(defun make-replace-button (panel tooltip function)
  "Return a small flat button for putting the replacement in place, which
calls FUNCTION when it is pressed, and is shown only while the line for
the replacement is. It is noted in PANEL."
  (let ((button (make-button :icon-name "yogi-replace-symbolic")))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "search-action")
    (setf (widget-tooltip-text button) tooltip
          (widget-visible-p button) (widget-visible-p
                                     (panel-replace-row panel)))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    (push button (panel-replace-buttons panel))
    button))

(defun file-directory-text (name)
  "Return the directory part of the path NAME, as the dimmed text after
a file name, or an empty text."
  (let ((slash (position #\/ name :from-end t)))
    (if slash (subseq name 0 slash) "")))

(defun file-base-name (name)
  "Return the last part of the path NAME."
  (let ((slash (position #\/ name :from-end t)))
    (if slash (subseq name (1+ slash)) name)))

(defun make-file-widget (panel hit arrow)
  "Return what the row of the file HIT holds: ARROW, the icon of its
kind, its name, the directory it is in, dimmed, the number of matches
and a button to replace in it."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 4))
         (icon (make-image :icon-name (file-icon-name
                                       (file-base-name (file-hit-name hit)))))
         (name (make-label :str (file-base-name (file-hit-name hit))))
         (directory (make-label :str (file-directory-text
                                      (file-hit-name hit))))
         (count (make-label :str (format nil "~D" (file-hit-count hit)))))
    (setf (image-pixel-size icon) 14
          (label-xalign name) 0.0
          (label-xalign directory) 0.0
          (gir:property directory "ellipsize") 1
          (widget-hexpand-p directory) t
          (widget-margin-start box) 4
          (widget-margin-end box) 6
          (widget-margin-top box) 1
          (widget-margin-bottom box) 1
          (widget-tooltip-text box) (file-hit-path hit))
    (widget-add-css-class directory "dim-label")
    (widget-add-css-class directory "caption")
    (widget-add-css-class count "search-badge")
    (box-append box arrow)
    (box-append box icon)
    (box-append box name)
    (box-append box directory)
    (box-append box count)
    (box-append box (make-replace-button
                     panel "Replace in this file"
                     (lambda () (replace-in panel (list hit)))))
    box))

(defun make-match-widget (panel hit line)
  "Return what the row of the LINE of the file HIT holds: the text, as
far as it is shown, with what matched set off, and a button to replace
that match."
  (multiple-value-bind (text ranges) (snippet (line-hit-text line)
                                              (line-hit-ranges line))
    (let ((box (make-box :orientation +orientation-horizontal+
                         :spacing 4)))
      (setf (widget-margin-start box) 32
            (widget-margin-end box) 6
            (widget-margin-top box) 0
            (widget-margin-bottom box) 0)
      (box-append box (make-markup-label
                       (line-markup text ranges)
                       (format nil "~D: ~A" (line-hit-number line)
                               (line-hit-text line))))
      (box-append box (make-replace-button
                       panel "Replace this match"
                       (lambda ()
                         (replace-in panel (list hit)
                                     (cons (line-hit-number line)
                                           (car (first
                                                 (line-hit-ranges
                                                  line))))))))
      box)))

(defun add-row (panel widget data)
  "Append WIDGET, which stands for DATA, a ROW, to the list of PANEL."
  (list-box-append (panel-list-box panel) widget)
  (vector-push-extend data (panel-rows panel)))

(defun add-file-hit (panel hit)
  "Add the file HIT, with its lines, to the list of PANEL, unless the
list is full, in which case the matches are only counted."
  (incf (panel-file-count panel))
  (incf (panel-matches panel) (file-hit-count hit))
  (push hit (panel-files panel))
  (if (> (+ (length (panel-rows panel)) 1 (length (file-hit-lines hit)))
         *row-limit*)
      (setf (panel-limited-p panel) t)
      (let* ((arrow (make-image :icon-name "yogi-chevron-down-symbolic"))
             (head (make-row :kind :file :data hit :arrow arrow)))
        (setf (image-pixel-size arrow) 12)
        (widget-add-css-class arrow "dim-label")
        (add-row panel (make-file-widget panel hit arrow) head)
        (dolist (line (file-hit-lines hit))
          (let ((widget (make-match-widget panel hit line)))
            (push widget (row-children head))
            (add-row panel widget
                     (make-row :kind :match :data line :file hit))))
        (setf (row-children head) (nreverse (row-children head))))))

(defun toggle-file-row (row)
  "Shut the lines of the file that ROW is the row of if they are shown,
and show them if they are shut."
  (let ((collapsed (not (row-collapsed-p row))))
    (setf (row-collapsed-p row) collapsed
          (gir:property (row-arrow row) "icon-name")
          (if collapsed
              "yogi-chevron-right-symbolic"
              "yogi-chevron-down-symbolic"))
    (dolist (child (row-children row))
      (setf (widget-visible-p (list-row-of child)) (not collapsed)))))

(defun list-row-of (widget)
  "Return the row of the list box that holds WIDGET, a child of it."
  (gir:invoke (widget 'get-parent)))


;;; Status

(defun update-status (panel &optional busy)
  "Say in PANEL what the search found, and that it goes on when BUSY."
  (setf (label-text (panel-status panel))
        (cond
          ((panel-problem panel) (panel-problem panel))
          ((zerop (length (editable-text (panel-query panel)))) "")
          ((panel-names-p panel)
           (format nil "~:D found~:[~;, searching...~]"
                   (length (panel-hits panel)) busy))
          ((zerop (panel-matches panel))
           (if busy "Searching..." "No results found"))
          (t
           (format nil "~:D result~:P in ~:D file~:P~:[~;, searching...~]~
                        ~:[~; (only the first ones are counted)~]~
                        ~:[~; (the list is cut short)~]"
                   (panel-matches panel) (panel-file-count panel)
                   busy (panel-truncated-p panel)
                   (panel-limited-p panel))))))


;;; Searching

(defun clear-results (panel)
  "Drop what PANEL showed."
  (list-box-remove-all (panel-list-box panel))
  (setf (fill-pointer (panel-rows panel)) 0
        (panel-files panel) '()
        (panel-hits panel) '()
        (panel-matches panel) 0
        (panel-file-count panel) 0
        (panel-truncated-p panel) nil
        (panel-limited-p panel) nil
        (panel-problem panel) nil
        (panel-replace-buttons panel) '()))

(defun cancel-search (panel)
  "Stop the search that PANEL is doing, if there is one."
  (when (panel-job panel)
    (job-cancel (panel-job panel))
    (setf (panel-job panel) nil)))

(defun search-text (panel root)
  "Start the search of the text typed in PANEL in the files under ROOT."
  (let ((matcher (handler-case (panel-matcher panel)
                   (regex-error (condition)
                     (setf (panel-problem panel)
                           (format nil "~A" condition))
                     nil)))
        (include (parse-globs (editable-text (panel-include panel))))
        (exclude (parse-globs (editable-text (panel-exclude panel)))))
    (cond
      ((null matcher) (update-status panel))
      (t
       (setf (panel-job panel)
             (start-job
              (lambda (job)
                (multiple-value-list
                 (search-content
                  root matcher
                  :include include
                  :exclude exclude
                  :max-matches *match-limit*
                  :cancelled-p (lambda () (job-cancelled-p job))
                  :on-batch (lambda (batch) (job-post job batch)))))
              :name "search text"
              :on-result (lambda (batch)
                           (dolist (hit batch)
                             (add-file-hit panel hit))
                           (update-status panel t))
              :on-done (lambda (values)
                         (setf (panel-job panel) nil
                               (panel-truncated-p panel) (second values))
                         (update-status panel))
              :on-error (lambda (condition)
                          (setf (panel-job panel) nil
                                (panel-problem panel)
                                (princ-to-string condition))
                          (update-status panel))))
       (update-status panel t)))))

(defun make-name-widget (hit)
  "Return what the row of the name HIT holds: the icon of its kind and
its name, with what matched in bold."
  (let ((box (make-box :orientation +orientation-horizontal+
                       :spacing 6))
        (icon (make-image :icon-name (if (hit-directory-p hit)
                                         "yogi-folder-symbolic"
                                         (file-icon-name
                                          (file-base-name (hit-name hit)))))))
    (setf (image-pixel-size icon) 14
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 3
          (widget-margin-bottom box) 3)
    (box-append box icon)
    (box-append box (make-markup-label (hit-markup hit) (hit-path hit)))
    box))

(defun show-name-hits (panel)
  "Make the list of PANEL again from the names it found, the best first,
unless that was done a moment ago."
  (unless (panel-names-scheduled-p panel)
    (setf (panel-names-scheduled-p panel) t)
    (glib:timeout-add
     100
     (lambda ()
       (setf (panel-names-scheduled-p panel) nil)
       (list-box-remove-all (panel-list-box panel))
       (setf (fill-pointer (panel-rows panel)) 0)
       (dolist (hit (panel-hits panel))
         (add-row panel (make-name-widget hit)
                  (make-row :kind :name :data hit)))
       nil))))

(defun search-names (panel root)
  "Start the search of the names of files, or of folders only, under
ROOT, for what is typed in PANEL."
  (let ((query (editable-text (panel-query panel)))
        (folders-only (panel-folders-only-p panel)))
    (setf (panel-job panel)
          (start-job
           (lambda (job)
             (search-files root query
                           :cancelled-p (lambda () (job-cancelled-p job))
                           :on-batch (lambda (hits) (job-post job hits))))
           :name "search names"
           :on-result (lambda (hits)
                        (setf (panel-hits panel)
                              (merge-hits
                               (panel-hits panel)
                               (if folders-only
                                   (remove-if-not #'hit-directory-p hits)
                                   hits)
                               500))
                        (show-name-hits panel)
                        (update-status panel t))
           :on-done (lambda (looked)
                      (declare (ignore looked))
                      (setf (panel-job panel) nil)
                      (update-status panel))
           :on-error (lambda (condition)
                       (setf (panel-job panel) nil
                             (panel-problem panel)
                             (princ-to-string condition))
                       (update-status panel))))
    (update-status panel t)))

(defun run-search (panel)
  "Search again, for what PANEL has typed and its buttons say, and show
what is found as it comes."
  (cancel-search panel)
  (clear-results panel)
  (let ((root (scope-root panel)))
    (cond ((zerop (length (editable-text (panel-query panel))))
           (update-status panel))
          ((not (directory-p root))
           (setf (panel-problem panel)
                 (format nil "~A is not a directory" root))
           (update-status panel))
          ((panel-names-p panel) (search-names panel root))
          (t (search-text panel root)))))

(defun schedule-search (panel)
  "Search again after a pause, unless another key comes before it ends."
  (let ((token (incf (panel-token panel))))
    (glib:timeout-add *search-delay*
                      (lambda ()
                        (when (= token (panel-token panel))
                          (run-search panel))
                        nil))))


;;; Opening

(defun go-to-match (view path line start end)
  "Select the text from column START to column END of the LINE of the
file at PATH, where LINE counts from one, in the text that the pane VIEW
shows, and scroll it into sight."
  (let* ((buffer (find-text-buffer path))
         (sbuf (and buffer (source-buffer buffer)))
         (editor (and buffer (gethash buffer (browser-view-editors view)))))
    (when (and sbuf editor)
      (let ((from (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                           (1- line) start)))
            (to (nth-value 1 (gir:invoke (sbuf 'get-iter-at-line-offset)
                                         (1- line) end))))
        (gir:invoke (sbuf 'select-range) to from)
        (gir:invoke (editor 'scroll-to-mark)
                    (gir:invoke (sbuf 'get-insert))
                    0.1d0 t 0.0d0 0.4d0)))))

(defun keep-search-shown (panel)
  "Show the Search view in the sidebar again, which the rail leaves when
a pane shows a text, so that what was found stays in sight."
  (let ((sidebar (frame-shelf (panel-frame panel))))
    (when sidebar
      (setf (stack-visible-child-name sidebar) "search"))))

(defun open-match (panel hit line)
  "Open the file of HIT in the active pane, at the first match of LINE,
and keep the Search view shown."
  (let ((view (frame-active (panel-frame panel))))
    (when (open-text-file view (file-hit-path hit))
      (let ((range (first (line-hit-ranges line))))
        (go-to-match view (file-hit-path hit) (line-hit-number line)
                     (car range) (cdr range)))
      (keep-search-shown panel))))

(defun open-name (panel hit)
  "Open the name HIT in the active pane: a folder is gone into, and a
file is edited when it is text and else opened with its program."
  (let ((view (frame-active (panel-frame panel))))
    (unless (and (not (hit-directory-p hit))
                 (open-text-file view (hit-path hit)))
      (open-hit view hit))
    (keep-search-shown panel)))

(defun activate-row (panel row)
  "Do what a press on ROW of the list of PANEL means."
  (ecase (row-kind row)
    (:file (toggle-file-row row))
    (:match (open-match panel (row-file row) (row-data row)))
    (:name (open-name panel (row-data row)))))


;;; Replacing

(defun reload-text (path)
  "Make the open buffer of the file at PATH, if there is one, hold what
the file holds now, with the cursor where it was, as far as the new text
goes."
  (let* ((buffer (find-text-buffer path))
         (sbuf (and buffer (source-buffer buffer))))
    (when sbuf
      (let ((offset (gir:property sbuf "cursor-position")))
        (setf (gir:property sbuf "text") (read-text-file path))
        (gir:invoke (sbuf 'set-modified) nil)
        (gir:invoke (sbuf 'place-cursor)
                    (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset)
                                             (min offset
                                                  (gir:invoke
                                                   (sbuf
                                                    'get-char-count))))))))))

(defun modified-path-p (path)
  "True when the file at PATH is open in a buffer with changes that are
not saved, which a replacement leaves alone."
  (let ((buffer (find-text-buffer path)))
    (and buffer (text-buffer-modified-p buffer))))

(defun replace-in (panel hits &optional only)
  "Put what is typed for the replacement in place of the matches in the
files of the list HITS, or, when ONLY is (LINE . COLUMN), of that match.
The work is done in the background, the open buffers of the files take
the new text, and the search is made again. Files with unsaved changes
in a buffer are left alone, and said."
  (let* ((matcher (handler-case (panel-matcher panel)
                    (regex-error () nil)))
         (replacement (editable-text (panel-replacement panel)))
         (skipped (remove-if-not #'modified-path-p
                                 (mapcar #'file-hit-path hits)))
         (paths (set-difference (mapcar #'file-hit-path hits) skipped
                                :test #'string=)))
    (when matcher
      (start-job
       (lambda (job)
         (declare (ignore job))
         (let ((count 0)
               (changed '()))
           (dolist (path paths)
             (let ((done (handler-case
                             (replace-in-file path matcher replacement
                                              :only only)
                           (error () 0))))
               (when (plusp done)
                 (incf count done)
                 (push path changed))))
           (cons count changed)))
       :name "replace"
       :on-done (lambda (result)
                  (mapc #'reload-text (cdr result))
                  (say (panel-frame panel)
                       (format nil "Replaced ~:D match~:P in ~:D file~:P~
                                    ~:[~;, left ~:D with unsaved changes~]"
                               (car result) (length (cdr result))
                               skipped (length skipped)))
                  (run-search panel))))))

(defun replace-all (panel)
  "Ask whether to put the replacement in place of every match that was
found, and do it when the answer is yes."
  (let ((files (reverse (panel-files panel))))
    (if (null files)
        (say (panel-frame panel) "Nothing found to replace")
        (ask-yes-or-no
         (frame-active (panel-frame panel))
         (format nil "Replace ~:D match~:P in ~:D file~:P?"
                 (panel-matches panel) (panel-file-count panel))
         (lambda () (replace-in panel files))))))


;;; The page

(defun make-toggle (text tooltip active function)
  "Return a flat toggle button labeled TEXT, with TOOLTIP, that is on
when ACTIVE is true, and calls FUNCTION with whether it is on whenever
it changes. It is outlined while it is on, as in VS Code."
  (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
         (button (gir:invoke (gtk "ToggleButton" 'new-with-label) text)))
    (gir:invoke (button 'set-active) (and active t))
    (gir:invoke (button 'add-css-class) "flat")
    (gir:invoke (button 'add-css-class) "search-toggle")
    (gir:invoke (button 'set-tooltip-text) tooltip)
    (connect button "toggled"
             (lambda (button)
               (funcall function (and (gir:invoke (button 'get-active))
                                      t))))
    button))

(defun widget-of (object)
  "Return OBJECT, a widget made through the introspection, as a widget
that BOX-APPEND takes."
  (gobj:coerce object 'gtk:widget))

(defun make-line (placeholder)
  "Return an entry to type in, with PLACEHOLDER shown while it is empty."
  (let ((entry (make-entry)))
    (setf (widget-hexpand-p entry) t
          (gir:property entry "placeholder-text") placeholder)
    (widget-add-css-class entry "search-bare")
    entry))

(defun make-field (entry &rest widgets)
  "Return a box that looks like one input, as in VS Code: the entry,
with no border of its own, and WIDGETS, buttons, inside the border of the
box, which turns blue while the entry has the focus."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 0)))
    (widget-add-css-class box "search-field")
    (setf (widget-hexpand-p box) t)
    (box-append box entry)
    (dolist (widget widgets)
      (box-append box widget))
    box))

(defun make-caption (text)
  "Return a small, dimmed label that says TEXT, for above an input."
  (let ((label (make-label :str text)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 8
          (widget-margin-top label) 4)
    (widget-add-css-class label "dim-label")
    (widget-add-css-class label "caption")
    label))

(defun make-icon-button (icon tooltip function)
  "Return a small flat button with ICON and TOOLTIP that calls FUNCTION."
  (let ((button (make-button :icon-name icon)))
    (widget-add-css-class button "flat")
    (widget-add-css-class button "search-action-bar")
    (setf (widget-tooltip-text button) tooltip)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (funcall function)))
    button))

(defun make-details (panel)
  "Return the details of PANEL: the lines for the globs of the files to
include and to leave out, and for the directory to search in, with
buttons for the project and for the directory of the pane. The lines
are noted in PANEL."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 2))
        (scope-row (make-box :orientation +orientation-horizontal+
                             :spacing 2)))
    (setf (panel-include panel) (make-line "e.g. *.lisp, code/**")
          (panel-exclude panel) (make-line "e.g. docs, *.md")
          (panel-scope panel) (make-line "the project"))
    (dolist (entry (list (panel-include panel) (panel-exclude panel)
                         (panel-scope panel)))
      (connect entry "changed"
               (lambda (entry)
                 (declare (ignore entry))
                 (schedule-search panel))))
    (let ((project (make-icon-button
                    "yogi-lambda-symbolic" "Search the whole project"
                    (lambda ()
                      (setf (editable-text (panel-scope panel)) ""))))
          (here (make-icon-button
                 "yogi-folder-symbolic"
                 "Search the directory the pane is in"
                 (lambda ()
                   (setf (editable-text (panel-scope panel))
                         (browser-location
                          (browser-view-browser
                           (frame-active (panel-frame panel)))))))))
      (setf (widget-margin-start scope-row) 8
            (widget-margin-end scope-row) 8)
      (box-append scope-row (make-field (panel-scope panel)))
      (box-append scope-row project)
      (box-append scope-row here))
    (flet ((field-row (entry)
             (let ((row (make-field entry)))
               (setf (widget-margin-start row) 8
                     (widget-margin-end row) 8)
               row)))
      (box-append box (make-caption "files to include"))
      (box-append box (field-row (panel-include panel)))
      (box-append box (make-caption "files to exclude"))
      (box-append box (field-row (panel-exclude panel)))
      (box-append box (make-caption "search in")))
    (box-append box scope-row)
    box))

(defun make-case-toggles (panel)
  "Return the three buttons for the case, for whole words and for regular
expressions, as a list, to go at the end of the line to type in."
  (flet ((toggle (text tooltip name)
           (widget-of
            (make-toggle text tooltip (setting name)
                         (lambda (on)
                           (unless (eq (and on t) (and (setting name) t))
                             (setf (setting name) on)
                             (unless (panel-names-p panel)
                               (schedule-search panel))))))))
    (list (toggle "Aa" "Match case" :search-match-case)
          (toggle "ab" "Match whole word" :search-whole-word)
          (toggle ".*" "Use regular expression" :search-regex))))

(defun make-input-block (panel)
  "Return the two inputs of PANEL as VS Code has them, one under the
other: the line to type what to look for in, with the buttons for the
case, whole words and regular expressions inside it, and the line for the
replacement, with the button that replaces everything. The replacement
starts hidden. The row is noted in PANEL."
  (let ((inputs (make-box :orientation +orientation-vertical+ :spacing 4))
        (all (make-icon-button "yogi-replace-symbolic" "Replace all"
                               (lambda () (replace-all panel)))))
    (setf (panel-query panel) (make-line "Search")
          (panel-replacement panel) (make-line "Replace"))
    (connect (panel-query panel) "changed"
             (lambda (entry)
               (declare (ignore entry))
               (schedule-search panel)))
    (connect (panel-query panel) "activate"
             (lambda (entry)
               (declare (ignore entry))
               (run-search panel)))
    (let ((replace-field (make-field (panel-replacement panel) all)))
      (setf (panel-replace-row panel) replace-field
            (widget-visible-p replace-field) nil)
      (box-append inputs (apply #'make-field (panel-query panel)
                               (make-case-toggles panel)))
      (box-append inputs replace-field))
    (setf (widget-hexpand-p inputs) t)
    inputs))

(defun make-query-row (panel)
  "Return the row of PANEL with the two inputs, and, at their start, the
button that shows the line for the replacement, which reaches over both
as it does in VS Code."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 2))
        (arrow (make-button :icon-name "yogi-chevron-right-symbolic")))
    (setf (widget-margin-start row) 4
          (widget-margin-end row) 8
          (widget-margin-top row) 4
          (widget-tooltip-text arrow) "Toggle replace")
    (widget-add-css-class arrow "flat")
    (widget-add-css-class arrow "search-arrow")
    (connect arrow "clicked"
             (lambda (button)
               (declare (ignore button))
               (let ((open (not (widget-visible-p
                                 (panel-replace-row panel)))))
                 (setf (widget-visible-p (panel-replace-row panel)) open
                       (gir:property arrow "icon-name")
                       (if open
                           "yogi-chevron-down-symbolic"
                           "yogi-chevron-right-symbolic"))
                 (dolist (button (panel-replace-buttons panel))
                   (setf (widget-visible-p button) open)))))
    (box-append row arrow)
    (box-append row (make-input-block panel))
    row))

(defun make-mode-row (panel)
  "Return the row of PANEL with the buttons for the search of names, for
folders only, and, at its end, for the details."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 2))
        (spacer (make-box :orientation +orientation-horizontal+
                          :spacing 0))
        (folders nil))
    (setf (widget-hexpand-p spacer) t
          (widget-margin-start row) 8
          (widget-margin-end row) 8
          (widget-margin-top row) 4
          folders (make-toggle "Folders"
                               "Only folders, when searching names"
                               nil
                               (lambda (on)
                                 (setf (panel-folders-only-p panel) on)
                                 (when (panel-names-p panel)
                                   (schedule-search panel)))))
    (gir:invoke (folders 'set-sensitive) nil)
    (setf (panel-folders panel) folders)
    (box-append row (widget-of
                     (make-toggle "Names"
                                  "Search the names of files, not the text"
                                  nil
                                  (lambda (on)
                                    (setf (panel-names-p panel) on)
                                    (gir:invoke (folders 'set-sensitive) on)
                                    (schedule-search panel)))))
    (box-append row (widget-of folders))
    (box-append row spacer)
    (box-append row (widget-of
                     (make-toggle "..."
                                  "Toggle search details"
                                  nil
                                  (lambda (on)
                                    (setf (widget-visible-p
                                           (panel-details panel))
                                          on)))))
    row))

(defun collapse-all (panel)
  "Shut the lines of every file in the list of PANEL."
  (loop :for row :across (panel-rows panel)
        :when (and (eq (row-kind row) :file) (not (row-collapsed-p row)))
          :do (toggle-file-row row)))

(defun clear-search (panel)
  "Empty the lines of PANEL and what it found."
  (setf (editable-text (panel-query panel)) ""
        (editable-text (panel-replacement panel)) "")
  (run-search panel))

(defun make-title-row (panel)
  "Return the title of the view, SEARCH, as VS Code has it, with the
buttons to shut every file and to clear the search at its end."
  (let ((row (make-box :orientation +orientation-horizontal+ :spacing 0))
        (title (make-label :str "SEARCH")))
    (setf (label-xalign title) 0.0
          (widget-hexpand-p title) t
          (widget-margin-start row) 12
          (widget-margin-end row) 4
          (widget-margin-top row) 4)
    (widget-add-css-class title "caption-heading")
    (box-append row title)
    (box-append row (make-icon-button "yogi-collapse-symbolic"
                                      "Collapse all"
                                      (lambda () (collapse-all panel))))
    (box-append row (make-icon-button "yogi-clear-symbolic"
                                      "Clear search results"
                                      (lambda () (clear-search panel))))
    row))

(defun focus-query (panel)
  "Give the focus to the line of PANEL to type what to look for in."
  (set-zone (panel-frame panel) :shelf)
  (widget-grab-focus (panel-query panel)))

(defun make-search-panel (frame)
  "Return the page of the Search view of the sidebar of FRAME, and note
it, so that the commands can reach it."
  (let* ((panel (make-panel :frame frame))
         (page (make-box :orientation +orientation-vertical+ :spacing 0))
         (status (make-label :str ""))
         (list-box (make-list-box))
         (scroller (make-scrolled-window)))
    (setf (panel-page panel) page
          (panel-status panel) status
          (panel-list-box panel) list-box
          (gethash frame *panels*) panel)
    (let ((title (make-title-row panel))
          (query-row (make-query-row panel))
          (mode-row (make-mode-row panel))
          (details (make-details panel)))
      (setf (panel-details panel) details
            (widget-visible-p details) nil)
      (setf (widget-hexpand-p scroller) t
            (widget-vexpand-p scroller) t
            (scrolled-window-child scroller) list-box
            (label-xalign status) 0.0
            (widget-margin-start status) 12
            (widget-margin-top status) 6
            (widget-margin-bottom status) 4
            (widget-margin-end status) 8
            (gir:property status "ellipsize") 3)
      (widget-add-css-class list-box "navigation-sidebar")
      (widget-add-css-class list-box "search-results")
      (widget-add-css-class status "dim-label")
      (widget-add-css-class status "caption")
      (dolist (widget (list title query-row mode-row details status
                            scroller))
        (box-append page widget)))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let ((index (list-box-row-index row))
                     (rows (panel-rows panel)))
                 (when (< -1 index (length rows))
                   (activate-row panel (aref rows index))))))
    (connect-keys (panel-query panel)
                  (lambda (keyval state)
                    (run-key :search-panel keyval state frame)))
    (connect-keys (panel-replacement panel)
                  (lambda (keyval state)
                    (run-key :search-panel keyval state frame)))
    (connect-keys list-box
                  (lambda (keyval state)
                    (run-key :search-panel-list keyval state frame)))
    (push (cons "search" list-box) (frame-lists frame))
    (push (cons "search" (lambda () (focus-query panel) t))
          (frame-focusers frame))
    page))


;;; Commands

(defun show-panel (frame)
  "Show the Search view in the sidebar of FRAME, which is shown if it was
hidden, and return it, or NIL when there is no sidebar."
  (let ((sidebar (frame-shelf frame))
        (panel (frame-panel frame)))
    (when (and sidebar panel)
      (setf (stack-visible-child-name sidebar) "search")
      (unless (widget-visible-p sidebar)
        (funcall (frame-toggle frame)))
      panel)))

(define-command :search-text (frame)
  "Show the Search view of the sidebar, to look for text in the files of
the project, and give the focus to the line to type in."
  (let ((panel (show-panel frame)))
    (if panel
        (focus-query panel)
        (say frame "There is no sidebar"))))

(define-command :search-text-here (frame)
  "Search for text in the files of the directory of the active pane, and
not in those of the whole project."
  (let ((panel (show-panel frame)))
    (cond ((null panel) (say frame "There is no sidebar"))
          (t
           (setf (editable-text (panel-scope panel))
                 (browser-location (browser-view-browser
                                    (frame-active frame))))
           (setf (widget-visible-p (panel-details panel)) t)
           (focus-query panel)))))

(define-command :search-panel-results (frame)
  "Go from the line to type in to the list of what was found."
  (let* ((panel (frame-panel frame))
         (row (and panel
                   (list-box-get-row-at-index (panel-list-box panel) 0))))
    (if row
        (widget-grab-focus row)
        :pass)))

(define-command :search-panel-leave (frame)
  "Leave the Search view, and give the focus back to the active pane."
  (set-zone frame :pane)
  (focus-entries (frame-active frame)))

(define-command :search-panel-line (frame)
  "Go back from the list of what was found to the line to type in."
  (let ((panel (frame-panel frame)))
    (if panel
        (focus-query panel)
        :pass)))

(bind-key :search-panel "Down" :search-panel-results)
(bind-key :search-panel "C-n" :search-panel-results)
(bind-key :search-panel "Escape" :search-panel-leave)
(bind-key :search-panel "C-g" :search-panel-leave)
(bind-key :search-panel-list "C-s" :search-panel-line)
(bind-key :search-panel-list "Escape" :search-panel-leave)
(bind-key :search-panel-list "C-g" :search-panel-leave)
(bind-key :frame "M-s g" :search-text)
(bind-key :frame "M-s d" :search-text-here)
