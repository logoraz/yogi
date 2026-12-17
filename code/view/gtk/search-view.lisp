(defpackage :yogi/view/gtk/search-view
  (:use :cl)
  (:import-from :gtk
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:editable-text
                #:label-text
                #:label-xalign
                #:list-box-append
                #:list-box-remove-all
                #:list-box-row-index
                #:make-box
                #:make-entry
                #:make-label
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:stack-add-named
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-tooltip-text
                #:widget-vexpand-p)
  (:import-from :yogi/core/dired
                #:navigate
                #:open-entry)
  (:import-from :yogi/core/buffer
                #:buffer-busy-p
                #:search-buffer-hits
                #:search-buffer-query
                #:search-buffer-root
                #:start-search
                #:watch-search)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:hit-places)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-load
                #:browser-view-directory
                #:browser-view-buffer
                #:browser-view-listing-p
                #:browser-view-editors
                #:browser-view-entry-stack
                #:refresh-echo
                #:show-home)
  (:import-from :yogi/view/gtk/location
                #:connect-keys)
  (:export #:make-search-page
           #:escape-markup
           #:hit-markup
           #:open-hit)
  (:documentation "The page of a pane that shows a search for files: a
line to type what to look for in, and under it what was found, which
grows while the search goes on in the background, the best match first.

Typing starts the search again. Down, or Return, goes to the list, where
Return opens what was found: a directory is gone into, a file is opened
with its program. Escape, or Control+G, leaves the search, and Control+S,
in the list, goes back to the line to type in."))

(in-package :yogi/view/gtk/search-view)


;;; Code:

(defvar *lists* (make-hash-table :test #'eq :weakness :key)
  "The list of hits of each line to type a search in, by that line.")

(defparameter *refresh-delay* 100
  "The milliseconds between two times the list of hits is made again
while a search goes on, so a search that finds much does not spend its
time drawing.")

(defun escape-markup (text)
  "Return TEXT with the characters that mean something in markup said
in the way they are not taken for markup."
  (with-output-to-string (out)
    (loop :for char :across text
          :do (case char
                (#\& (write-string "&amp;" out))
                (#\< (write-string "&lt;" out))
                (#\> (write-string "&gt;" out))
                (t (write-char char out))))))

(defun hit-markup (hit)
  "Return the name of HIT as markup, with the letters the query matched
in bold, and a slash after a directory."
  (let ((name (hit-name hit))
        (places (hit-places hit)))
    (with-output-to-string (out)
      (loop :for char :across name
            :for index :from 0
            :for bold := (member index places)
            :do (when bold (write-string "<b>" out))
                (write-string (escape-markup (string char)) out)
                (when bold (write-string "</b>" out)))
      (when (hit-directory-p hit)
        (write-char #\/ out)))))

(defun make-hit-row (hit)
  "Return what a row of the list holds: the name of HIT, as markup. The
label is set as markup by its property, since LABEL-TEXT would take the
markup for plain text."
  (let ((label (make-label :str "")))
    (setf (gir:property label "use-markup") t
          (gir:property label "label") (hit-markup hit)
          (label-xalign label) 0.0
          (widget-margin-start label) 8
          (widget-margin-end label) 8
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4
          (widget-tooltip-text label) (hit-path hit)
          (gir:property label "ellipsize") 1)
    label))

(defun status-text (buffer)
  "Return the words that say how the search BUFFER is doing."
  (let ((count (length (search-buffer-hits buffer))))
    (cond ((zerop (length (search-buffer-query buffer)))
           (format nil "Type to search under ~A"
                   (search-buffer-root buffer)))
          ((buffer-busy-p buffer)
           (format nil "~D found, searching..." count))
          (t (format nil "~D found" count)))))

(defun open-hit (view hit)
  "Open HIT in the pane VIEW: go into a directory, and open a file with
its program."
  (let* ((browser (browser-view-directory view))
         (path (hit-path hit))
         (entry (yogi/core/files:make-entry
                 :name (hit-name hit)
                 :path path
                 :kind (if (hit-directory-p hit) :directory :file))))
    (if (hit-directory-p hit)
        (progn
          (show-home view)
          (act-load view path (lambda () (open-entry browser entry))))
        (act view (lambda () (open-entry browser entry))))))

(defun make-search-page (view buffer name)
  "Make the page of the search BUFFER for the pane VIEW, add it to the
stack of VIEW as NAME, and return the line to type in, which is what
takes the focus. The list of hits is made again whenever the search
changes."
  (let ((page (make-box :orientation +orientation-vertical+ :spacing 0))
        (entry (make-entry))
        (status (make-label :str (status-text buffer)))
        (list-box (make-list-box))
        (scroller (make-scrolled-window))
        (shown (vector))
        (scheduled nil))
    (labels ((fill-list ()
               (list-box-remove-all list-box)
               (setf shown (coerce (search-buffer-hits buffer) 'vector))
               (loop :for hit :across shown
                     :do (list-box-append list-box (make-hit-row hit)))
               (setf (label-text status) (status-text buffer))
               (refresh-echo view))
             (refresh ()
               (unless scheduled
                 (setf scheduled t)
                 (glib:timeout-add *refresh-delay*
                                   (lambda ()
                                     (setf scheduled nil)
                                     (fill-list)
                                     nil)))))
      (widget-add-css-class list-box "navigation-sidebar")
      (widget-add-css-class status "dim-label")
      (widget-add-css-class status "caption")
      (setf (label-xalign status) 0.0
            (widget-margin-start status) 8
            (widget-margin-top status) 4
            (widget-margin-bottom status) 4
            (widget-hexpand-p entry) t
            (widget-vexpand-p scroller) t
            (scrolled-window-child scroller) list-box
            (widget-margin-start entry) 8
            (widget-margin-end entry) 8
            (widget-margin-top entry) 8)
      (setf (gir:property entry "placeholder-text") "Search for files")
      (box-append page entry)
      (box-append page status)
      (box-append page scroller)
      (stack-add-named (browser-view-entry-stack view) page name)
      (watch-search buffer #'refresh)
      (connect entry "changed"
               (lambda (entry)
                 (start-search buffer (editable-text entry))))
      (connect list-box "row-activated"
               (lambda (list-box row)
                 (declare (ignore list-box))
                 (let ((index (list-box-row-index row)))
                   (when (< -1 index (length shown))
                     (open-hit view (aref shown index))))))
      (connect-keys entry
                    (lambda (keyval state)
                      (run-key :search keyval state view)))
      (connect-keys list-box
                    (lambda (keyval state)
                      (run-key :search-list keyval state view)))
      (setf (gethash entry *lists*) list-box)
      entry)))

(defun search-entry (view)
  "Return the line to type in of the search that the pane VIEW shows,
or NIL when it shows none."
  (let ((buffer (browser-view-buffer view)))
    (gethash buffer (browser-view-editors view))))


;;; Commands

(define-command :search-results (view)
  "Go from the line to type in to the list of what was found."
  (let* ((entry (search-entry view))
         (list-box (and entry (gethash entry *lists*)))
         (row (and list-box
                   (gir:invoke (list-box 'get-row-at-index) 0))))
    (if row
        (widget-grab-focus row)
        :pass)))

(define-command :search-line (view)
  "Go back from the list of what was found to the line to type in."
  (let ((entry (search-entry view)))
    (if entry
        (widget-grab-focus entry)
        :pass)))

(define-command :search-close (view)
  "Leave the search, and show the directory of the pane again. The
search stays among the buffers until it is closed."
  (if (browser-view-listing-p view)
      :pass
      (show-home view)))

(bind-key :search "Down" :search-results)
(bind-key :search "C-n" :search-results)
(bind-key :search "Escape" :search-close)
(bind-key :search "C-g" :search-close)
(bind-key :search-list "C-s" :search-line)
(bind-key :search-list "Escape" :search-close)
(bind-key :search-list "C-g" :search-close)
