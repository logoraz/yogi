(defpackage :yogi/ui/gtk/history-view
  (:use :cl)
  (:import-from :gtk
                #:+selection-mode-single+
                #:adjustment-page-size
                #:adjustment-value
                #:connect
                #:editable-select-region
                #:editable-text
                #:label-markup
                #:label-xalign
                #:make-box
                #:box-append
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-remove-all
                #:list-box-row-index
                #:list-box-select-row
                #:list-box-selected-row
                #:list-box-selection-mode
                #:button-child
                #:make-box
                #:make-button
                #:make-image
                #:make-label
                #:make-list-box
                #:make-popover
                #:make-separator
                #:make-scrolled-window
                #:popover-child
                #:popover-has-arrow-p
                #:popover-popdown
                #:popover-popup
                #:scrolled-window-child
                #:scrolled-window-max-content-height
                #:scrolled-window-min-content-height
                #:scrolled-window-min-content-width
                #:scrolled-window-propagate-natural-height-p
                #:scrolled-window-vadjustment
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-allocated-height
                #:widget-allocated-width
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-opacity
                #:widget-parent
                #:widget-remove-css-class
                #:widget-tooltip-text
                #:widget-visible-p)
  (:import-from :yogi/core/basket
                #:basket-ejectable-p
                #:basket-items
                #:item-name
                #:item-path)
  (:import-from :yogi/core/dired
                #:directory-history
                #:go-to-place
                #:navigate)
  (:import-from :yogi/core/completion
                #:fuzzy-filter)
  (:import-from :yogi/core/history
                #:history-current
                #:history-outline
                #:node-children
                #:node-parent
                #:node-value)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:command-context
                #:command-documentation
                #:command-keymaps
                #:command-keys
                #:*recent-commands*
                #:command-count
                #:command-names
                #:note-command-run
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/core/files
                #:home-directory)
  (:import-from :yogi/workbench/startup
                #:commands-text-p
                #:command-text
                #:expand-query
                #:favorite-items
                #:favorite-text
                #:first-sentence
                #:history-lanes
                #:palette-commands
                #:palette-order
                #:palette-query
                #:place-text)
  (:import-from :yogi/workbench/window
                #:act
                #:act-load
                #:pane-baskets
                #:pane-directory
                #:pane-frame
                #:resolve-view
                #:say-pane)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-history-popup
                #:browser-view-location-entry
                #:browser-view-pill)
  (:import-from :yogi/ui/gtk/dired
                #:make-icon-size-controls)
  (:import-from :yogi/core/quick-open
                #:candidate-path
                #:candidate-places
                #:candidate-recent-p
                #:candidate-text
                #:create-first-p
                #:existing-file-path
                #:new-file-path
                #:quick-open-matches)
  (:import-from :yogi/workbench/quick-open
                #:open-quick-open
                #:quick-open-choose
                #:quick-open-list
                #:quick-open-root)
  (:import-from :yogi/workbench/location
                #:destination-matches
                #:finish-bar-task
                #:hide-address-list
                #:replace-address
                #:setting-bar-p
                #:show-address-list
                #:start-typing)
  (:import-from :yogi/core/files
                #:complete-entry
                #:complete-path
                #:path-entries
                #:path-query-p
                #:resolve-path)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/ui/gtk/location
                #:connect-keys)
  (:export #:match-markup
           #:make-controls-button
           #:connect-history-keys)
  (:documentation "The history of a window, shown as the tree it is: a
button that opens a list of every place visited, each below the one it
was reached from. The newest place is at the top of the list, and the
places go down from there to the first one; a branch, which is a way
taken from a place after going back, is set in. The current place is in
bold, and is the one chosen when the list opens. N and Control+N, or
Down, choose the next place, P and Control+P, or Up, the one before, and
Enter, or a click, goes there, as the :HISTORY keymap has it. While the
list is shown the address bar can be typed in, over the text it has,
which is chosen when the list opens: the list is then only the places
that the text fuzzy matches, the best match first and chosen, with its
letters underlined, and Enter goes there, or to the text itself when no
place matches."))

(in-package :yogi/ui/gtk/history-view)


;;; Code:

(defun match-markup (text positions)
  "Return TEXT as markup for a label, with the letters at POSITIONS, a
list of indexes, underlined."
  (with-output-to-string (out)
    (loop :for char :across text
          :for index :from 0
          :for hit := (member index positions)
          :do (when hit (write-string "<u>" out))
              (case char
                (#\& (write-string "&amp;" out))
                (#\< (write-string "&lt;" out))
                (#\> (write-string "&gt;" out))
                (t (write-char char out)))
              (when hit (write-string "</u>" out)))))

(defun make-place-label (lane branch-p node current-p &optional positions)
  "Return the row for NODE, LANE places to the right: the path of the
place, written with ~ for the home directory, with a mark in front when
BRANCH-P, which is when it starts a lane. The row of the current place,
CURRENT-P, is bold. With POSITIONS, a list of indexes, the path is in
full, with the letters at those indexes underlined."
  (let ((label (make-label :str (format nil "~:[~;└ ~]~A" branch-p
                                        (place-text (node-value node))))))
    (when positions
      (setf (label-markup label)
            (match-markup (node-value node) positions)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) (+ 8 (* 16 lane))
          (widget-margin-end label) 8
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4)
    (when current-p
      (widget-add-css-class label "crumb-current"))
    label))

(defun make-command-label (name positions)
  "Return the row for the command NAME: its name, with the letters at
POSITIONS, a list of indexes, underlined, what it does, in a lighter
colour, and the keys it is bound to, if any."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 12))
         (title (make-label :str (command-text name)))
         (about (make-label
                 :str (first-sentence (command-documentation name))))
         (keys (command-keys name)))
    (when positions
      (setf (label-markup title)
            (match-markup (command-text name) positions)))
    (setf (label-xalign title) 0.0
          (label-xalign about) 0.0
          (widget-hexpand-p about) t
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (setf (gir:property about "ellipsize") 3)
    (widget-add-css-class about "dim-label")
    (box-append box title)
    (box-append box about)
    (when keys
      (let ((label (make-label :str keys)))
        (widget-add-css-class label "dim-label")
        (box-append box label)))
    box))

(defun fill-commands (list-box query)
  "Replace the rows of LIST-BOX with the commands of the palette: all of
them when QUERY is empty, else the ones it fuzzy matches, the best match
first. Commands run most often come first. Return their names
as a vector, in the order of the rows."
  (list-box-remove-all list-box)
  (let* ((names (palette-order (palette-commands)))
         (found (if (string= query "")
                    (mapcar #'list names)
                    (fuzzy-filter query names :key #'command-text))))
    (dolist (match found)
      (list-box-append list-box
                       (make-command-label (first match)
                                           (and (string/= query "")
                                                (third match)))))
    (unless found
      (list-box-append list-box (make-no-match-label "No command matches"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (map 'vector #'first found)))

(defun make-no-match-label (&optional (text "No place matches"))
  "Return the label for the list when nothing matches what is typed,
which says TEXT."
  (let ((label (make-label :str text)))
    (setf (label-xalign label) 0.0
          (widget-margin-start label) 8
          (widget-margin-top label) 4
          (widget-margin-bottom label) 4)
    (widget-add-css-class label "dim-label")
    label))

(defun fill-history (history list-box &optional (query ""))
  "Replace the rows of LIST-BOX with the places in HISTORY: all of them,
the one visited last at the top, each on a line of its own, or, when
QUERY is not empty, the places it fuzzy matches, the best match first,
each once. Return the places as a vector, in the order of the rows."
  (let* ((outline (reverse (history-outline history)))
         (query (expand-query query)))
    (list-box-remove-all list-box)
    (if (string= query "")
        (dolist (item outline)
          (let ((node (cdr item)))
            (list-box-append list-box
                             (make-place-label
                              0 nil node
                              (eq node (history-current history))))))
        (let ((found (fuzzy-filter
                      query
                      (remove-duplicates (mapcar #'cdr outline)
                                         :key #'node-value
                                         :test #'string=
                                         :from-end t)
                      :key #'node-value)))
          (dolist (match found)
            (destructuring-bind (node score positions) match
              (declare (ignore score))
              (list-box-append list-box
                               (make-place-label
                                0 nil node
                                (eq node (history-current history))
                                positions))))
          (setf outline (mapcar (lambda (match) (cons 0 (first match)))
                                found))
          (unless found
            (list-box-append list-box (make-no-match-label))
            (setf (gir:property (list-box-get-row-at-index list-box 0)
                                "selectable")
                  nil))))
    (map 'vector #'cdr outline)))

(defun make-favorite-label (item positions)
  "Return the row for the favorite ITEM: its name, with the letters at
POSITIONS, a list of indexes into its name, underlined, and its path in a
lighter colour."
  (let* ((box (make-box :orientation +orientation-horizontal+
                        :spacing 12))
         (title (make-label :str (item-name item)))
         (path (make-label :str (place-text (item-path item)))))
    (when positions
      (setf (label-markup title)
            (match-markup (item-name item) positions)))
    (setf (label-xalign title) 0.0
          (label-xalign path) 0.0
          (widget-hexpand-p path) t
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (setf (gir:property path "ellipsize") 1)
    (widget-add-css-class path "dim-label")
    (box-append box title)
    (box-append box path)
    box))

(defun fill-favorites (baskets list-box &optional (query ""))
  "Replace the rows of LIST-BOX with the favorites in BASKETS (see
FAVORITE-ITEMS): all of them, or, when QUERY is not empty, the ones whose
name or path it fuzzy matches, the best match first. Return the items as
a vector, in the order of the rows."
  (list-box-remove-all list-box)
  (let* ((items (favorite-items baskets))
         (found (if (string= query "")
                    (mapcar #'list items)
                    (fuzzy-filter query items :key #'favorite-text))))
    (dolist (match found)
      (let* ((item (first match))
             (name-length (length (item-name item))))
        (list-box-append
         list-box
         (make-favorite-label
          item
          (and (string/= query "")
               (remove-if (lambda (index) (>= index name-length))
                          (third match)))))))
    (unless found
      (list-box-append list-box (make-no-match-label "No favorite matches"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (map 'vector #'first found)))

(defun make-file-label (candidate)
  "Return the row for the file of CANDIDATE: its name, and the directories
before it in a lighter colour, with the letters that matched underlined,
and a word for it at the end when it is one of the files opened last."
  (let* ((text (candidate-text candidate))
         (places (candidate-places candidate))
         (slash (position #\/ text :from-end t))
         (cut (if slash (1+ slash) 0))
         (box (make-box :orientation +orientation-horizontal+ :spacing 8))
         (name (make-label :str (subseq text cut)))
         (directory (make-label :str (subseq text 0 cut))))
    (setf (label-markup name)
          (match-markup (subseq text cut)
                        (loop :for place :in places
                              :when (>= place cut) :collect (- place cut)))
          (label-markup directory)
          (match-markup (subseq text 0 cut)
                        (loop :for place :in places
                              :when (< place cut) :collect place)))
    (setf (label-xalign name) 0.0
          (label-xalign directory) 0.0
          (widget-hexpand-p directory) t
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (setf (gir:property directory "ellipsize") 1)
    (widget-add-css-class directory "dim-label")
    (box-append box name)
    (box-append box directory)
    (when (candidate-recent-p candidate)
      (let ((label (make-label :str "recent")))
        (widget-add-css-class label "dim-label")
        (box-append box label)))
    box))

(defun make-create-label (path)
  "Return the row that makes the new file at PATH: the word Create and
its name, and a lighter word for what it is."
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 8))
         (title (make-label :str (format nil "Create ~A"
                                         (subseq path
                                                 (1+ (position
                                                      #\/ path
                                                      :from-end t))))))
         (about (make-label :str "new file")))
    (setf (label-xalign title) 0.0
          (label-xalign about) 0.0
          (widget-hexpand-p about) t
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (widget-add-css-class about "dim-label")
    (box-append box title)
    (box-append box about)
    box))

(defun fill-files (list-box candidates query root)
  "Replace the rows of LIST-BOX with the files of CANDIDATES that QUERY
matches, the best match first, or the files opened last when it is empty,
and last a row that makes the new file QUERY names under ROOT, when it
names one, which goes first when CREATE-FIRST-P says so. Return the rows
as a vector, in their order: candidates, and the path of the new file as
a string."
  (list-box-remove-all list-box)
  (let* ((found (quick-open-matches query candidates))
         (new (new-file-path root query))
         (first (and new (create-first-p query candidates))))
    (when first
      (list-box-append list-box (make-create-label new)))
    (dolist (candidate found)
      (list-box-append list-box (make-file-label candidate)))
    (when (and new (not first))
      (list-box-append list-box (make-create-label new)))
    (unless (or found new)
      (list-box-append list-box (make-no-match-label "No file matches"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (coerce (cond ((null new) found)
                  (first (cons new found))
                  (t (append found (list new))))
            'vector)))

(defun fill-path-entries (list-box text root)
  "Replace the rows of LIST-BOX with the entries that the path TEXT, which
is being typed to open a file, can be completed to, from the directory ROOT
for a path that is not absolute: folders and files, the best match first.
When none matches and TEXT names a new file, that is the one row, which
makes it. Return what each row stands for, as a vector: the text of the
path as TEXT would read, with a slash after a folder, or, for the row that
makes a file, its path."
  (list-box-remove-all list-box)
  (multiple-value-bind (head entries) (path-entries text root)
    (let ((new (and (null entries) (new-file-path root text))))
      (loop :for (name directory-p positions) :in entries
            :do (list-box-append
                 list-box
                 (make-directory-label name head positions
                                       (if directory-p "/" ""))))
      (cond (new
             (list-box-append list-box (make-create-label new)))
            ((null entries)
             (list-box-append list-box
                              (make-no-match-label
                               "No file or folder matches"))
             (setf (gir:property (list-box-get-row-at-index list-box 0)
                                 "selectable")
                   nil)))
      (cond (new (vector new))
            (t (map 'vector
                    (lambda (entry)
                      (concatenate 'string head (first entry)
                                   (if (second entry) "/" "")))
                    entries))))))

(defun make-directory-label (name head positions &optional (suffix "/"))
  "Return the row for the folder NAME, in the directory HEAD, with the
letters at POSITIONS, a list of indexes into NAME, underlined, and HEAD in a
lighter colour. SUFFIX is what follows the name, a slash unless the row is
for a file, which has none."
  (let* ((box (make-box :orientation +orientation-horizontal+ :spacing 8))
         (title (make-label :str (concatenate 'string name suffix)))
         (place (make-label :str head)))
    (when positions
      (setf (label-markup title)
            (match-markup (concatenate 'string name suffix) positions)))
    (setf (label-xalign title) 0.0
          (label-xalign place) 0.0
          (widget-hexpand-p place) t
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (setf (gir:property place "ellipsize") 1)
    (widget-add-css-class place "dim-label")
    (box-append box title)
    (box-append box place)
    box))

(defun fill-directories (list-box text base)
  "Replace the rows of LIST-BOX with the folders that the path TEXT, which
is being typed, can be completed to, from the directory BASE for a path
that is not absolute: those the end of TEXT fuzzy matches, the best match
first. Return their paths as a vector of strings, as TEXT would read, in
the order of the rows."
  (list-box-remove-all list-box)
  (multiple-value-bind (head matches) (destination-matches text base)
    (dolist (match matches)
      (list-box-append list-box
                       (make-directory-label (first match) head
                                             (second match))))
    (unless matches
      (list-box-append list-box (make-no-match-label "No folder matches"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (map 'vector (lambda (match) (concatenate 'string head (first match)))
         matches)))

(defun make-choice-label (name positions)
  "Return the row for the choice NAME, with the letters at POSITIONS, a
list of indexes into NAME, underlined."
  (let ((title (make-label :str name)))
    (when positions
      (setf (label-markup title) (match-markup name positions)))
    (setf (label-xalign title) 0.0
          (widget-margin-start title) 8
          (widget-margin-end title) 8
          (widget-margin-top title) 4
          (widget-margin-bottom title) 4)
    title))

(defun fill-choices (list-box choices text)
  "Replace the rows of LIST-BOX with the strings of CHOICES that the text
TEXT fuzzy matches, the best first, or all of them when TEXT is empty.
Return them as a vector of strings, in the order of the rows."
  (list-box-remove-all list-box)
  (let ((matches (if (string= (string-trim " " text) "")
                     (mapcar (lambda (choice) (list choice '())) choices)
                     (mapcar (lambda (match)
                               (list (first match) (third match)))
                             (fuzzy-filter (string-trim " " text)
                                           choices)))))
    (dolist (match matches)
      (list-box-append list-box (make-choice-label (first match)
                                                   (second match))))
    (unless matches
      (list-box-append list-box (make-no-match-label "Nothing matches"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (map 'vector #'first matches)))

(defstruct (popup (:copier nil))
  "The history shown under the address bar of a VIEW: the POPOVER, with
the LIST-BOX in the SCROLLER, which the BUTTON opens, and the PLACES, a
vector, in the order of the rows. The BASE is the text of the address bar
when the history opened, and the QUERY the text the places are for,
which is empty while the text is still the base, or NIL when there is
none yet. SECTION is what the button asked to be listed, :HISTORY,
:FAVORITES or :FILES, which Quick Open asks for, and MODE what is listed
now: that, or :COMMANDS, when text that starts with > has made them the
names of commands. The PLACES are history nodes, items of favorites,
names of commands or candidates of Quick Open, as MODE says, which are
the CANDIDATES, with what is typed matched on them, and a new file as
a path, for the ROOT. In the :CHOICES section, which is for a question
answered with one of some strings, those are the CANDIDATES, and the
PLACES the ones that what is typed matches. In the :DIRECTORIES section,
which is for a question about a place asked in the address bar, the PLACES
are the paths of the folders that what is typed can be completed to, and
EXPLICIT is true when a row was chosen with the keys, as against by being
first."
  (view nil :read-only t)
  (button nil)
  (popover nil :read-only t)
  (scroller nil)
  (list-box nil :read-only t)
  (places #() :type vector)
  (base "" :type string)
  (query nil)
  (section :history)
  (mode :history)
  (candidates '())
  (root nil)
  (explicit nil))

(defun popup-open-p (popup)
  "True when the history of POPUP is shown."
  (widget-visible-p (popup-popover popup)))

(defun show-row (popup index)
  "Scroll the list of POPUP so that its row at INDEX shows."
  (let* ((row (list-box-get-row-at-index (popup-list-box popup) index))
         (adjustment (scrolled-window-vadjustment (popup-scroller popup)))
         (height (float (widget-allocated-height row) 1d0))
         (top (* index height))
         (page (adjustment-page-size adjustment))
         (value (adjustment-value adjustment)))
    (cond ((< top value)
           (setf (adjustment-value adjustment) top))
          ((> (+ top height) (+ value page))
           (setf (adjustment-value adjustment)
                 (max 0d0 (- (+ top height) page)))))))

(defun scroll-row-to-top (popup index)
  "Scroll the list of POPUP so that its row at INDEX is the first one
that shows, and then show the popover, which is clear until then so that
the scrolling is not seen. The end of the list gets room below it for
that, as much as the list shows less the row, and loses it again when the
list is made again."
  (let* ((list-box (popup-list-box popup))
         (row (list-box-get-row-at-index list-box index))
         (adjustment (scrolled-window-vadjustment (popup-scroller popup))))
    (when row
      (let ((height (float (widget-allocated-height row) 1d0)))
        (setf (widget-margin-bottom list-box)
              (max 0 (round (- (adjustment-page-size adjustment) height))))
        (glib:timeout-add 30
                          (lambda ()
                            (setf (adjustment-value adjustment)
                                  (* index height)
                                  (widget-opacity (popup-popover popup))
                                  1d0)
                            nil))))))

(defun choose-row (popup index &optional (scroll-p t))
  "Choose the row of POPUP at INDEX, if there is one, and scroll to it
when SCROLL-P. The focus stays where it is, so that the address bar can
be typed in."
  (let ((row (and (< -1 index (length (popup-places popup)))
                  (list-box-get-row-at-index (popup-list-box popup)
                                             index))))
    (when row
      (list-box-select-row (popup-list-box popup) row)
      (when scroll-p
        (show-row popup index)))))

(defun chosen-index (popup)
  "Return the index of the row chosen in POPUP, or NIL."
  (let ((row (list-box-selected-row (popup-list-box popup))))
    (and row (list-box-row-index row))))

(defun address-text (popup)
  "Return the text in the address bar of the view of POPUP."
  (editable-text (browser-view-location-entry (popup-view popup))))

(defun no-name-typed-p (query)
  "True when the path QUERY ends where a name starts: with a slash, or it
is a ~ alone, so that nothing of the name is typed yet."
  (let ((text (string-trim " " query)))
    (and (plusp (length text))
         (or (string= text "~")
             (char= (char text (1- (length text))) #\/)))))

(defun path-mode-p (popup)
  "True when POPUP lists the entries of a path, that is being typed to
open a file, and not the files of the project."
  (and (eq (popup-mode popup) :files)
       (stringp (popup-query popup))
       (path-query-p (popup-query popup))))

(defun folder-row-p (popup place)
  "True when PLACE, what a row of POPUP stands for, is a folder in a list
of the entries of a path, which is gone into and not opened."
  (and (path-mode-p popup)
       (stringp place)
       (plusp (length place))
       (char= (char place (1- (length place))) #\/)))

(defun row-path (popup place)
  "Return the path of the file that PLACE, what a row of POPUP stands for
while files are listed, is: a candidate has its path, text that was typed
as a path is taken from the root, and any other text is a path already."
  (cond ((not (stringp place)) (candidate-path place))
        ((path-mode-p popup) (resolve-path place (popup-root popup)))
        (t place)))

(defun refresh-history (popup)
  "Make the places of POPUP what the text in the address bar asks for: the
commands that the text after a > fuzzy matches, or the places of the
history or the favorites, as the section says, all of them while the text
is still what it was when the list opened, else the ones it fuzzy
matches. The first match is chosen, or the current place when all of the
history are shown."
  (let* ((text (address-text popup))
         (mode (if (commands-text-p text) :commands (popup-section popup)))
         (query (cond ((eq mode :commands) (palette-query text))
                      ((eq mode :files) (string-trim " " text))
                      ((eq mode :directories) text)
                      ((eq mode :choices) (string-trim " " text))
                      ((string= text (popup-base popup)) "")
                      (t text))))
    (unless (and (eq mode (popup-mode popup))
                 (equal query (popup-query popup)))
      (let* ((view (popup-view popup))
             (history (directory-history (pane-directory view))))
        (setf (widget-margin-bottom (popup-list-box popup)) 0
              (popup-mode popup) mode
              (popup-query popup) query
              (popup-places popup)
              (ecase mode
                (:commands
                 (fill-commands (popup-list-box popup) query))
                (:favorites
                 (fill-favorites (pane-baskets view)
                                 (popup-list-box popup) query))
                (:files
                 (if (path-query-p query)
                     (fill-path-entries (popup-list-box popup) query
                                        (popup-root popup))
                     (fill-files (popup-list-box popup)
                                 (popup-candidates popup) query
                                 (popup-root popup))))
                (:choices
                 (fill-choices (popup-list-box popup)
                               (popup-candidates popup) query))
                (:directories
                 (fill-directories (popup-list-box popup) query
                                   (directory-location
                                    (pane-directory view))))
                (:history
                 (fill-history history (popup-list-box popup) query))))
        (setf (scrolled-window-min-content-height (popup-scroller popup))
              (if (eq mode :choices) 0 200))
        (widget-add-css-class (popup-button popup) "controls-active")
        (setf (popup-explicit popup) nil)
        (unless (or (eq mode :directories)
                    (and (eq mode :choices) (string= query ""))
                    (and (eq mode :files) (path-query-p query)
                         (no-name-typed-p query)))
          (choose-row popup
                      (if (and (eq mode :history) (string= query ""))
                          (or (position (history-current history)
                                        (popup-places popup))
                              0)
                          0)
                      nil))
        (setf (adjustment-value (scrolled-window-vadjustment
                                 (popup-scroller popup)))
              0d0)))))

(defun open-history (popup)
  "Show the list under the address bar of the view of POPUP, as wide as
the bar: the history, with the current place chosen, or the commands, if
the text starts with >. From then on, what is typed in the address bar
picks what is shown."
  (let* ((view (popup-view popup))
         (history (directory-history (pane-directory view))))
    (setf (scrolled-window-min-content-width (popup-scroller popup))
          (max 200 (- (widget-allocated-width (browser-view-pill view))
                      16))
          (popup-base popup) (address-text popup)
          (popup-query popup) nil)
    (refresh-history popup)
    (unless (member (popup-mode popup) '(:commands :directories :choices))
      (editable-select-region (browser-view-location-entry view) 0 -1))
    (let ((index (or (position (history-current history)
                               (popup-places popup))
                     0))
          (history-p (and (eq (popup-mode popup) :history)
                          (string= (popup-query popup) ""))))
      (when (and history-p (plusp index))
        (setf (widget-opacity (popup-popover popup)) 0d0))
      (popover-popup (popup-popover popup))
      (when (and history-p (plusp index))
        (glib:timeout-add 60 (lambda ()
                               (if (popup-open-p popup)
                                   (scroll-row-to-top popup index)
                                   (setf (widget-opacity
                                          (popup-popover popup))
                                         1d0))
                               nil))))))

(defun close-history (popup)
  "Close the history of POPUP."
  (setf (widget-opacity (popup-popover popup)) 1d0)
  (popover-popdown (popup-popover popup)))

(defun open-section (popup section)
  "Show the list under the address bar of POPUP as SECTION, :HISTORY or
:FAVORITES, says, opening it if it is shut, and listing that, if it was
open and listed the other."
  (setf (popup-section popup) section)
  (if (popup-open-p popup)
      (progn (setf (popup-query popup) nil)
             (refresh-history popup))
      (open-history popup)))

(defun go-to-row (popup index)
  "Close the list of POPUP and go to the place of its row at INDEX, or,
when it lists commands, run the command of the row, for what it is for."
  (let ((place (aref (popup-places popup) index))
        (view (popup-view popup)))
    (when (folder-row-p popup place)
      (replace-address view place)
      (return-from go-to-row nil))
    (close-history popup)
    (ecase (popup-mode popup)
      (:commands
       (run-command :stop-typing view)
       (note-command-run place)
       (run-command place (if (eq (command-context place) :frame)
                              (pane-frame view)
                              view)))
      ((:directories :choices)
       (finish-bar-task view place))
      (:files
       (run-command :stop-typing view)
       (quick-open-choose view (row-path popup place)))
      (:favorites
       (run-command :stop-typing view)
       (act-load view (item-path place)
                 (lambda ()
                   (navigate (pane-directory view)
                             (item-path place)))))
      (:history
       (act-load view (node-value place)
                 (lambda ()
                   (go-to-place (pane-directory view) place)))))))

(define-command :show-history (view)
  "Show the history under the address bar, to choose a place from."
  (let ((popup (browser-view-history-popup view)))
    (when (and popup
               (not (and (popup-open-p popup)
                         (eq (popup-section popup) :history))))
      (open-section popup :history))))

(defmethod open-quick-open ((view browser-view))
  (let ((popup (browser-view-history-popup view)))
    (when popup
      (setf (popup-candidates popup) (quick-open-list view)
            (popup-root popup) (quick-open-root view))
      (start-typing view "")
      (open-section popup :files))))

(define-command :show-favorites (view)
  "Show the favorites under the address bar, to choose a place from."
  (let ((popup (browser-view-history-popup view)))
    (when popup
      (open-section popup :favorites))))

(define-command :toggle-history (view)
  "Show the history under the address bar, or hide it."
  (let ((popup (browser-view-history-popup view)))
    (when popup
      (if (popup-open-p popup)
          (close-history popup)
          (open-history popup)))))

(define-command :history-next (popup)
  "Choose the place below the chosen one."
  (setf (popup-explicit popup) t)
  (choose-row popup (let ((index (chosen-index popup)))
                      (if index (1+ index) 0))))

(define-command :history-previous (popup)
  "Choose the place above the chosen one."
  (setf (popup-explicit popup) t)
  (choose-row popup (let ((index (chosen-index popup)))
                      (if index (1- index) 0))))

(define-command :history-create (popup)
  "While files are listed, make a new file of what is typed, whatever
the list shows, or open the file when it is there."
  (if (eq (popup-mode popup) :files)
      (let* ((view (popup-view popup))
             (root (popup-root popup))
             (text (address-text popup))
             (path (or (new-file-path root text)
                       (existing-file-path root text))))
        (cond (path
               (close-history popup)
               (run-command :stop-typing view)
               (quick-open-choose view path))
              (t
               (say-pane view "Cannot make a file of that")))
        t)
      :pass))

(define-command :history-tab (popup)
  "Choose the place below the chosen one. While folders are listed, finish
what is typed: with a row chosen by the keys, go into that folder, else as
far as all the folders that match share. While the entries of a path typed
to open a file are listed, the same, for folders and files."
  (cond
    ((eq (popup-mode popup) :directories)
     (let* ((view (popup-view popup))
            (index (and (popup-explicit popup) (chosen-index popup))))
       (if index
           (replace-address
            view (concatenate 'string (aref (popup-places popup) index)
                              "/"))
           (replace-address
            view (complete-path (address-text popup)
                                (directory-location
                                 (pane-directory view)))))
       t))
    ((path-mode-p popup)
     (let* ((view (popup-view popup))
            (index (and (popup-explicit popup) (chosen-index popup)))
            (place (and index (aref (popup-places popup) index))))
       (replace-address
        view (or place
                 (complete-entry (string-trim " " (address-text popup))
                                 (popup-root popup))))
       t))
    (t (run-command :history-next popup))))

(define-command :history-jump (popup)
  "Go to the chosen place. While the entries of a path are listed and none
is chosen, open the file the path names, or make it."
  (let ((index (chosen-index popup)))
    (cond (index (go-to-row popup index))
          ((path-mode-p popup) (run-command :history-create popup))
          (t :pass))))

(define-command :history-close (popup)
  "Hide the list, and give up what was typed if it was a command or the
name of a file."
  (close-history popup)
  (when (member (popup-mode popup)
                '(:commands :files :directories :choices))
    (run-command :stop-typing (popup-view popup))))

(bind-key :history "Tab" :history-tab)
(bind-key :history "C-n" :history-next)
(bind-key :history "Down" :history-next)
(bind-key :history "C-p" :history-previous)
(bind-key :history "Up" :history-previous)
(bind-key :history "Return" :history-jump)
(bind-key :history "C-Return" :history-create)
(bind-key :history "Escape" :history-close)
(bind-key :history "C-g" :history-close)

(defun make-section-row (icon title hint function menu)
  "Return a row of the panel of the controls: a flat button with the
icon named ICON, TITLE, and HINT, which says how else to get there, in a
lighter colour. A click closes the popover MENU and calls FUNCTION."
  (let ((button (make-button))
        (box (make-box :orientation +orientation-horizontal+
                       :spacing 12))
        (name (make-label :str title))
        (keys (make-label :str hint)))
    (setf (label-xalign name) 0.0
          (widget-hexpand-p name) t
          (widget-margin-start box) 4
          (widget-margin-end box) 4
          (widget-margin-top box) 2
          (widget-margin-bottom box) 2)
    (widget-add-css-class keys "dim-label")
    (widget-add-css-class button "flat")
    (box-append box (make-image :icon-name icon))
    (box-append box name)
    (box-append box keys)
    (setf (button-child button) box)
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (popover-popdown menu)
               (funcall function)))
    button))

(defun make-controls-menu (view button actions)
  "Return the panel that BUTTON opens, as the icon of a site opens one in
a browser: a row of the buttons ACTIONS, as the one that bookmarks, then a
row for each thing the address bar can list. Favorites and History list
their places under the address bar, and Commands starts the palette. The
panel belongs to BUTTON, of VIEW."
  (let ((popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 2)))
    (when actions
      (let ((strip (make-box :orientation +orientation-horizontal+
                             :spacing 6)))
        (widget-add-css-class strip "controls-actions")
        (dolist (action actions)
          (widget-add-css-class action "controls-action")
          (box-append strip action))
        (box-append box strip)
        (box-append box (make-separator :orientation
                                        +orientation-horizontal+))))
    (flet ((row (icon title hint command)
             (box-append box
                         (make-section-row
                          icon title hint
                          (lambda ()
                            (if (eq command :command-palette)
                                (start-typing view ">")
                                (run-command command view)))
                          popover))))
      (row "starred-symbolic" "Favorites" "" :show-favorites)
      (row "yogi-history-symbolic" "History" "Tab" :show-history)
      (row "yogi-search-symbolic" "Commands" "M-x" :command-palette))
    (box-append box (make-separator :orientation
                                    +orientation-horizontal+))
    (box-append box (make-icon-size-controls))
    (setf (widget-margin-start box) 4
          (widget-margin-end box) 4
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (popover-child popover) box
          (popover-has-arrow-p popover) nil
          (widget-parent popover) button)
    (widget-add-css-class popover "controls-panel")
    popover))

(defun make-controls-button (view &optional actions)
  "Return the button at the start of the address bar of VIEW, which opens
a panel with the buttons ACTIONS on top, to choose what to list under the
bar: the favorites, the history of its browser, or the commands. The list
is made again each time it is shown, with the current place chosen in the
history, and a click on a place goes there. Tab or Control+L, in the bar,
show the history at once."
  (let* ((button (make-button :icon-name "yogi-controls-symbolic"))
         (menu nil)
         (popover (make-popover))
         (list-box (make-list-box))
         (scroller (make-scrolled-window))
         (popup (make-popup :view view :button button :popover popover
                            :scroller scroller :list-box list-box)))
    (widget-add-css-class list-box "history-list")
    (widget-add-css-class popover "history-panel")
    (widget-add-css-class button "flat")
    (widget-add-css-class button "controls-button")
    (setf (widget-tooltip-text button)
          "Favorites, history and commands"
          (list-box-selection-mode list-box) +selection-mode-single+
          (scrolled-window-min-content-height scroller) 200
          (scrolled-window-max-content-height scroller) 360
          (scrolled-window-propagate-natural-height-p scroller) t
          (scrolled-window-child scroller) list-box
          (popover-child popover) scroller
          (popover-has-arrow-p popover) nil
          (widget-parent popover) (browser-view-pill view)
          (browser-view-history-popup view) popup
          menu (make-controls-menu view button actions))
    (setf (gir:property popover "autohide") nil)
    (connect popover "closed"
             (lambda (popover)
               (declare (ignore popover))
               (setf (popup-section popup) :history)
               (widget-remove-css-class button "controls-active")))
    (connect menu "show"
             (lambda (menu)
               (declare (ignore menu))
               (widget-add-css-class button "controls-active")))
    (connect menu "closed"
             (lambda (menu)
               (declare (ignore menu))
               (unless (popup-open-p popup)
                 (widget-remove-css-class button "controls-active"))))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when (< (list-box-row-index row)
                        (length (popup-places popup)))
                 (go-to-row popup (list-box-row-index row)))))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (if (popup-open-p popup)
                   (close-history popup)
                   (popover-popup menu))))
    (connect (browser-view-location-entry view) "changed"
             (lambda (entry)
               (declare (ignore entry))
               (cond ((setting-bar-p)
                      nil)
                     ((popup-open-p popup)
                      (refresh-history popup))
                     ((commands-text-p (address-text popup))
                      (open-history popup)))))
    button))

(defun connect-history-keys (source window)
  "Make the keys of the :HISTORY keymap work in WINDOW for the view that
SOURCE stands for, while its history is shown. Keys that are not bound
there go on to the address bar, so that it can still be typed in."
  (connect-keys window
                (lambda (keyval state)
                  (let ((popup (browser-view-history-popup
                                (resolve-view source))))
                    (and popup
                         (popup-open-p popup)
                         (run-key :history keyval state popup))))))

(defmethod show-address-list ((view browser-view) kind &optional choices)
  (let ((popup (browser-view-history-popup view)))
    (when popup
      (case kind
        (:directories
         (open-section popup :directories))
        (:choices
         (setf (popup-candidates popup) choices)
         (open-section popup :choices))))))

(defmethod hide-address-list ((view browser-view))
  (let ((popup (browser-view-history-popup view)))
    (when (and popup (popup-open-p popup))
      (close-history popup))))
