(defpackage :yogi/ui/gtk/minibuffer-list
  (:use :cl)
  (:import-from :gtk
                #:adjustment-page-size
                #:adjustment-value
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
                #:make-label
                #:popover-popdown
                #:popover-popup
                #:scrolled-window-min-content-height
                #:scrolled-window-min-content-width
                #:scrolled-window-vadjustment
                #:+orientation-horizontal+
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-allocated-height
                #:widget-allocated-width
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-opacity
                #:widget-visible-p)
  (:import-from :yogi/core/basket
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
                #:node-value)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:command-context
                #:command-documentation
                #:command-keys
                #:note-command-run
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/startup
                #:commands-text-p
                #:command-text
                #:expand-query
                #:favorite-items
                #:favorite-text
                #:first-sentence
                #:minibuffer-commands
                #:minibuffer-order
                #:minibuffer-query
                #:place-text)
  (:import-from :yogi/workbench/pane
                #:act-load
                #:pane-baskets
                #:pane-directory
                #:pane-frame
                #:resolve-view
                #:say-pane)
  (:import-from :yogi/ui/gtk/pane-view
                #:pane-view
                #:pane-view-minibuffer-list
                #:pane-view-minibuffer-entry
                #:pane-view-pill)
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
  (:import-from :yogi/workbench/special
                #:special-leave
                #:special-next
                #:special-open
                #:special-previous)
  (:import-from :yogi/workbench/providers
                #:minibuffer-buffer
                #:minibuffer-buffer-picks
                #:pick-action
                #:pick-detail
                #:pick-text
                #:provider-for-text
                #:update-minibuffer-buffer)
  (:import-from :yogi/workbench/minibuffer
                #:destination-matches
                #:finish-minibuffer-task
                #:hide-minibuffer-list
                #:minibuffer-list-open-p
                #:minibuffer-list-tab
                #:replace-minibuffer
                #:show-minibuffer-list
                #:start-typing)
  (:import-from :yogi/core/files
                #:complete-entry
                #:complete-path
                #:path-entries
                #:path-query-p
                #:resolve-path)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/ui/gtk/keys
                #:connect-keys)
  (:export #:match-markup
           #:connect-minibuffer-list-keys
           #:minibuffer-list
           #:mlist-open-p
           #:mlist-text
           #:mlist-places
           #:mlist-section
           #:make-minibuffer-list
           #:refresh-minibuffer-list
           #:open-minibuffer-list
           #:close-minibuffer-list
           #:go-to-row)
  (:documentation "The list under the Command Palette of a pane: the places
of the history as a tree, the favorites, the files of Quick Open, the
commands that text starting with > asks for, and the choices of a question.
N and Control+N, or Down, choose the next row, P and Control+P, or Up, the
one before, and Enter, or a click, goes there, as the :MINIBUFFER-LIST
keymap has it. What is typed in the Command Palette fuzzy matches the rows,
the best match first and chosen."))

(in-package :yogi/ui/gtk/minibuffer-list)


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
  (let* ((names (minibuffer-order (minibuffer-commands)))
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

(defun make-pick-label (pick)
  "Return the row for PICK, a row of the list of a provider: its text,
and its detail, if it has one, in a lighter colour."
  (let ((box (make-box :orientation +orientation-horizontal+ :spacing 12))
        (title (make-label :str (pick-text pick))))
    (setf (label-xalign title) 0.0
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4)
    (box-append box title)
    (when (pick-detail pick)
      (let ((about (make-label :str (pick-detail pick))))
        (setf (label-xalign about) 0.0
              (widget-hexpand-p about) t)
        (setf (gir:property about "ellipsize") 3)
        (widget-add-css-class about "dim-label")
        (box-append box about)))
    box))

(defun fill-picks (list-box view text)
  "Replace the rows of LIST-BOX with the picks that the provider the
prefix of TEXT asks for lists for VIEW, which the special buffer of the
minibuffer of VIEW holds. Return them as a vector, in the order of the
rows."
  (list-box-remove-all list-box)
  (let ((picks (minibuffer-buffer-picks
                (update-minibuffer-buffer view text))))
    (dolist (pick picks)
      (list-box-append list-box (make-pick-label pick)))
    (unless picks
      (list-box-append list-box (make-no-match-label "Nothing to list"))
      (setf (gir:property (list-box-get-row-at-index list-box 0)
                          "selectable")
            nil))
    (coerce picks 'vector)))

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

(defstruct (minibuffer-list (:conc-name mlist-)
                           (:constructor make-minibuffer-list)
                           (:copier nil))
  "The history shown under the minibuffer of a VIEW: the POPOVER, with
the LIST-BOX in the SCROLLER, which the BUTTON opens, and the PLACES, a
vector, in the order of the rows. The BASE is the text of the minibuffer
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
which is for a question about a place asked in the minibuffer, the PLACES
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

(defun mlist-open-p (mlist)
  "True when the history of MLIST is shown."
  (widget-visible-p (mlist-popover mlist)))

(defun show-row (mlist index)
  "Scroll the list of MLIST so that its row at INDEX shows."
  (let* ((row (list-box-get-row-at-index (mlist-list-box mlist) index))
         (adjustment (scrolled-window-vadjustment (mlist-scroller mlist)))
         (height (float (widget-allocated-height row) 1d0))
         (top (* index height))
         (page (adjustment-page-size adjustment))
         (value (adjustment-value adjustment)))
    (cond ((< top value)
           (setf (adjustment-value adjustment) top))
          ((> (+ top height) (+ value page))
           (setf (adjustment-value adjustment)
                 (max 0d0 (- (+ top height) page)))))))

(defun scroll-row-to-top (mlist index)
  "Scroll the list of MLIST so that its row at INDEX is the first one
that shows, and then show the popover, which is clear until then so that
the scrolling is not seen. The end of the list gets room below it for
that, as much as the list shows less the row, and loses it again when the
list is made again."
  (let* ((list-box (mlist-list-box mlist))
         (row (list-box-get-row-at-index list-box index))
         (adjustment (scrolled-window-vadjustment (mlist-scroller mlist))))
    (when row
      (let ((height (float (widget-allocated-height row) 1d0)))
        (setf (widget-margin-bottom list-box)
              (max 0 (round (- (adjustment-page-size adjustment) height))))
        (glib:timeout-add 30
                          (lambda ()
                            (setf (adjustment-value adjustment)
                                  (* index height)
                                  (widget-opacity (mlist-popover mlist))
                                  1d0)
                            nil))))))

(defun choose-row (mlist index &optional (scroll-p t))
  "Choose the row of MLIST at INDEX, if there is one, and scroll to it
when SCROLL-P. The focus stays where it is, so that the minibuffer can
be typed in."
  (let ((row (and (< -1 index (length (mlist-places mlist)))
                  (list-box-get-row-at-index (mlist-list-box mlist)
                                             index))))
    (when row
      (list-box-select-row (mlist-list-box mlist) row)
      (when scroll-p
        (show-row mlist index)))))

(defun chosen-index (mlist)
  "Return the index of the row chosen in MLIST, or NIL."
  (let ((row (list-box-selected-row (mlist-list-box mlist))))
    (and row (list-box-row-index row))))

(defun mlist-text (mlist)
  "Return the text in the minibuffer of the view of MLIST."
  (editable-text (pane-view-minibuffer-entry (mlist-view mlist))))

(defun no-name-typed-p (query)
  "True when the path QUERY ends where a name starts: with a slash, or it
is a ~ alone, so that nothing of the name is typed yet."
  (let ((text (string-trim " " query)))
    (and (plusp (length text))
         (or (string= text "~")
             (char= (char text (1- (length text))) #\/)))))

(defun path-mode-p (mlist)
  "True when MLIST lists the entries of a path, that is being typed to
open a file, and not the files of the project."
  (and (eq (mlist-mode mlist) :files)
       (stringp (mlist-query mlist))
       (path-query-p (mlist-query mlist))))

(defun folder-row-p (mlist place)
  "True when PLACE, what a row of MLIST stands for, is a folder in a list
of the entries of a path, which is gone into and not opened."
  (and (path-mode-p mlist)
       (stringp place)
       (plusp (length place))
       (char= (char place (1- (length place))) #\/)))

(defun row-path (mlist place)
  "Return the path of the file that PLACE, what a row of MLIST stands for
while files are listed, is: a candidate has its path, text that was typed
as a path is taken from the root, and any other text is a path already."
  (cond ((not (stringp place)) (candidate-path place))
        ((path-mode-p mlist) (resolve-path place (mlist-root mlist)))
        (t place)))

(defun refresh-minibuffer-list (mlist)
  "Make the places of MLIST what the text in the minibuffer asks for: the
commands that the text after a > fuzzy matches, or the places of the
history or the favorites, as the section says, all of them while the text
is still what it was when the list opened, else the ones it fuzzy
matches. The first match is chosen, or the current place when all of the
history are shown."
  (let* ((text (mlist-text mlist))
         (mode (cond ((commands-text-p text) :commands)
                     ((and (provider-for-text text)
                           (member (mlist-section mlist)
                                   '(:history :favorites)))
                      :provider)
                     (t (mlist-section mlist))))
         (query (cond ((eq mode :commands) (minibuffer-query text))
                      ((eq mode :provider) text)
                      ((eq mode :files) (string-trim " " text))
                      ((eq mode :directories) text)
                      ((eq mode :choices) (string-trim " " text))
                      ((string= text (mlist-base mlist)) "")
                      (t text))))
    (unless (and (eq mode (mlist-mode mlist))
                 (equal query (mlist-query mlist)))
      (let* ((view (mlist-view mlist))
             (history (directory-history (pane-directory view))))
        (setf (widget-margin-bottom (mlist-list-box mlist)) 0
              (mlist-mode mlist) mode
              (mlist-query mlist) query
              (mlist-places mlist)
              (ecase mode
                (:commands
                 (fill-commands (mlist-list-box mlist) query))
                (:provider
                 (fill-picks (mlist-list-box mlist) view query))
                (:favorites
                 (fill-favorites (pane-baskets view)
                                 (mlist-list-box mlist) query))
                (:files
                 (if (path-query-p query)
                     (fill-path-entries (mlist-list-box mlist) query
                                        (mlist-root mlist))
                     (fill-files (mlist-list-box mlist)
                                 (mlist-candidates mlist) query
                                 (mlist-root mlist))))
                (:choices
                 (fill-choices (mlist-list-box mlist)
                               (mlist-candidates mlist) query))
                (:directories
                 (fill-directories (mlist-list-box mlist) query
                                   (directory-location
                                    (pane-directory view))))
                (:history
                 (fill-history history (mlist-list-box mlist) query))))
        (setf (scrolled-window-min-content-height (mlist-scroller mlist))
              (if (eq mode :choices) 0 200))
        (widget-add-css-class (mlist-button mlist) "controls-active")
        (setf (mlist-explicit mlist) nil)
        (unless (or (eq mode :directories)
                    (and (eq mode :choices) (string= query ""))
                    (and (eq mode :files) (path-query-p query)
                         (no-name-typed-p query)))
          (choose-row mlist
                      (if (and (eq mode :history) (string= query ""))
                          (or (position (history-current history)
                                        (mlist-places mlist))
                              0)
                          0)
                      nil))
        (setf (adjustment-value (scrolled-window-vadjustment
                                 (mlist-scroller mlist)))
              0d0)))))

(defun open-minibuffer-list (mlist)
  "Show the list under the minibuffer of the view of MLIST, as wide as
the bar: the history, with the current place chosen, or the commands, if
the text starts with >. From then on, what is typed in the minibuffer
picks what is shown."
  (let* ((view (mlist-view mlist))
         (history (directory-history (pane-directory view))))
    (setf (scrolled-window-min-content-width (mlist-scroller mlist))
          (max 200 (- (widget-allocated-width (pane-view-pill view))
                      16))
          (mlist-base mlist) (mlist-text mlist)
          (mlist-query mlist) nil)
    (refresh-minibuffer-list mlist)
    (unless (member (mlist-mode mlist) '(:commands :directories :choices))
      (editable-select-region (pane-view-minibuffer-entry view) 0 -1))
    (let ((index (or (position (history-current history)
                               (mlist-places mlist))
                     0))
          (history-p (and (eq (mlist-mode mlist) :history)
                          (string= (mlist-query mlist) ""))))
      (when (and history-p (plusp index))
        (setf (widget-opacity (mlist-popover mlist)) 0d0))
      (popover-popup (mlist-popover mlist))
      (when (and history-p (plusp index))
        (glib:timeout-add 60 (lambda ()
                               (if (mlist-open-p mlist)
                                   (scroll-row-to-top mlist index)
                                   (setf (widget-opacity
                                          (mlist-popover mlist))
                                         1d0))
                               nil))))))

(defun close-minibuffer-list (mlist)
  "Close the history of MLIST."
  (setf (widget-opacity (mlist-popover mlist)) 1d0)
  (popover-popdown (mlist-popover mlist)))

(defun open-section (mlist section)
  "Show the list under the minibuffer of MLIST as SECTION, :HISTORY or
:FAVORITES, says, opening it if it is shut, and listing that, if it was
open and listed the other."
  (setf (mlist-section mlist) section)
  (if (mlist-open-p mlist)
      (progn (setf (mlist-query mlist) nil)
             (refresh-minibuffer-list mlist))
      (open-minibuffer-list mlist)))

(defun go-to-row (mlist index)
  "Close the list of MLIST and go to the place of its row at INDEX, or,
when it lists commands, run the command of the row, for what it is for."
  (let ((place (aref (mlist-places mlist) index))
        (view (mlist-view mlist)))
    (when (folder-row-p mlist place)
      (replace-minibuffer view place)
      (return-from go-to-row nil))
    (close-minibuffer-list mlist)
    (ecase (mlist-mode mlist)
      (:provider
       (run-command :stop-typing view)
       (funcall (pick-action place) view))
      (:commands
       (run-command :stop-typing view)
       (note-command-run place)
       (run-command place (if (eq (command-context place) :frame)
                              (pane-frame view)
                              view)))
      ((:directories :choices)
       (finish-minibuffer-task view place))
      (:files
       (run-command :stop-typing view)
       (quick-open-choose view (row-path mlist place)))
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
  "Show the history under the minibuffer, to choose a place from."
  (let ((mlist (pane-view-minibuffer-list view)))
    (when (and mlist
               (not (and (mlist-open-p mlist)
                         (eq (mlist-section mlist) :history))))
      (open-section mlist :history))))

(defmethod open-quick-open ((view pane-view))
  (let ((mlist (pane-view-minibuffer-list view)))
    (when mlist
      (setf (mlist-candidates mlist) (quick-open-list view)
            (mlist-root mlist) (quick-open-root view))
      (start-typing view "")
      (open-section mlist :files))))

(define-command :show-favorites (view)
  "Show the favorites under the minibuffer, to choose a place from."
  (let ((mlist (pane-view-minibuffer-list view)))
    (when mlist
      (open-section mlist :favorites))))

(define-command :toggle-history (view)
  "Show the history under the minibuffer, or hide it."
  (let ((mlist (pane-view-minibuffer-list view)))
    (when mlist
      (if (mlist-open-p mlist)
          (close-minibuffer-list mlist)
          (open-minibuffer-list mlist)))))

(defun list-next (mlist)
  "Choose the place below the chosen one."
  (setf (mlist-explicit mlist) t)
  (choose-row mlist (let ((index (chosen-index mlist)))
                      (if index (1+ index) 0)))
  t)

(defun list-previous (mlist)
  "Choose the place above the chosen one."
  (setf (mlist-explicit mlist) t)
  (choose-row mlist (let ((index (chosen-index mlist)))
                      (if index (1- index) 0)))
  t)

(defun list-create (mlist)
  "While files are listed, make a new file of what is typed, whatever
the list shows, or open the file when it is there. Give :PASS otherwise."
  (if (eq (mlist-mode mlist) :files)
      (let* ((view (mlist-view mlist))
             (root (mlist-root mlist))
             (text (mlist-text mlist))
             (path (or (new-file-path root text)
                       (existing-file-path root text))))
        (cond (path
               (close-minibuffer-list mlist)
               (run-command :stop-typing view)
               (quick-open-choose view path))
              (t
               (say-pane view "Cannot make a file of that")))
        t)
      :pass))

(defun list-tab (mlist)
  "Choose the place below the chosen one. While folders are listed, finish
what is typed: with a row chosen by the keys, go into that folder, else as
far as all the folders that match share. While the entries of a path typed
to open a file are listed, the same, for folders and files."
  (cond
    ((eq (mlist-mode mlist) :directories)
     (let* ((view (mlist-view mlist))
            (index (and (mlist-explicit mlist) (chosen-index mlist))))
       (if index
           (replace-minibuffer
            view (concatenate 'string (aref (mlist-places mlist) index)
                              "/"))
           (replace-minibuffer
            view (complete-path (mlist-text mlist)
                                (directory-location
                                 (pane-directory view)))))
       t))
    ((path-mode-p mlist)
     (let* ((view (mlist-view mlist))
            (index (and (mlist-explicit mlist) (chosen-index mlist)))
            (place (and index (aref (mlist-places mlist) index))))
       (replace-minibuffer
        view (or place
                 (complete-entry (string-trim " " (mlist-text mlist))
                                 (mlist-root mlist))))
       t))
    (t (list-next mlist))))

(defun list-jump (mlist)
  "Go to the chosen place. While the entries of a path are listed and none
is chosen, open the file the path names, or make it. Give :PASS when
there is nothing to go to."
  (let ((index (chosen-index mlist)))
    (cond (index (go-to-row mlist index) t)
          ((path-mode-p mlist) (list-create mlist))
          (t :pass))))

(defun list-close (mlist)
  "Hide the list, and give up what was typed if it was a command or the
name of a file."
  (close-minibuffer-list mlist)
  (when (member (mlist-mode mlist)
                '(:commands :files :directories :choices))
    (run-command :stop-typing (mlist-view mlist)))
  t)

(defun open-list (view)
  "Return the list under the minibuffer of VIEW when it is shown, else
NIL."
  (let ((mlist (pane-view-minibuffer-list view)))
    (and mlist (mlist-open-p mlist) mlist)))

(defmethod minibuffer-list-open-p ((view pane-view))
  (and (open-list view) t))

(defmethod minibuffer-list-tab ((view pane-view))
  (let ((mlist (open-list view)))
    (and mlist (list-tab mlist) t)))

(defmacro define-list-method (generic function)
  "Define the method of the generic GENERIC for the special buffer of the
minibuffer, which runs FUNCTION on the list while it is shown, gives
:PASS when the view has a list that is hidden, and else goes on to the
method that works on the picks."
  `(defmethod ,generic :around ((buffer minibuffer-buffer) view)
     (let ((mlist (and (typep view 'pane-view)
                       (pane-view-minibuffer-list view))))
       (cond ((null mlist) (call-next-method))
             ((mlist-open-p mlist) (,function mlist))
             (t :pass)))))

(define-list-method special-next list-next)
(define-list-method special-previous list-previous)
(define-list-method special-open list-jump)

(defmethod special-leave :around ((buffer minibuffer-buffer) view)
  "Hide the list when it is shown, and give up what was typed if it was
a command or the name of a file, else leave as the keys do."
  (let ((mlist (and (typep view 'pane-view)
                    (pane-view-minibuffer-list view))))
    (if (and mlist (mlist-open-p mlist))
        (list-close mlist)
        (call-next-method))))

(define-command :minibuffer-create (view)
  "While files are listed, make a new file of what is typed, or open the
file when it is there."
  (let ((mlist (open-list view)))
    (if mlist
        (list-create mlist)
        :pass)))

(bind-key :minibuffer "Down" :special-next)
(bind-key :minibuffer "Up" :special-previous)
(bind-key :minibuffer "Return" :special-open)
(bind-key :minibuffer "C-Return" :minibuffer-create)

(defun connect-minibuffer-list-keys (source window)
  "Make the keys of the :MINIBUFFER keymap work in WINDOW for the view
that SOURCE stands for, while its list is shown. Keys that are not bound
there go on to the minibuffer, so that it can still be typed in."
  (connect-keys window
                (lambda (keyval state)
                  (let ((view (resolve-view source)))
                    (and (open-list view)
                         (run-key :minibuffer keyval state view))))))

(defmethod show-minibuffer-list ((view pane-view) kind &optional choices)
  (let ((mlist (pane-view-minibuffer-list view)))
    (when mlist
      (case kind
        (:directories
         (open-section mlist :directories))
        (:choices
         (setf (mlist-candidates mlist) choices)
         (open-section mlist :choices))))))

(defmethod hide-minibuffer-list ((view pane-view))
  (let ((mlist (pane-view-minibuffer-list view)))
    (when (and mlist (mlist-open-p mlist))
      (close-minibuffer-list mlist))))
