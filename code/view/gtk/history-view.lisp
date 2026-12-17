(defpackage :yogi/view/gtk/history-view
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
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:act-load
                #:browser-view-baskets
                #:browser-view-directory
                #:browser-view-frame
                #:browser-view-history-popup
                #:browser-view-location-entry
                #:browser-view-pill
                #:resolve-view)
  (:import-from :yogi/view/gtk/listing
                #:make-icon-size-controls)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:setting-bar-p
                #:start-typing)
  (:export #:*long-place*
           #:commands-text-p
           #:palette-query
           #:palette-commands
           #:palette-order
           #:expand-query
           #:match-markup
           #:place-text
           #:history-lanes
           #:favorite-items
           #:favorite-text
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

(in-package :yogi/view/gtk/history-view)


;;; Code:

(defparameter *long-place* 40
  "The length from which a place in the history is written with ~ for the
home directory, as a place shorter than that is written in full.")

(defun place-text (path)
  "Return PATH as it is shown in the history: in full, but when it is
longer than *LONG-PLACE*, with the home directory written as ~."
  (let* ((home (home-directory))
         (end (length home)))
    (cond ((<= (length path) *long-place*) path)
          ((string= path home) "~")
          ((and (string/= home "/")
                (> (length path) end)
                (string= home path :end2 end)
                (char= (char path end) #\/))
           (concatenate 'string "~" (subseq path end)))
          (t path))))

(defun history-lanes (outline)
  "Return a hash table of the lane of each place in OUTLINE, the pairs of
depth and place of HISTORY-OUTLINE. The way the first visits went is one
lane, and each branch that was taken from a place instead of going on is
a lane to the right of it."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (item outline table)
      (let* ((node (cdr item))
             (parent (node-parent node)))
        (setf (gethash node table)
              (if parent
                  (+ (gethash parent table)
                     (if (eq node (first (node-children parent))) 0 1))
                  0))))))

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

(defun commands-text-p (text)
  "True when TEXT, what is typed in the address bar, asks for a command:
it starts with >."
  (and (plusp (length text))
       (char= (char text 0) #\>)))

(defun palette-query (text)
  "Return what is asked for in TEXT, which COMMANDS-TEXT-P holds for: what
follows the >, without the spaces around it."
  (string-trim " " (subseq text 1)))

(defparameter *modal-keymaps*
  '(:prompt :location-entry :basket :shelf-list :history :editor :lisp
    :auto-fill :search :search-list :search-panel :search-panel-list)
  "The keymaps of keys that only mean something while one thing is being
done, such as answering a question. Their commands are not for the
palette.")

(defun palette-commands ()
  "Return the names of the commands the palette lists, sorted: the ones
for a view or a frame, which a key of a part of the window, such as a
question being asked, is not the only way to."
  (remove-if-not
   (lambda (name)
     (and (member (command-context name) '(:view :frame))
          (notany (lambda (keymap) (member keymap *modal-keymaps*))
                  (command-keymaps name))))
   (command-names)))

(defun palette-order (names &optional (recent *recent-commands*)
                                       (count #'command-count))
  "Return NAMES with the ones that were run first, the one that COUNT,
a function, says was run most often first, and the one in RECENT, a list
with the last one first, that was run later first among equals. The
others follow in their order."
  (let ((used (remove-if-not (lambda (name) (member name names))
                             recent)))
    (append (stable-sort (copy-list used) #'> :key count)
            (remove-if (lambda (name) (member name used)) names))))

(defun command-text (name)
  "Return the name of the command NAME as the palette shows it: in small
letters, without the colon."
  (string-downcase (symbol-name name)))

(defun first-sentence (text)
  "Return the first sentence of TEXT, on one line."
  (let ((end (or (search ". " text) (position #\Newline text))))
    (substitute #\Space #\Newline
                (string-right-trim "." (subseq text 0 end)))))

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

(defun expand-query (query)
  "Return QUERY with a ~ at its start, for the home directory, written
out."
  (if (and (plusp (length query))
           (char= (char query 0) #\~)
           (or (= (length query) 1) (char= (char query 1) #\/)))
      (concatenate 'string (home-directory) (subseq query 1))
      query))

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

(defun favorite-items (baskets)
  "Return the items of BASKETS that the list of favorites shows: those of
the baskets that are not drives, in the order of the baskets."
  (loop :for basket :in baskets
        :unless (basket-ejectable-p basket)
          :append (basket-items basket)))

(defun favorite-text (item)
  "Return the text a query is matched against for the favorite ITEM: its
name and its path, so either finds it."
  (format nil "~A ~A" (item-name item) (item-path item)))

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

(defstruct (popup (:copier nil))
  "The history shown under the address bar of a VIEW: the POPOVER, with
the LIST-BOX in the SCROLLER, which the BUTTON opens, and the PLACES, a
vector, in the order of the rows. The BASE is the text of the address bar
when the history opened, and the QUERY the text the places are for,
which is empty while the text is still the base, or NIL when there is
none yet. SECTION is what the button asked to be listed, :HISTORY or
:FAVORITES, and MODE what is listed now: that, or :COMMANDS, when text that
starts with > has made them the names of commands. The PLACES are history
nodes, items of favorites, or names of commands, as MODE says."
  (view nil :read-only t)
  (button nil)
  (popover nil :read-only t)
  (scroller nil)
  (list-box nil :read-only t)
  (places #() :type vector)
  (base "" :type string)
  (query nil)
  (section :history)
  (mode :history))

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
                      ((string= text (popup-base popup)) "")
                      (t text))))
    (unless (and (eq mode (popup-mode popup))
                 (equal query (popup-query popup)))
      (let* ((view (popup-view popup))
             (history (directory-history (browser-view-directory view))))
        (setf (widget-margin-bottom (popup-list-box popup)) 0
              (popup-mode popup) mode
              (popup-query popup) query
              (popup-places popup)
              (ecase mode
                (:commands
                 (fill-commands (popup-list-box popup) query))
                (:favorites
                 (fill-favorites (browser-view-baskets view)
                                 (popup-list-box popup) query))
                (:history
                 (fill-history history (popup-list-box popup) query))))
        (widget-add-css-class (popup-button popup) "controls-active")
        (choose-row popup
                    (if (and (eq mode :history) (string= query ""))
                        (or (position (history-current history)
                                      (popup-places popup))
                            0)
                        0)
                    nil)
        (setf (adjustment-value (scrolled-window-vadjustment
                                 (popup-scroller popup)))
              0d0)))))

(defun open-history (popup)
  "Show the list under the address bar of the view of POPUP, as wide as
the bar: the history, with the current place chosen, or the commands, if
the text starts with >. From then on, what is typed in the address bar
picks what is shown."
  (let* ((view (popup-view popup))
         (history (directory-history (browser-view-directory view))))
    (setf (scrolled-window-min-content-width (popup-scroller popup))
          (max 200 (- (widget-allocated-width (browser-view-pill view))
                      16))
          (popup-base popup) (address-text popup)
          (popup-query popup) nil)
    (refresh-history popup)
    (unless (eq (popup-mode popup) :commands)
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
    (close-history popup)
    (ecase (popup-mode popup)
      (:commands
       (run-command :stop-typing view)
       (note-command-run place)
       (run-command place (if (eq (command-context place) :frame)
                              (browser-view-frame view)
                              view)))
      (:favorites
       (run-command :stop-typing view)
       (act-load view (item-path place)
                 (lambda ()
                   (navigate (browser-view-directory view)
                             (item-path place)))))
      (:history
       (act-load view (node-value place)
                 (lambda ()
                   (go-to-place (browser-view-directory view) place)))))))

(define-command :show-history (view)
  "Show the history under the address bar, to choose a place from."
  (let ((popup (browser-view-history-popup view)))
    (when (and popup
               (not (and (popup-open-p popup)
                         (eq (popup-section popup) :history))))
      (open-section popup :history))))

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
  (choose-row popup (let ((index (chosen-index popup)))
                      (if index (1+ index) 0))))

(define-command :history-previous (popup)
  "Choose the place above the chosen one."
  (choose-row popup (let ((index (chosen-index popup)))
                      (if index (1- index) 0))))

(define-command :history-jump (popup)
  "Go to the chosen place."
  (let ((index (chosen-index popup)))
    (if index
        (go-to-row popup index)
        :pass)))

(define-command :history-close (popup)
  "Hide the list, and give up what was typed if it was a command."
  (close-history popup)
  (when (eq (popup-mode popup) :commands)
    (run-command :stop-typing (popup-view popup))))

(bind-key :history "Tab" :history-next)
(bind-key :history "C-n" :history-next)
(bind-key :history "Down" :history-next)
(bind-key :history "C-p" :history-previous)
(bind-key :history "Up" :history-previous)
(bind-key :history "Return" :history-jump)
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

(defun make-controls-menu (view button)
  "Return the panel that BUTTON opens, as the icon of a site opens one in
a browser: a row for each thing the address bar can list. Favorites and
History list their places under the address bar, and Commands starts the
palette. The panel belongs to BUTTON, of VIEW."
  (let ((popover (make-popover))
        (box (make-box :orientation +orientation-vertical+ :spacing 2)))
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

(defun make-controls-button (view)
  "Return the button at the start of the address bar of VIEW, which opens
a panel to choose what to list under the bar: the favorites, the history
of its browser, or the commands. The list is made again each time it is
shown, with the current place chosen in the history, and a click on a
place goes there. Tab or Control+L, in the bar, show the history at once."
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
          menu (make-controls-menu view button))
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
