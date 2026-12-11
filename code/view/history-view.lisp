(defpackage :yogi/view/history-view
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
                #:make-button
                #:make-label
                #:make-list-box
                #:make-popover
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
  (:import-from :yogi/base/browser
                #:browser-history
                #:go-to-place)
  (:import-from :yogi/base/fuzzy
                #:fuzzy-filter)
  (:import-from :yogi/base/history
                #:history-current
                #:history-outline
                #:node-children
                #:node-parent
                #:node-path)
  (:import-from :yogi/base/keymap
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
  (:import-from :yogi/base/paths
                #:home-directory)
  (:import-from :yogi/view/browser-view
                #:act
                #:browser-view-browser
                #:browser-view-frame
                #:browser-view-history-popup
                #:browser-view-location-entry
                #:browser-view-pill
                #:resolve-view)
  (:import-from :yogi/view/location
                #:connect-keys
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
           #:make-history-button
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

(in-package :yogi/view/history-view)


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
                                        (place-text (node-path node))))))
    (when positions
      (setf (label-markup label)
            (match-markup (node-path node) positions)))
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

(defparameter *modal-keymaps* '(:prompt :location-entry :basket :history)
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
the one visited last at the top, a branch of them set in from the place
it left, or, when QUERY is not empty, the places it fuzzy matches, the
best match first, each once. Return the places as a vector, in the order
of the rows."
  (let* ((outline (history-outline history))
         (lanes (history-lanes outline))
         (outline (reverse outline))
         (query (expand-query query)))
    (list-box-remove-all list-box)
    (if (string= query "")
        (dolist (item outline)
          (let* ((node (cdr item))
                 (parent (node-parent node)))
            (list-box-append list-box
                             (make-place-label
                              (gethash node lanes)
                              (and parent (/= (gethash node lanes)
                                              (gethash parent lanes)))
                              node
                              (eq node (history-current history))))))
        (let ((found (fuzzy-filter
                      query
                      (remove-duplicates (mapcar #'cdr outline)
                                         :key #'node-path
                                         :test #'string=
                                         :from-end t)
                      :key #'node-path)))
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

(defstruct (popup (:copier nil))
  "The history shown under the address bar of a VIEW: the POPOVER, with
the LIST-BOX in the SCROLLER, which the BUTTON opens, and the PLACES, a
vector, in the order of the rows. The BASE is the text of the address bar
when the history opened, and the QUERY the text the places are for,
which is empty while the text is still the base, or NIL when there is
none yet. MODE is :HISTORY, when the places are history nodes, or
:COMMANDS, when text that starts with > has made them the names of
commands."
  (view nil :read-only t)
  (button nil)
  (popover nil :read-only t)
  (scroller nil)
  (list-box nil :read-only t)
  (places #() :type vector)
  (base "" :type string)
  (query nil)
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
history, all of them while the text is still what it was when the
history opened, else the ones it fuzzy matches. The first match is
chosen, or the current place when all are shown."
  (let* ((text (address-text popup))
         (mode (if (commands-text-p text) :commands :history))
         (query (cond ((eq mode :commands) (palette-query text))
                      ((string= text (popup-base popup)) "")
                      (t text))))
    (unless (and (eq mode (popup-mode popup))
                 (equal query (popup-query popup)))
      (let* ((view (popup-view popup))
             (history (browser-history (browser-view-browser view))))
        (setf (widget-margin-bottom (popup-list-box popup)) 0
              (popup-mode popup) mode
              (popup-query popup) query
              (popup-places popup)
              (if (eq mode :commands)
                  (fill-commands (popup-list-box popup) query)
                  (fill-history history (popup-list-box popup) query)))
        (if (eq mode :history)
            (widget-add-css-class (popup-button popup) "history-active")
            (widget-remove-css-class (popup-button popup)
                                     "history-active"))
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
         (history (browser-history (browser-view-browser view))))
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

(defun go-to-row (popup index)
  "Close the list of POPUP and go to the place of its row at INDEX, or,
when it lists commands, run the command of the row, for what it is for."
  (let ((place (aref (popup-places popup) index))
        (view (popup-view popup)))
    (close-history popup)
    (if (eq (popup-mode popup) :commands)
        (progn
          (run-command :stop-typing view)
          (note-command-run place)
          (run-command place (if (eq (command-context place) :frame)
                                 (browser-view-frame view)
                                 view)))
        (act view (lambda ()
                    (go-to-place (browser-view-browser view) place))))))

(define-command :show-history (view)
  "Show the history under the address bar, to choose a place from."
  (let ((popup (browser-view-history-popup view)))
    (when (and popup (not (popup-open-p popup)))
      (open-history popup))))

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

(defun make-history-button (view)
  "Return a button for the address bar of VIEW that shows the history of
its browser under the bar, and hides it again. The list is made again
each time it is shown, with the current place chosen. A click on a place
goes there."
  (let* ((button (make-button :icon-name "yogi-history-symbolic"))
         (popover (make-popover))
         (list-box (make-list-box))
         (scroller (make-scrolled-window))
         (popup (make-popup :view view :button button :popover popover
                            :scroller scroller :list-box list-box)))
    (widget-add-css-class list-box "history-list")
    (widget-add-css-class popover "history-panel")
    (widget-add-css-class button "flat")
    (widget-add-css-class button "history-button")
    (setf (widget-tooltip-text button) "History (Tab in the address bar)"
          (list-box-selection-mode list-box) +selection-mode-single+
          (scrolled-window-min-content-height scroller) 200
          (scrolled-window-max-content-height scroller) 360
          (scrolled-window-propagate-natural-height-p scroller) t
          (scrolled-window-child scroller) list-box
          (popover-child popover) scroller
          (popover-has-arrow-p popover) nil
          (widget-parent popover) (browser-view-pill view)
          (browser-view-history-popup view) popup)
    (setf (gir:property popover "autohide") nil)
    (connect popover "closed"
             (lambda (popover)
               (declare (ignore popover))
               (widget-remove-css-class button "history-active")))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when (< (list-box-row-index row)
                        (length (popup-places popup)))
                 (go-to-row popup (list-box-row-index row)))))
    (connect button "clicked"
             (lambda (button)
               (declare (ignore button))
               (run-command :toggle-history view)))
    (connect (browser-view-location-entry view) "changed"
             (lambda (entry)
               (declare (ignore entry))
               (cond ((popup-open-p popup)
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
