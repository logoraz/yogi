(defpackage :yogi/ui/gtk/terminal
  (:use :cl)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+policy-type-automatic+
                #:+policy-type-never+
                #:adjustment-page-size
                #:adjustment-upper
                #:adjustment-value
                #:connect
                #:make-scrolled-window
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-hadjustment
                #:scrolled-window-policy
                #:scrolled-window-vadjustment
                #:text-view-buffer
                #:widget-add-controller
                #:widget-add-css-class
                #:make-event-controller-focus
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-vexpand-p)
  (:import-from :yogi/core/buffer
                #:log-message
                #:text-buffer-path
                #:the-messages-buffer)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/files
                #:home-directory)
  (:import-from :yogi/core/kill
                #:current-kill
                #:kill-new
                #:kill-receive)
  (:import-from :yogi/core/rail
                #:scribe-basket-root)
  (:import-from :yogi/workbench/basket
                #:scribe-of)
  (:import-from :yogi/workbench/editor
                #:*clipboard-stale*
                #:use-clipboard)
  (:import-from :yogi/core/keymap
                #:chord-string)
  (:import-from :yogi/core/terminal
                #:+inverse+
                #:attr-background
                #:attr-flag-p
                #:terminal-cursor-col
                #:terminal-cursor-row
                #:terminal-dropped
                #:terminal-take-low
                #:terminal-feed
                #:terminal-line
                #:terminal-mode-p
                #:terminal-rows
                #:terminal-scrollback-count
                #:terminal-version
                #:tline-attrs
                #:tline-chars)
  (:import-from :yogi/core/terminal-keys
                #:key-string
                #:paste-string
                #:redo-string)
  (:import-from :yogi/core/terminal-session
                #:session-alive-p
                #:session-close
                #:session-resize
                #:session-status
                #:session-terminal
                #:session-current-directory
                #:session-problem
                #:session-shell
                #:session-program
                #:session-write
                #:start-session
                #:with-session-terminal)
  (:import-from :yogi/workbench/dock
                #:define-dock-tab)
  (:import-from :yogi/ui/gtk/instances
                #:*close-instance*
                #:*instance-changed*
                #:make-instances)
  (:import-from :yogi/workbench/faces
                #:nord-color)
  (:import-from :yogi/ui/gtk/buffer
                #:emit)
  (:import-from :yogi/ui/gtk/location
                #:claim-keys
                #:cycle-key-handler
                #:connect-keys)
  (:import-from :yogi/workbench/terminal
                #:attr-style)
  (:import-from :yogi/workbench/window
                #:frame-active
                #:pane-buffer
                #:pane-directory
                #:pane-editing-p
                #:pane-listing-p)
  (:export #:make-terminal-page)
  (:documentation "The page of the Terminal tab of the dock, drawn with GTK:
a text view that shows the screen of a terminal under the lines that have
scrolled off it, with the colors of the cells as tags, and the cursor as a
cell with the colors swapped. The text view takes care of scrolling and of
selecting text with the mouse, and the clipboard.

The shell is started when the page first knows how big it is, in the
directory of the active pane, and is told its size again as the page changes
size. The keys go to the shell, as a terminal of the kind xterm sends them,
except Control+Shift+C, which copies, Control+Shift+V and Shift+Insert, which
paste, and Control+C while text is selected, which copies. When the shell has
ended, Return starts another.

The text view is changed only where the screen is, from the line after the
last line that scrolled off: what has scrolled off is added once, and is
not made again."))

(in-package :yogi/ui/gtk/terminal)

;;; Code:

(defstruct (term-view (:conc-name tv-) (:copier nil))
  "The page of one terminal: its VIEW and SBUF, the SESSION once the shell
is started, the SIZE of the screen as a list of rows and columns, the LENGTHS
of the lines that scrolled off and are in the text, the number of lines that
DROPPED that the text was told of, the VERSION of the screen last shown, the
TAGS made for the attributes, whether a call to show the screen is
SCHEDULED, the LOCK for that, the FRAME, and the CELL, the size in pixels of
a cell, whether the page is FOCUSED, the CLOSER that ends the page, and what
a paste is waiting for: PASTING is true while the clipboard is read for the
shell, :RING when its text is to go on the kill ring too, and PASTED is the
text that came, with the PLACE, the directory the shell was last seen in,
and CHANGED, the function that tells the list of terminals that it moved, and
whether a call to FIT-SIZE is FITTING, with the MARGIN last set under the
text."
  view sbuf scroller session closer
  (pasting nil)
  (pasted '())
  (size nil)
  (lengths (make-array 0 :adjustable t :fill-pointer 0))
  (dropped 0)
  (version -1)
  (tags (make-hash-table))
  (scheduled nil)
  (lock (bt2:make-lock :name "terminal view"))
  frame
  (cell '(8.0d0 16.0d0))
  (syncing nil)
  (focused nil)
  (follow t)
  (place nil)
  (changed nil)
  (fitting nil)
  (margin 0))

(defconstant +minimum-rows+ 2 "The fewest lines the screen is made.")
(defconstant +minimum-cols+ 10 "The fewest cells a line of the screen has.")


;;; Tags

(defun make-tag (sbuf name properties)
  "Make a tag called NAME in SBUF with PROPERTIES, a list of a property name
and its value each, and return it."
  (let ((tag (gir:invoke ((gir:require-namespace "Gtk" "4.0") "TextTag" 'new)
                         name)))
    (loop :for (key value) :on properties :by #'cddr
          :do (setf (gir:property tag key) value))
    (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'add) tag)
    tag))

(defun attr-tag (tv attr)
  "Return the tag that shows text that has the attribute ATTR, made the
first time, or NIL for text that has no style."
  (let ((style (attr-style attr)))
    (when (some #'identity style)
      (multiple-value-bind (tag found) (gethash attr (tv-tags tv))
        (if found
            tag
            (setf (gethash attr (tv-tags tv))
                  (make-tag (tv-sbuf tv)
                            (format nil "cell-~D" attr)
                            (append
                             (and (getf style :foreground)
                                  (list "foreground" (getf style
                                                           :foreground)))
                             (and (getf style :background)
                                  (list "background" (getf style
                                                           :background)))
                             (and (getf style :bold) (list "weight" 700))
                             (and (getf style :italic) (list "style" 2))
                             (and (getf style :underline)
                                  (list "underline" 1))
                             (and (getf style :strike)
                                  (list "strikethrough" t))))))))))


;;; The screen as lines

(defun line-spec (line cursor-column)
  "Return what to show of LINE, a line of a terminal: its text, without the
blanks at the end that have no color of their own, and the runs of the
cells that have a style, as a list of (START END ATTRIBUTE) in the text. With
CURSOR-COLUMN, the text goes as far as the cell of the cursor, and the
column of the cursor in the text is the third value."
  (let* ((chars (tline-chars line))
         (attrs (tline-attrs line))
         (width (length chars))
         (last (loop :for index :from (1- width) :downto 0
                     :when (or (char/= (char chars index) #\Space)
                               (attr-background (aref attrs index))
                               (attr-flag-p (aref attrs index) +inverse+))
                       :return index
                     :finally (return -1)))
         (end (max (1+ last) (if cursor-column (1+ cursor-column) 0)))
         (end (min end width))
         (text (make-string-output-stream))
         (runs '())
         (position 0)
         (cursor nil))
    (loop :for index :from 0 :below end
          :do (when (eql index cursor-column)
                (setf cursor position))
              (let ((char (char chars index))
                    (attr (aref attrs index)))
                (unless (char= char (code-char 0))
                  (write-char char text)
                  (when (plusp attr)
                    (if (and runs (eql (third (first runs)) attr)
                             (eql (second (first runs)) position))
                        (setf (second (first runs)) (1+ position))
                        (push (list position (1+ position) attr) runs)))
                  (incf position))))
    (values (get-output-stream-string text) (nreverse runs) cursor)))

(defun take-snapshot (tv)
  "Return what the screen is, to be shown, or NIL when it is as it was: the
text and runs of the lines that scrolled off since the text was made, the
lines of the screen with where the cursor is, the number of lines of the
text to keep, the number of lines to drop from its start, and the number of
lines that scrolled off."
  (let ((session (tv-session tv)))
    (when session
      (with-session-terminal (terminal session)
        (let ((version (terminal-version terminal)))
          (unless (eql version (tv-version tv))
            (let* ((dropped (terminal-dropped terminal))
                   (drop (max 0 (- dropped (tv-dropped tv))))
                   (have (max 0 (- (length (tv-lengths tv)) drop)))
                   (count (terminal-scrollback-count terminal))
                   (low (terminal-take-low terminal))
                   (keep (min have count
                              (if low (max 0 (- low dropped)) count)))
                   (cursor-row (and (terminal-mode-p terminal
                                                      :cursor-visible)
                                    (terminal-cursor-row terminal)))
                   (cursor-col (terminal-cursor-col terminal)))
              (list :version version
                    :dropped dropped
                    :drop drop
                    :keep keep
                    :count count
                    :scrolled
                    (loop :for index :from keep :below count
                          :collect (multiple-value-list
                                    (line-spec (terminal-line terminal
                                                              index)
                                               nil)))
                    :screen
                    (loop :for row :from 0 :below (terminal-rows terminal)
                          :collect (multiple-value-list
                                    (line-spec
                                     (terminal-line terminal (+ count row))
                                     (and (eql row cursor-row)
                                          cursor-col))))))))))))


;;; Showing it

(defun offset-iter (tv offset)
  "Return the iterator of the text of TV at OFFSET."
  (nth-value 1 (gir:invoke ((tv-sbuf tv) 'get-iter-at-offset) offset)))

(defun delete-range (tv start end)
  "Take the text of TV from START up to END away."
  (when (< start end)
    (let ((sbuf (tv-sbuf tv)))
      (gir:invoke (sbuf 'delete) (offset-iter tv start)
                  (offset-iter tv end)))))

(defun char-count (tv)
  "Return the number of characters of the text of TV."
  (gir:invoke ((tv-sbuf tv) 'get-char-count)))

(defun ends-in-newline-p (tv end)
  "True when the last character of the text of TV, which has END
characters, is a line end. Only that character is read, not the text."
  (eql (char-code #\Newline)
       (gir:invoke ((offset-iter tv (1- end)) 'get-char))))

(defun lengths-before (tv count)
  "Return how many characters the first COUNT lines that scrolled off take
in the text of TV, with their line ends."
  (loop :for index :from 0 :below count
        :sum (aref (tv-lengths tv) index)))

(defun apply-specs (tv specs base)
  "Put the lines SPECS, each a list of the text, the runs and the place of
the cursor, at the end of the text of TV, which BASE characters long
before it, with the colors of the runs. Return the length of each line with
its end, as a list, and the place of the cursor, if it is in them."
  (let ((sbuf (tv-sbuf tv))
        (offset base)
        (lengths '())
        (cursor nil)
        (text (make-string-output-stream)))
    (loop :for (line runs here) :in specs
          :do (write-string line text)
              (write-char #\Newline text))
    (gir:invoke (sbuf 'insert) (offset-iter tv base)
                (get-output-stream-string text) -1)
    (loop :for (line runs here) :in specs
          :do (dolist (run runs)
                (destructuring-bind (start end attr) run
                  (let ((tag (attr-tag tv attr)))
                    (when tag
                      (gir:invoke (sbuf 'apply-tag) tag
                                  (offset-iter tv (+ offset start))
                                  (offset-iter tv (+ offset end)))))))
              (when here
                (setf cursor (+ offset here)))
              (push (1+ (length line)) lengths)
              (incf offset (1+ (length line))))
    (values (nreverse lengths) cursor)))

(defun mark-cursor (tv offset)
  "Show the cell at OFFSET of the text of TV as the cursor."
  (let ((sbuf (tv-sbuf tv))
        (tag (or (gethash :cursor (tv-tags tv))
                 (setf (gethash :cursor (tv-tags tv))
                       (make-tag (tv-sbuf tv) "terminal-cursor"
                                 (list "foreground" (nord-color :nord0)
                                       "background"
                                       (nord-color :nord4)))))))
    (when (< offset (char-count tv))
      (gir:invoke (sbuf 'apply-tag) tag (offset-iter tv offset)
                  (offset-iter tv (1+ offset))))
    (unless (tv-focused tv)
      (set-cursor-look tv nil))))

(defun set-cursor-look (tv focused)
  "Draw the cursor of TV as a filled cell when FOCUSED, and as an outline,
an underline and an overline, when the terminal does not have the focus,
as the terminal of VS Code does."
  (let ((tag (gethash :cursor (tv-tags tv))))
    (when tag
      (if focused
          (progn
            (setf (gir:property tag "underline") 0
                  (gir:property tag "overline") 0
                  (gir:property tag "foreground") (nord-color :nord0)
                  (gir:property tag "background") (nord-color :nord4)))
          (progn
            (setf (gir:property tag "background-set") nil
                  (gir:property tag "foreground") (nord-color :nord3)
                  (gir:property tag "underline") 1
                  (gir:property tag "underline-rgba-set") nil
                  (gir:property tag "overline") 1))))))

(defun show-snapshot (tv snapshot)
  "Change the text of TV to show SNAPSHOT."
  (destructuring-bind (&key version dropped drop keep scrolled screen
                         &allow-other-keys)
      snapshot
    (let ((lengths (tv-lengths tv))
          (sbuf (tv-sbuf tv)))
      (declare (ignorable sbuf))
      (setf (tv-syncing tv) t)
      (unwind-protect
           (progn
             (when (plusp drop)
               (let ((drop (min drop (length lengths))))
                 (delete-range tv 0 (lengths-before tv drop))
                 (replace lengths lengths :start2 drop)
                 (decf (fill-pointer lengths) drop)))
             (delete-range tv (lengths-before tv keep) (char-count tv))
             (setf (fill-pointer lengths) (min keep (length lengths)))
             (let ((base (char-count tv)))
               (let ((added (apply-specs tv scrolled base)))
                 (dolist (length added)
                   (vector-push-extend length lengths))
                 (incf base (reduce #'+ added)))
               ;; The last line of the screen has no line end.
               (multiple-value-bind (ignored cursor)
                   (apply-specs tv screen base)
                 (declare (ignore ignored))
                 (let ((end (char-count tv)))
                   (when (and (plusp end) (ends-in-newline-p tv end))
                     (delete-range tv (1- end) end)))
                 (when cursor
                   (mark-cursor tv cursor)))))
        (setf (tv-syncing tv) nil))
      (setf (tv-dropped tv) dropped
            (tv-version tv) version))))

(defun scroller-of (tv)
  "Return the scrolled window that has the text view of TV."
  (tv-scroller tv))

(defun note-directory (tv)
  "Tell the list of terminals when the shell of TV is in another directory
than when it was last looked at."
  (let ((session (tv-session tv)))
    (when (and session (tv-changed tv) (session-alive-p session))
      (let ((place (session-current-directory session)))
        (when (and place (not (equal place (tv-place tv))))
          (setf (tv-place tv) place)
          (funcall (tv-changed tv)))))))

(defun place-name (directory)
  "Return the name of the last directory of DIRECTORY, a string with a
slash at its end, as VS Code names a terminal: \"~\" for the home
directory, and \"/\" for the root."
  (let ((home (ignore-errors (home-directory))))
    (cond ((null directory) nil)
          ((and home (string= (string-right-trim "/" directory)
                              (string-right-trim "/" home)))
           "~")
          (t (let* ((trimmed (string-right-trim "/" directory))
                    (slash (position #\/ trimmed :from-end t)))
               (if (plusp (length trimmed))
                   (subseq trimmed (if slash (1+ slash) 0))
                   "/"))))))

(defun describe-terminal (tv)
  "Return the name of the shell of TV and the directory that it is in."
  (let ((session (tv-session tv)))
    (values (if (and session (plusp (length (session-shell session))))
                (session-shell session)
                "shell")
            (place-name (or (tv-place tv)
                            (and session
                                 (session-current-directory session)))))))

(defun sync (tv)
  "Show the screen of the terminal of TV, if it changed."
  (note-directory tv)
  (let ((snapshot (take-snapshot tv)))
    (when snapshot
      (show-snapshot tv snapshot))))

(defun follow-bottom (tv)
  "Keep the view of TV at the end of its text while it grows, until the
person scrolls up with the wheel, and again once the view is at the end.
Moves of the view that the new text causes itself are not the person's."
  (let ((adjustment (scrolled-window-vadjustment (tv-scroller tv)))
        (wheel (gir:invoke ((gir:require-namespace "Gtk" "4.0")
                            "EventControllerScroll" 'new)
                           1)))
    (connect adjustment "notify::upper"
             (lambda (adjustment pspec)
               (declare (ignore pspec))
               (when (tv-follow tv)
                 ;; A whole number of pixels, so the lines are drawn on
                 ;; the pixels and not between them.
                 (setf (adjustment-value adjustment)
                       (ffloor (- (adjustment-upper adjustment)
                                  (adjustment-page-size adjustment)))))))
    (connect adjustment "value-changed"
             (lambda (adjustment)
               (when (>= (+ (adjustment-value adjustment)
                            (adjustment-page-size adjustment)
                            24)
                         (adjustment-upper adjustment))
                 (setf (tv-follow tv) t))))
    (connect wheel "scroll"
             (lambda (controller dx dy)
               (declare (ignore controller dx))
               (when (minusp dy)
                 (setf (tv-follow tv) nil))
               nil))
    (widget-add-controller (tv-view tv) wheel)))

(defun request-sync (tv)
  "Have the thread of the window show the screen of TV soon, from
whichever thread it is asked."
  (bt2:with-lock-held ((tv-lock tv))
    (unless (tv-scheduled tv)
      (setf (tv-scheduled tv) t)
      (run-on-main
       (lambda ()
         (bt2:with-lock-held ((tv-lock tv))
           (setf (tv-scheduled tv) nil))
         (handler-case (sync tv)
           (error (condition)
             (log-message (the-messages-buffer)
                          (format nil "terminal: ~A" condition))))
         nil)))))


;;; The shell

(defun visited-directory (frame view)
  "Return the directory that a shell of FRAME starts in, as a string, or
NIL: the root of Scribe, the project, when it has one. Otherwise what the
pane VIEW is at: the directory it lists, or, when it shows a file, the
directory of the file."
  (let ((root (let ((scribe (scribe-of frame)))
                (and scribe (scribe-basket-root scribe)))))
    (cond (root root)
          ((pane-listing-p view)
           (directory-location (pane-directory view)))
          ((and (pane-editing-p view)
                (text-buffer-path (pane-buffer view)))
           (directory-namestring (text-buffer-path (pane-buffer view)))))))

(defun session-directory (tv)
  "Return the directory that the shell of TV starts in, as a string: the
root of Scribe, or, when it has none, the one that the active pane of its
window is at, or, when there is none that exists, the home directory."
  (or (ignore-errors
       (let* ((frame (tv-frame tv))
              (location (visited-directory frame (frame-active frame))))
         (and (stringp location)
              (probe-file location)
              location)))
      (home-directory)))

(defun session-listener (tv)
  "Return the function that is told what the shell of TV does."
  (lambda (session kind)
    (let ((closer (tv-closer tv)))
      (cond ((eq kind :problem)
             (let ((problem (session-problem session)))
               (run-on-main (lambda ()
                              (log-message (the-messages-buffer)
                                           (format nil "terminal: ~A"
                                                   problem))
                              nil))))
            ((and (eq kind :exit) closer)
             ;; The shell is done, as with exit; its page goes too.
             (run-on-main (lambda ()
                            (funcall closer)
                            nil)))
            (t
             (when (eq kind :exit)
               (with-session-terminal (terminal session)
                 (terminal-feed
                  terminal
                  (format nil "~C~C[process exited with status ~A; ~
Return starts another]~C~C"
                          #\Return #\Newline (session-status session)
                          #\Return #\Newline))))
             (request-sync tv))))))

(defun start-shell (tv)
  "Start a shell for TV, of the size it has, and show what it writes."
  (destructuring-bind (rows cols) (tv-size tv)
    (let ((old (tv-session tv)))
      (handler-case
          (setf (tv-session tv)
                (start-session :rows rows :cols cols
                               :directory (session-directory tv)
                               :listener (session-listener tv)
                               :terminal (and old (session-terminal old))))
        (error (condition)
          (log-message (the-messages-buffer)
                       (format nil "terminal: no shell was started: ~A"
                               condition)))))))

(defun line-pitch (tv)
  "Return the height in pixels that a line of the text view of TV really
takes, or NIL when it is not laid out yet. The view rounds the height of
a line to whole pixels, and that is not the height the layout of the font
tells on a screen with a scale, where it has a fraction."
  (let* ((view (tv-view tv))
         (start (nth-value 1 (gir:invoke ((tv-sbuf tv) 'get-start-iter)))))
    (multiple-value-bind (ignored top height)
        (gir:invoke (view 'get-line-yrange) start)
      (declare (ignore ignored top))
      (and (integerp height) (plusp height) height))))

(defun cell-size (tv)
  "Measure a cell of the font of the text view of TV, as the width and the
height in pixels. The height is the one that the lines of the view have,
or what the layout of the font tells, rounded as the view rounds it, while
the view is not laid out."
  (let* ((view (tv-view tv))
         (layout (gir:invoke (view 'create-pango-layout)
                             "0000000000000000000000000")))
    (multiple-value-bind (ignored width height)
        (gir:invoke (layout 'get-size))
      (declare (ignore ignored))
      (list (/ width 1024d0 25)
            (or (line-pitch tv)
                (max 1 (round height 1024)))))))

(defconstant +before-redraw+ 100
  "The priority of what is done once the window has laid out what it
shows, and before it draws it: just above that of the window's drawing.")

(defun schedule-fit (tv)
  "Have FIT-SIZE called for TV once the window is done laying out, and
before it draws, once for however many times this is asked before. The
size is told while the window allocates its widgets, and changing the text
view then, its margin or what it shows, makes GTK validate its lines in
the middle of that, which it does not survive."
  (unless (tv-fitting tv)
    (setf (tv-fitting tv) t)
    (glib:idle-add
     (lambda ()
       (setf (tv-fitting tv) nil)
       (handler-case (fit-size tv)
         (error (condition)
           (log-message (the-messages-buffer)
                        (format nil "terminal: ~A" condition))))
       nil)
     +before-redraw+)))

(defun fit-size (tv)
  "Find out how many lines of how many cells the page of TV has room for.
Start the shell the first time there is room, and tell it of a size that
changed."
  (let* ((scroller (scroller-of tv))
         (width (adjustment-page-size
                 (scrolled-window-hadjustment scroller)))
         (height (adjustment-page-size
                  (scrolled-window-vadjustment scroller))))
    (when (and (plusp width) (plusp height))
      (destructuring-bind (cell-width cell-height) (cell-size tv)
        (let* ((cols (max +minimum-cols+
                          (floor (- width 8) cell-width)))
               (rows (max +minimum-rows+
                          (floor height cell-height)))
               (spare (max 0 (floor (- height (* rows cell-height))))))
          ;; The blank under the last line takes what is left over, so
          ;; that no line is cut off at the top of the view.
          (unless (eql spare (tv-margin tv))
            (setf (tv-margin tv) spare
                  (gir:property (tv-view tv) "bottom-margin") spare))
          (unless (equal (tv-size tv) (list rows cols))
            (setf (tv-size tv) (list rows cols))
            (cond ((null (tv-session tv))
                   (start-shell tv))
                  ((session-alive-p (tv-session tv))
                   (session-resize (tv-session tv) rows cols))
                  (t (with-session-terminal (terminal (tv-session tv))
                       (yogi/core/terminal:terminal-resize terminal rows
                                                           cols))))
            (request-sync tv)))))))


;;; Keys

(defun mask-p (state bit keyword)
  "True when the modifiers STATE of a key, a number or a list of keywords,
have the modifier of BIT, which KEYWORD names."
  (if (integerp state)
      (logtest state bit)
      (and (member keyword state) t)))

(defun selection-p (tv)
  "True when some of the text of TV is selected."
  (gir:invoke ((tv-sbuf tv) 'get-has-selection)))

(defun copy-selection (tv)
  "Put the text that is selected on the clipboard."
  (emit (tv-view tv) "copy-clipboard"))

(defun write-paste (tv text)
  "Write TEXT to the shell of TV as a paste, with the marks round it when
the program in it asked for them."
  (let ((session (tv-session tv)))
    (when (and session (session-alive-p session))
      (session-write session
                     (paste-string
                      text
                      (with-session-terminal (terminal session)
                        (terminal-mode-p terminal :bracketed-paste)))))))

(defun finish-paste (tv)
  "Write to the shell of TV the text that the text view took from the
clipboard, and make the text of the view again from the screen. The text
goes on the kill ring too when the paste was asked for so."
  (let ((text (apply #'concatenate 'string (reverse (tv-pasted tv))))
        (ring (eq (tv-pasting tv) :ring)))
    (setf (tv-pasting tv) nil
          (tv-pasted tv) '())
    (when (plusp (length text))
      (write-paste tv text)
      (when ring
        (kill-receive text)))
    ;; What was pasted into the text is not the screen.
    (setf (tv-version tv) -1
          (tv-dropped tv) 0)
    (delete-range tv 0 (char-count tv))
    (setf (fill-pointer (tv-lengths tv)) 0)
    (request-sync tv)))

(defun watch-paste (tv)
  "Take the text that the text view of TV is given while a paste is asked
for. The clipboard is read after the paste is asked for, so it comes later,
and is dealt with then, when the toolkit is done with it."
  (connect (tv-sbuf tv) "insert-text"
           (lambda (sbuf location text length)
             (declare (ignore sbuf location length))
             (when (and (tv-pasting tv) (not (tv-syncing tv)))
               (when (null (tv-pasted tv))
                 (glib:idle-add (lambda ()
                                  (finish-paste tv)
                                  nil)))
               (push text (tv-pasted tv))))))

(defun paste-clipboard (tv &optional ring)
  "Ask for what is on the clipboard to be written to the shell of TV, as
a paste, and on the kill ring too when RING is true. The text view only
pastes into itself, so it is made to for a moment, and WATCH-PASTE takes
what it is given, which may be after this returns."
  (let ((view (tv-view tv)))
    (setf (tv-pasting tv) (if ring :ring t)
          (tv-pasted tv) '())
    (setf (gir:property view "editable") t)
    (unwind-protect (emit view "paste-clipboard")
      (setf (gir:property view "editable") nil))))

(defun yank-in-terminal (tv)
  "Write the newest entry of the kill ring to the shell of TV, as a paste,
or, when another program put something on the clipboard since, that."
  (use-clipboard (tv-view tv))
  (let ((kill (and (not *clipboard-stale*) (current-kill 0))))
    (cond (kill
           (write-paste tv kill))
          (t
           (setf *clipboard-stale* nil)
           (paste-clipboard tv t)))))

(defun copy-to-kill-ring (tv)
  "Put the text that is selected in TV on the kill ring, and so on the
clipboard."
  (let ((sbuf (tv-sbuf tv)))
    (multiple-value-bind (selected start end)
        (gir:invoke (sbuf 'get-selection-bounds))
      (when selected
        (use-clipboard (tv-view tv))
        (kill-new (gir:invoke (sbuf 'get-text) start end nil))
        ;; As in Emacs, the region is let go once it is copied.
        (gir:invoke (sbuf 'place-cursor) end)))))

(defun redo-in-shell (session)
  "Write to the program of SESSION what makes it redo, when the program
that has the terminal is one that has a redo, and return true then."
  (let ((text (redo-string (session-program session))))
    (when text
      (session-write session text)
      t)))

(defun typed-character (keyval state)
  "Return the character that the key with KEYVAL types, when it types one
that is not an ASCII character and no Control or Alt is held, else NIL."
  (when (and (> keyval 255)
             (not (mask-p state 4 :control-mask))
             (not (mask-p state 8 :alt-mask)))
    (let ((code (ignore-errors
                 (cffi:foreign-funcall "gdk_keyval_to_unicode"
                                       :uint keyval :uint32))))
      (and code (plusp code) (>= code 32) (code-char code)))))

(defun handle-key (tv keyval state)
  "Do what the key with KEYVAL and STATE means in the page of TV, and return
true when it is used up."
  (let* ((session (tv-session tv))
         (chord (chord-string keyval state))
         (shift (mask-p state 1 :shift-mask))
         (control (mask-p state 4 :control-mask))
         (name (and chord (gir:invoke ((gir:require-namespace "Gdk" "4.0")
                                       "keyval_name")
                                      keyval))))
    (cond
      ((and control shift name (member name '("C" "c") :test #'string=))
       (copy-selection tv)
       t)
      ((or (and control shift name (member name '("V" "v")
                                           :test #'string=))
           (and shift (equal chord "Insert")))
       (paste-clipboard tv)
       t)
      ((and (equal chord "C-c") (selection-p tv))
       (copy-selection tv)
       t)
      ((and (equal chord "M-w") (selection-p tv))
       (copy-to-kill-ring tv)
       t)
      ((or (null session) (not (session-alive-p session)))
       (when (and session (equal chord "Return"))
         (start-shell tv))
       (and chord t))
      ((equal chord "C-y")
       (yank-in-terminal tv)
       t)
      ((and (equal chord "C-?") (redo-in-shell session))
       t)
      ((typed-character keyval state)
       (session-write session (string (typed-character keyval state)))
       t)
      (chord
       (let ((text (key-string chord
                               :application-cursor
                               (with-session-terminal (terminal session)
                                 (terminal-mode-p terminal
                                                  :application-cursor)))))
         (when text
           (session-write session text)
           t))))))


;;; The page

(defun make-page (frame &optional group)
  "Return the page of one terminal for the window of FRAME: a shell, in the
directory of its active pane, with its screen. GROUP, a group that the
terminal is to be added to, is not looked at yet, as there is one. The
other values are the group it is listed under, the function that ends it,
the widget that has the keyboard, and a function that says what the
terminal is called and where it is."
  (declare (ignore group))
  (let* ((view (make-text-view))
         (scroller (make-scrolled-window))
         (tv (make-term-view :view view :sbuf (text-view-buffer view)
                             :scroller scroller :frame frame
                             :closer *close-instance*
                             :changed *instance-changed*)))
    (watch-paste tv)
    (setf (gir:property view "monospace") t
          (gir:property view "editable") nil
          (gir:property view "cursor-visible") nil
          (gir:property view "wrap-mode") 0
          (gir:property view "left-margin") 4
          (gir:property view "right-margin") 4
          (gir:property view "top-margin") 0
          (gir:property view "bottom-margin") 0
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-policy scroller)
          (list +policy-type-never+ +policy-type-automatic+)
          (scrolled-window-child scroller) view)
    (widget-add-css-class view "dock-text")
    (widget-add-css-class scroller "dock-page")
    (dolist (adjustment (list (scrolled-window-hadjustment scroller)
                              (scrolled-window-vadjustment scroller)))
      (connect adjustment "notify::page-size"
               (lambda (adjustment pspec)
                 (declare (ignore adjustment pspec))
                 (schedule-fit tv))))
    (connect view "map"
             (lambda (view)
               (declare (ignore view))
               (glib:idle-add (lambda ()
                                (widget-grab-focus (tv-view tv))
                                nil))))
    (follow-bottom tv)
    (let ((focus (make-event-controller-focus)))
      (connect focus "enter"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf (tv-focused tv) t)
                 (set-cursor-look tv t)))
      (connect focus "leave"
               (lambda (controller)
                 (declare (ignore controller))
                 (setf (tv-focused tv) nil)
                 (set-cursor-look tv nil)))
      (widget-add-controller view focus))
    (claim-keys view)
    (let ((cycle (cycle-key-handler
                  view frame
                  (lambda ()
                    (when (and (tv-session tv)
                               (session-alive-p (tv-session tv)))
                      (session-write (tv-session tv)
                                     (string (code-char 24))))))))
      (connect-keys view (lambda (keyval state)
                           (or (funcall cycle keyval state)
                               (handle-key tv keyval state)))
                    :owned nil))
    (values scroller "shell"
            (lambda ()
              (when (tv-session tv)
                (session-close (tv-session tv))))
            view
            (lambda () (describe-terminal tv)))))

(defun make-terminal-page (frame)
  "Return the page of the Terminal tab for FRAME: its terminals, in a list,
with one of them made, or NIL, with the reason in the messages, when it
cannot be made."
  (make-instances frame #'make-page "Terminal" "No terminal is running."
                  :groups (constantly '("shell"))))

(define-dock-tab :terminal "Terminal" :widget #'make-terminal-page
  :note "No terminal is running.")
