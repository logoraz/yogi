(defpackage :yogi/ui/gtk/terminal
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :yogi/core/process
                #:run-on-main)
  (:import-from :gtk
                #:connect
                #:widget-grab-focus)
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
  (:import-from :yogi/workbench/basket
                #:scribe-of)
  (:import-from :yogi/workbench/editor
                #:*clipboard-stale*
                #:use-clipboard)
  (:import-from :yogi/core/keymap
                #:chord-string)
  (:import-from :yogi/core/terminal
                #:terminal-cursor-col
                #:terminal-cursor-row
                #:terminal-dropped
                #:terminal-take-low
                #:terminal-feed
                #:terminal-line
                #:terminal-line-count
                #:terminal-mode-p
                #:terminal-resize
                #:terminal-scrollback-count
                #:terminal-text
                #:terminal-version
                #:terminal-word-bounds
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
  (:import-from :yogi/ui/gtk/cellview
                #:cell-view-area
                #:cell-view-clear-selection
                #:cell-view-copy
                #:cell-view-has-selection-p
                #:cell-view-read-clipboard
                #:cell-view-refresh
                #:cell-view-selected-text
                #:cell-view-widget
                #:make-cell-view)
  (:import-from :yogi/ui/gtk/instances
                #:*close-instance*
                #:*instance-changed*
                #:make-instances)
  (:import-from :yogi/workbench/terminal
                #:attr-style)
  (:import-from :yogi/workbench/pane
                #:pane-buffer
                #:pane-directory
                #:pane-editing-p
                #:pane-listing-p)
  (:import-from :yogi/ui/gtk/keys
                #:claim-keys
                #:cycle-key-handler
                #:connect-keys)
  (:import-from :yogi/workbench/frame
                #:frame-active
                #:frame-layout)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket-root)
  (:export #:make-terminal-page)
  (:documentation "The page of the Terminal tab of the dock, drawn with GTK:
a view of cells, from CELLVIEW, that shows the screen of a terminal under the
lines that have scrolled off it, with the colors of the cells, and the cursor
as a cell with the colors swapped. The view draws only the lines that are in
view, takes care of scrolling and of selecting text with the mouse, and is
asked for what is on the clipboard.

The shell is started when the page first knows how big it is, in the
directory of the active pane, and is told its size again as the page changes
size. The keys go to the shell, as a terminal of the kind xterm sends them,
except Control+Shift+C, which copies, Control+Shift+V and Shift+Insert, which
paste, and Control+C while text is selected, which copies. When the shell has
ended, Return starts another.

What the view shows is fetched from the terminal, copied, a screenful at a
time, each time the terminal changed, once for however many changes there
were before the window draws."))

(in-package :yogi/ui/gtk/terminal)

;;; Code:

(defstruct (term-view (:conc-name tv-) (:copier nil))
  "The page of one terminal: its cell view CELLS, the SESSION once the shell
is started, the SIZE of the screen as a list of rows and columns, the VERSION
of the screen last shown, whether a call to show the screen is SCHEDULED,
the LOCK for that, the FRAME, the CLOSER that ends the page, the PLACE, the
directory the shell was last seen in, and CHANGED, the function that tells
the list of terminals that it moved."
  cells session closer
  (size nil)
  (version -1)
  (scheduled nil)
  (lock (bt2:make-lock :name "terminal view"))
  frame
  (place nil)
  (changed nil))


;;; The screen as lines

(defun fetch-lines (tv chooser rows)
  "Return what the view of TV shows, copied from the terminal: the number of
lines it has, the number that were dropped from its start, the lines in view
as conses of their characters and attributes, the place of the cursor as a
cons of a line and a cell or NIL, and the first line in view. CHOOSER is
called with the number of lines and of those dropped to say which line is
first, and ROWS lines are taken from it."
  (let ((session (tv-session tv)))
    (if (null session)
        (values 0 0 '() nil 0)
        (with-session-terminal (terminal session)
          (let* ((total (terminal-line-count terminal))
                 (dropped (terminal-dropped terminal))
                 (first (funcall chooser total dropped))
                 (cursor (and (terminal-mode-p terminal :cursor-visible)
                              (cons (+ (terminal-scrollback-count terminal)
                                       (terminal-cursor-row terminal))
                                    (terminal-cursor-col terminal)))))
            (terminal-take-low terminal)
            (setf (tv-version tv) (terminal-version terminal))
            (values total dropped
                    (loop :for index :from first
                            :below (min total (+ first rows))
                          :for line := (terminal-line terminal index)
                          :collect (cons (copy-seq (tline-chars line))
                                         (copy-seq (tline-attrs line))))
                    cursor first))))))

(defun selected-text (tv from-line from-col to-line to-col)
  "Return the text of the terminal of TV between the two cells."
  (let ((session (tv-session tv)))
    (when session
      (with-session-terminal (terminal session)
        (terminal-text terminal from-line from-col to-line to-col)))))

(defun word-at (tv line column)
  "Return the first cell and the one after the last of the word of the
terminal of TV at the cell COLUMN of LINE."
  (let ((session (tv-session tv)))
    (when session
      (with-session-terminal (terminal session)
        (terminal-word-bounds terminal line column)))))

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
  (let ((session (tv-session tv)))
    (when session
      (let ((version (with-session-terminal (terminal session)
                       (terminal-version terminal))))
        (unless (eql version (tv-version tv))
          (cell-view-refresh (tv-cells tv)))))))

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
NIL, as the view of the rail that is laid out gives it, not as the
contexts do: what the pane VIEW, the focused one, lists, when it lists a
directory; else the root of Scribe, the project, while the view is Scribe
or Yogit, which go as a pair, and it has one; else the directory of the
file that VIEW shows."
  (let ((root (and (member (frame-layout frame) '("scribe" "yogit")
                           :test #'equal)
                   (let ((scribe (scribe-of frame)))
                     (and scribe (scribe-basket-root scribe))))))
    (cond ((pane-listing-p view)
           (directory-location (pane-directory view)))
          (root root)
          ((and (pane-editing-p view)
                (text-buffer-path (pane-buffer view)))
           (directory-namestring (text-buffer-path (pane-buffer view)))))))

(defun session-directory (tv)
  "Return the directory that the shell of TV starts in, as a string: the
one that VISITED-DIRECTORY gives for the active pane of its window, or,
when there is none that exists, the home directory."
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

(defun resize-terminal (tv rows cols)
  "Make the terminal of TV ROWS lines of COLS cells: start the shell the
first time there is room, and tell it of a size that changed."
  (setf (tv-size tv) (list rows cols))
  (cond ((null (tv-session tv))
         (start-shell tv))
        ((session-alive-p (tv-session tv))
         (session-resize (tv-session tv) rows cols))
        (t (with-session-terminal (terminal (tv-session tv))
             (terminal-resize terminal rows cols))))
  (request-sync tv))

;;; Keys

(defun mask-p (state bit keyword)
  "True when the modifiers STATE of a key, a number or a list of keywords,
have the modifier of BIT, which KEYWORD names."
  (if (integerp state)
      (logtest state bit)
      (and (member keyword state) t)))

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

(defun paste-clipboard (tv &optional ring)
  "Ask for what is on the clipboard to be written to the shell of TV, as
a paste, and on the kill ring too when RING is true. It is written when the
clipboard has given it, which may be after this returns."
  (cell-view-read-clipboard
   (tv-cells tv)
   (lambda (text)
     (when (and text (plusp (length text)))
       (write-paste tv text)
       (when ring
         (kill-receive text))))))

(defun yank-in-terminal (tv)
  "Write the newest entry of the kill ring to the shell of TV, as a paste,
or, when another program put something on the clipboard since, that."
  (use-clipboard (cell-view-area (tv-cells tv)))
  (let ((kill (and (not *clipboard-stale*) (current-kill 0))))
    (cond (kill
           (write-paste tv kill))
          (t
           (setf *clipboard-stale* nil)
           (paste-clipboard tv t)))))

(defun copy-to-kill-ring (tv)
  "Put the text that is selected in TV on the kill ring, and so on the
clipboard."
  (let* ((cells (tv-cells tv))
         (text (cell-view-selected-text cells)))
    (when text
      (use-clipboard (cell-view-area cells))
      (kill-new text)
      ;; As in Emacs, the region is let go once it is copied.
      (cell-view-clear-selection cells))))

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
       (cell-view-copy (tv-cells tv))
       t)
      ((or (and control shift name (member name '("V" "v")
                                           :test #'string=))
           (and shift (equal chord "Insert")))
       (paste-clipboard tv)
       t)
      ((and (equal chord "C-c") (cell-view-has-selection-p (tv-cells tv)))
       (cell-view-copy (tv-cells tv))
       t)
      ((and (equal chord "M-w") (cell-view-has-selection-p (tv-cells tv)))
       (copy-to-kill-ring tv)
       t)
      ((and (equal chord "C-g") (cell-view-has-selection-p (tv-cells tv)))
       (cell-view-clear-selection (tv-cells tv))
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
  (let* ((tv (make-term-view :frame frame
                             :closer *close-instance*
                             :changed *instance-changed*))
         (cells (make-cell-view
                 :fetch (lambda (chooser rows)
                          (fetch-lines tv chooser rows))
                 :style #'attr-style
                 :text (lambda (line col to-line to-col)
                         (selected-text tv line col to-line to-col))
                 :words (lambda (line column)
                          (word-at tv line column))
                 :on-resize (lambda (rows cols)
                              (resize-terminal tv rows cols))))
         (area (cell-view-area cells)))
    (setf (tv-cells tv) cells)
    (connect area "map"
             (lambda (area)
               (glib:idle-add (lambda ()
                                (widget-grab-focus area)
                                nil))))
    (claim-keys area)
    (let ((cycle (cycle-key-handler
                  area frame
                  (lambda ()
                    (when (and (tv-session tv)
                               (session-alive-p (tv-session tv)))
                      (session-write (tv-session tv)
                                     (string (code-char 24))))))))
      (connect-keys area (lambda (keyval state)
                           (or (funcall cycle keyval state)
                               (handle-key tv keyval state)))
                    :owned nil))
    (values (cell-view-widget cells) "shell"
            (lambda ()
              (when (tv-session tv)
                (session-close (tv-session tv))))
            area
            (lambda () (describe-terminal tv)))))

(defun make-terminal-page (frame)
  "Return the page of the Terminal tab for FRAME: its terminals, in a list,
with one of them made, or NIL, with the reason in the messages, when it
cannot be made."
  (make-instances frame #'make-page "Terminal" "No terminal is running."
                  :groups (constantly '("shell"))))

(define-dock-tab :terminal "Terminal" :widget #'make-terminal-page
  :note "No terminal is running.")
