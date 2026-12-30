(defpackage :yogi/ui/gtk/mrepl
  (:use :cl)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:editable-text
                #:make-box
                #:make-button
                #:make-entry
                #:make-label
                #:popover-popdown
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-vexpand-p)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/dired
                #:directory-location)
  (:import-from :yogi/core/keymap
                #:chord-string
                #:command-keys)
  (:import-from :yogi/core/kill
                #:current-kill
                #:kill-new
                #:kill-receive)
  (:import-from :yogi/ui/gtk/cellview
                #:cell-view-area
                #:cell-view-clear-selection
                #:cell-view-copy
                #:cell-view-follow
                #:cell-view-has-selection-p
                #:cell-view-read-clipboard
                #:cell-view-refresh
                #:cell-view-scroll
                #:cell-view-select
                #:cell-view-selection
                #:cell-view-size
                #:cell-view-widget
                #:make-cell-view)
  (:import-from :yogi/core/transcript
                #:make-transcript
                #:offset-place
                #:place-offset
                #:transcript-char
                #:transcript-delete
                #:transcript-insert
                #:transcript-length
                #:transcript-row-bounds
                #:transcript-row-cells
                #:transcript-row-count
                #:transcript-set-style
                #:transcript-style-at
                #:transcript-substring
                #:transcript-wrap)
  (:import-from :yogi/workbench/editor
                #:*clipboard-stale*
                #:use-clipboard)
  (:import-from :yogi/core/lisp
                #:backspace
                #:backward-down-list
                #:backward-sexp
                #:backward-up-list
                #:barf-backward
                #:barf-forward
                #:bracket-partner
                #:close-paren
                #:delete-forward
                #:double-quote
                #:down-list
                #:forward-sexp
                #:forward-up-list
                #:indentation
                #:input-complete-p
                #:kill-line-region
                #:kill-sexp-region
                #:open-paren
                #:raise
                #:slurp-backward
                #:slurp-forward
                #:wrap-round)
  (:import-from :yogi/core/lisp-lexer
                #:lex-text)
  (:import-from :yogi/core/mrepl
                #:*gui-runner*
                #:completion-start
                #:history-file-name
                #:history-reset
                #:history-step
                #:make-gui-runner
                #:make-mrepl
                #:mrepl-choose-restart
                #:mrepl-complete
                #:mrepl-eval
                #:mrepl-interrupt
                #:mrepl-level
                #:implementation-label
                #:mrepl-package
                #:mrepl-prompt
                #:package-label)
  (:import-from :yogi/workbench/dock
                #:define-dock-tab)
  (:import-from :yogi/core/mrepl-remote
                #:close-backend
                #:remote-backend-implementation
                #:connect-backend
                #:kill-agent
                #:spawn-agent)
  (:import-from :yogi/ui/gtk/instances
                #:*instance-changed*
                #:add-page
                #:log-problem
                #:make-instances
                #:pane-frame
                #:set-target)
  (:import-from :yogi/workbench/window
                #:frame-active
                #:pane-directory)
  (:import-from :yogi/workbench/faces
                #:syntax-palette
                #:nord-color)
  (:import-from :yogi/ui/gtk/location
                #:claim-keys
                #:cycle-key-handler
                #:connect-keys)
  (:export #:make-mrepl-page)
  (:documentation "The page of the MREPL tab of the dock, drawn with GTK:
a view of cells, from CELLVIEW, that holds what has been said, as in the
buffer of SLIME, with the prompt at the end and what is typed after it. The
text is a TRANSCRIPT, cut into rows of the cells there is room for, and the
input is edited here, by the keys of a text view: characters, Backspace and
Delete, the arrows by a character, a word with Control and a line, Home and
End, Shift to select, and the mouse.

What is above the prompt cannot be changed. Return sends the input when it
is whole forms, and starts a new line, indented, when it is not; Tab
completes the symbol before the cursor, M-p and M-n step through the lines
that were sent, which begin with what was typed, C-c C-c stops what is being
evaluated, and C-a goes to the start of the input. M-w copies what is
selected onto the kill ring, C-y yanks it into the input, and C-/ and C-?
undo and redo the changes of the input. The input is edited as
Lisp is in the editor: the keys of paredit, as the editor has them, keep
the parentheses balanced, C-k and C-M-k kill, the colors are those of the
editor, and the parenthesis next to the cursor and the one that goes with
it are marked.

When the evaluation stops on an error, the transcript lists the restarts
and the first frames, and the prompt becomes DEBUG n>: a number takes that
restart, q gives up, and bt lists all the frames.

What is evaluated runs on a thread of its own, and tells the window what
happens, which the window handles on its thread. This file also makes
GUI, which the evaluated forms may use, run on that thread."))

(in-package :yogi/ui/gtk/mrepl)

;;; Code:

(defstruct (repl-view (:conc-name rv-) (:copier nil))
  "The page of one REPL: the REPL, its CELLS, the view that draws it, and the
TRANSCRIPT, the text of it, where the prompt and the input are (PROMPT-START
and INPUT-START, offsets into the text), the CURSOR, an offset in the input,
whether the input takes what is typed, as EDITABLE, and the MARK, where a
selection that is made with the keys began.

The EVENTS came from the thread of the evaluation and have not been handled,
with the LOCK that guards them and whether a call to handle them is
SCHEDULED. REFRESHING is true while a call to draw the text again is
waiting, and FOLLOWING when the view is to show the end then. PENDING-CONTROL-C
is true when the key C-c was just pressed. The RESTARTS and FRAMES are those
that the debugger told last. UNDO is what the input was before its changes,
and REDO what undo took back, with LAST-TEXT, the text of the input as it was
last noted, and, while characters are typed one after the other, TYPING, the
place of the last one."
  mrepl cells transcript changed
  (prompt-start 0)
  (input-start 0)
  (cursor 0)
  (editable nil)
  (mark nil)
  (events '())
  (lock (bt2:make-lock :name "mrepl view"))
  (scheduled nil)
  (refreshing nil)
  (following nil)
  (pending-control-c nil)
  (restarts '())
  (frames '())
  (undo '())
  (redo '())
  (last-text "")
  (typing nil))

(defvar *undoing* nil
  "True while undo or redo put the input back, which is not a change to
keep for them.")

(defvar *batching* nil
  "True while the input is replaced in more than one step, which are one
change to keep for undo, and are noted when they are done.")

(defvar *lisp-kinds* '()
  "The kinds of token that have a color, whose styles are numbered after
their places in this list.")

(defparameter *tag-colors*
  '(("prompt" :nord15 t) ("input" nil nil) ("output" :nord4 nil)
    ("value" :nord14 nil) ("error" :nord11 nil) ("debug" :nord13 nil)
    ("note" :nord3 nil))
  "The styles of the transcript, each with the Nord color of its text and
whether it is bold. They are numbered from 1, in this order.")

(defconstant +lisp-style+ 8
  "The number of the style of the first kind of token of Lisp.")

(defconstant +bracket-style+ 255
  "The number of the style that marks a parenthesis next to the cursor.")

(defconstant +before-redraw+ 100
  "The priority of what is done once the window has laid out what it shows,
and before it draws it.")


;;; Styles

(defun style-number (name)
  "Return the number of the style called NAME, a string, or 0 for NIL."
  (if name
      (1+ (position name *tag-colors* :key #'first :test #'string=))
      0))

(defun lisp-style (kind)
  "Return the number of the style of the tokens of KIND, or NIL."
  (let ((place (position kind *lisp-kinds*)))
    (and place (+ +lisp-style+ place))))

(defun make-looks ()
  "Return a function of the number of a style that says what it looks like,
as the cell view asks for it: a list of the color of the text, which is NIL
for the color of the page, and the flags :BOLD and :ITALIC. It makes the
colors of the editor those of the kinds of token."
  (setf *lisp-kinds* '())
  (let ((palette (syntax-palette))
        (looks (make-hash-table)))
    (loop :for (name color bold) :in *tag-colors*
          :for number :from 1
          :do (setf (gethash number looks)
                    (list :foreground (and color (nord-color color))
                          :bold bold)))
    (setf *lisp-kinds* (mapcar #'car palette))
    (loop :for (nil . spec) :in palette
          :for number :from +lisp-style+
          :for color := (if (consp spec) (first spec) spec)
          :for words := (and (consp spec) (rest spec))
          :do (setf (gethash number looks)
                    (list :foreground color
                          :bold (member :bold words)
                          :italic (member :italic words))))
    (setf (gethash +bracket-style+ looks)
          (list :foreground (nord-color :nord12) :bold t))
    (lambda (style)
      (gethash style looks))))


;;; The text

(defun end-offset (rv)
  "Return the offset of the end of the text of RV."
  (transcript-length (rv-transcript rv)))

(defun request-refresh (rv)
  "Have the text of RV drawn again, once for however many times this is asked
before the window draws, and shown from its end when FOLLOWING is true."
  (unless (rv-refreshing rv)
    (setf (rv-refreshing rv) t)
    (glib:idle-add
     (lambda ()
       (setf (rv-refreshing rv) nil)
       (handler-case
           (if (shiftf (rv-following rv) nil)
               (cell-view-follow (rv-cells rv))
               (cell-view-refresh (rv-cells rv)))
         (error (condition)
           (log-message (the-messages-buffer)
                        (format nil "mrepl: ~A" condition))))
       nil)
     +before-redraw+)))

(defun scroll-to-end (rv)
  "Show the end of the text of RV, once it is laid out."
  (setf (rv-following rv) t)
  (request-refresh rv))

(defun append-text (rv text tag)
  "Add TEXT, locked and in the style TAG, at the end of the text of RV."
  (transcript-insert (rv-transcript rv) (end-offset rv) text
                     (style-number tag))
  (request-refresh rv))

(defun start-line (rv)
  "Start a new line at the end of the text of RV, unless it is at one."
  (let ((end (end-offset rv)))
    (when (and (plusp end)
               (char/= #\Newline
                       (transcript-char (rv-transcript rv) (1- end))))
      (append-text rv (string #\Newline) nil))))

(defun insert-above-prompt (rv text tag)
  "Add TEXT, locked and in the style TAG, before the prompt of RV."
  (transcript-insert (rv-transcript rv) (rv-prompt-start rv) text
                     (style-number tag))
  (incf (rv-prompt-start rv) (length text))
  (incf (rv-input-start rv) (length text))
  (incf (rv-cursor rv) (length text))
  (cell-view-clear-selection (rv-cells rv))
  (request-refresh rv))

(defun set-editable (rv editable)
  "Let what is typed into RV change the text, or not."
  (setf (rv-editable rv) editable))

(defun show-prompt (rv)
  "Add the prompt of the REPL at the end of the text of RV, and make what
follows it the input."
  (start-line rv)
  (setf (rv-prompt-start rv) (end-offset rv))
  (append-text rv (mrepl-prompt (rv-mrepl rv)) "prompt")
  (setf (rv-input-start rv) (end-offset rv)
        (rv-cursor rv) (end-offset rv)
        (rv-mark rv) nil)
  (set-editable rv t)
  (forget-input-edits rv)
  (scroll-to-end rv)
  (when (rv-changed rv)
    (funcall (rv-changed rv))))

(defun input-text (rv)
  "Return what is typed after the prompt of RV."
  (let ((end (end-offset rv)))
    (transcript-substring (rv-transcript rv) (min (rv-input-start rv) end)
                          end)))

(defun cursor-in-input (rv)
  "Return where the cursor of RV is in the input, as a number of
characters."
  (max 0 (- (rv-cursor rv) (rv-input-start rv))))

(defun place-cursor (rv offset)
  "Put the cursor of RV at OFFSET, kept to the input, and show the end."
  (setf (rv-cursor rv) (max (rv-input-start rv)
                            (min offset (end-offset rv))))
  (request-refresh rv))

(defun recolor-input (rv)
  "Color the input of RV as the editor colors Lisp."
  (let* ((transcript (rv-transcript rv))
         (start (rv-input-start rv))
         (end (end-offset rv)))
    (when (< start end)
      (transcript-set-style transcript start end (style-number "input"))
      (loop :for (from to kind) :in (lex-text (input-text rv))
            :for style := (lisp-style kind)
            :when style
              :do (transcript-set-style transcript (+ start from)
                                        (+ start to) style)))))

(defun set-input (rv text)
  "Put TEXT in the place of the input of RV, with the cursor after it."
  (let ((transcript (rv-transcript rv)))
    (let ((*batching* t))
      (transcript-delete transcript (rv-input-start rv) (end-offset rv))
      (transcript-insert transcript (rv-input-start rv) text
                         (style-number "input")))
    (recolor-input rv)
    (cell-view-clear-selection (rv-cells rv))
    (setf (rv-mark rv) nil)
    (place-cursor rv (end-offset rv))
    (unless (or *undoing* *batching*)
      (note-input-edit rv))))


;;; What the evaluation tells

(defun show-lines (rv lines tag)
  "Add LINES, each on a line of its own, at the end of the text of RV."
  (start-line rv)
  (dolist (line lines)
    (append-text rv (format nil "~A~%" line) tag)))

(defun handle-event (rv event)
  "Show what EVENT, told by the REPL of RV, says."
  (destructuring-bind (kind &rest data) event
    (ecase kind
      (:output (append-text rv (first data) "output"))
      (:value (start-line rv)
       (append-text rv (format nil "=> ~A~%" (first data)) "value"))
      (:no-value (start-line rv)
       (append-text rv (format nil "; No value~%") "note"))
      (:error (show-lines rv (list (first data)) "error"))
      (:aborted (show-lines rv '("; Aborted") "note"))
      (:debug-return nil)
      (:debug
       (destructuring-bind (level text restarts frames) data
         (setf (rv-restarts rv) restarts
               (rv-frames rv) frames)
         (show-lines rv (list* (format nil "; Debugger level ~D: ~A"
                                       level text)
                               "; Restarts, by number, or q to give up:"
                               (mapcar (lambda (line)
                                         (format nil ";   ~A" line))
                                       restarts))
                     "debug")
         (show-lines rv (cons "; Backtrace, bt shows it all:"
                              (mapcar (lambda (line)
                                        (format nil ";   ~A" line))
                                      (subseq frames 0
                                              (min 8 (length frames)))))
                     "note")
         (show-prompt rv)))
      (:done (show-prompt rv)))
    (scroll-to-end rv)))

(defun handle-events (rv)
  "Show what the REPL of RV has told since the last time, in order."
  (let ((events (bt2:with-lock-held ((rv-lock rv))
                  (setf (rv-scheduled rv) nil)
                  (shiftf (rv-events rv) '()))))
    (dolist (event events)
      (handler-case (handle-event rv event)
        (error (condition)
          (log-message (the-messages-buffer)
                       (format nil "mrepl: ~A" condition)))))))

(defun post-event (rv event)
  "Have the thread of the window show EVENT, from whichever thread it is
told."
  (bt2:with-lock-held ((rv-lock rv))
    (setf (rv-events rv) (append (rv-events rv) (list event)))
    (unless (rv-scheduled rv)
      (setf (rv-scheduled rv) t)
      (run-on-main (lambda () (handle-events rv) nil)))))


;;; The input

(defun blank-p (text)
  "True when TEXT has nothing but space in it."
  (every (lambda (char) (member char '(#\Space #\Tab #\Newline))) text))

(defun accept-input (rv)
  "Lock the input of RV, which is sent, and end its line."
  (set-editable rv nil)
  (cell-view-clear-selection (rv-cells rv))
  (setf (rv-mark rv) nil)
  (append-text rv (string #\Newline) nil))

(defun newline-and-indent (rv)
  "Start a new line of the input of RV, indented as the forms are."
  (let* ((text (format nil "~A~%" (input-text rv)))
         (column (or (indentation text (length text)) 0)))
    (transcript-insert (rv-transcript rv) (end-offset rv)
                       (format nil "~%~A" (make-string column
                                                       :initial-element
                                                       #\Space))
                       (style-number "input"))
    (place-cursor rv (end-offset rv))
    (note-input-edit rv)))

(defun abort-restart-number (rv)
  "Return the number of the restart that gives up, or 0."
  (or (position-if (lambda (line) (search "[ABORT]" line))
                   (rv-restarts rv))
      0))

(defun debugger-command (rv text)
  "Do what TEXT, typed at the prompt of the debugger, asks for."
  (let ((line (string-trim '(#\Space #\Tab #\Newline) text))
        (mrepl (rv-mrepl rv)))
    (cond ((and (plusp (length line)) (every #'digit-char-p line))
           (accept-input rv)
           (unless (mrepl-choose-restart mrepl (parse-integer line))
             (show-lines rv '("; There is no such restart.") "error")
             (show-prompt rv)))
          ((string-equal line "q")
           (accept-input rv)
           (mrepl-choose-restart mrepl (abort-restart-number rv)))
          ((string-equal line "bt")
           (accept-input rv)
           (show-lines rv (rv-frames rv) "note")
           (show-prompt rv))
          (t
           (accept-input rv)
           (show-lines rv '("; A restart number, q, or bt.") "note")
           (show-prompt rv)))))

(defun submit (rv)
  "Send the input of RV, if it is whole forms, else go on to a new line."
  (let ((mrepl (rv-mrepl rv))
        (text (input-text rv)))
    (cond ((plusp (mrepl-level mrepl))
           (debugger-command rv text))
          ((blank-p text)
           (accept-input rv)
           (show-prompt rv))
          ((not (input-complete-p text))
           (newline-and-indent rv))
          (t
           (accept-input rv)
           (unless (mrepl-eval mrepl text)
             (show-lines rv '("; Still evaluating.") "note"))))))

(defun wrap-names (names width)
  "Return NAMES, as lines of at most WIDTH characters."
  (let ((lines '()) (line ""))
    (dolist (name names)
      (when (and (plusp (length line))
                 (> (+ (length line) 2 (length name)) width))
        (push line lines)
        (setf line ""))
      (setf line (if (plusp (length line))
                     (format nil "~A  ~A" line name)
                     name)))
    (when (plusp (length line))
      (push line lines))
    (nreverse lines)))

(defun complete-input (rv)
  "Complete the symbol before the cursor in the input of RV: as far as the
names that fit it agree, and when that is no further, list them above the
prompt."
  (let* ((text (input-text rv))
         (point (min (length text) (cursor-in-input rv)))
         (start (completion-start text point))
         (prefix (subseq text start point)))
    (when (plusp (length prefix))
      (multiple-value-bind (names common)
          (mrepl-complete (rv-mrepl rv) prefix)
        (when names
          (if (> (length common) (length prefix))
              (let ((at (+ (rv-input-start rv) start))
                    (transcript (rv-transcript rv)))
                (transcript-delete transcript at (+ at (length prefix)))
                (transcript-insert transcript at common
                                   (style-number "input"))
                (recolor-input rv)
                (place-cursor rv (+ at (length common)))
                (note-input-edit rv))
              (when (cdr names)
                (insert-above-prompt
                 rv
                 (format nil "~{~A~%~}"
                         (wrap-names (subseq names 0 (min 100 (length names)))
                                     76))
                 "note"))))))))

(defun step-history (rv direction)
  "Put the line of the history that is next in DIRECTION in the input of RV."
  (let ((line (history-step (rv-mrepl rv) direction (input-text rv))))
    (when line
      (set-input rv line))))

(defun selection-offsets (rv)
  "Return the offset where what is selected in RV begins and the one after
its end, or NIL when nothing is."
  (let ((transcript (rv-transcript rv)))
    (multiple-value-bind (line column to-line to-column)
        (cell-view-selection (rv-cells rv))
      (when line
        (values (place-offset transcript line column)
                (place-offset transcript to-line to-column))))))

(defun selection-p (rv)
  "True when some of the text of RV is selected."
  (cell-view-has-selection-p (rv-cells rv)))

(defun select-offsets (rv from to)
  "Select the text of RV from FROM to TO, in either order."
  (let ((transcript (rv-transcript rv)))
    (multiple-value-bind (line column) (offset-place transcript from)
      (multiple-value-bind (to-line to-column) (offset-place transcript to)
        (cell-view-select (rv-cells rv) line column to-line to-column)))))

(defun bracket-offsets (rv)
  "Return the offsets of the parenthesis of the input of RV that the cursor
is next to, and of the one that goes with it, and none while the input is
not taken."
  (when (rv-editable rv)
    (mapcar (lambda (offset) (+ (rv-input-start rv) offset))
            (bracket-partner (input-text rv) (cursor-in-input rv)))))

(defun apply-edits (text edits)
  "Return TEXT with EDITS, each (AT DELETE INSERT) as places of TEXT, made."
  (let ((result text))
    (dolist (edit (sort (copy-list edits) #'> :key #'first) result)
      (destructuring-bind (at delete insert) edit
        (setf result (concatenate 'string (subseq result 0 at) insert
                                  (subseq result (+ at delete))))))))

(defun replace-input (rv text cursor)
  "Put TEXT in the place of the input of RV, with the cursor at CURSOR in
it."
  (set-input rv text)
  (place-cursor rv (+ (rv-input-start rv)
                      (max 0 (min cursor (length text))))))


;;; Undo, and the kill ring

(defun forget-input-edits (rv)
  "Leave nothing to undo or redo in the input of RV, which is as it is."
  (setf (rv-undo rv) '()
        (rv-redo rv) '()
        (rv-typing rv) nil
        (rv-last-text rv) (input-text rv)))

(defun change-span (old new)
  "Return where the texts OLD and NEW differ: how many characters they
share at the start, and how many at the end, which do not overlap."
  (let* ((start (or (mismatch old new) (length old)))
         (end (min (- (length old) (or (mismatch old new :from-end t) 0))
                   (- (min (length old) (length new)) start))))
    (values start end)))

(defun note-input-edit (rv)
  "Keep the input of RV as it was before the change that was just made to
it, for undo, and forget what redo would make again. A character that is
typed next to the one typed before, and is not a space, is kept with it."
  (let ((text (input-text rv))
        (last (rv-last-text rv)))
    (unless (string= text last)
      (multiple-value-bind (start end) (change-span last text)
        (let ((typed (and (= (length text) (1+ (length last)))
                          (= (+ start end) (length last))
                          (not (find (char text start)
                                     '(#\Space #\Newline))))))
          (unless (and typed (rv-typing rv) (= start (1+ (rv-typing rv))))
            (push last (rv-undo rv)))
          (setf (rv-redo rv) '()
                (rv-typing rv) (and typed start)
                (rv-last-text rv) text))))))

(defun restore-input (rv text)
  "Put TEXT in the place of the input of RV, as undo and redo do, with the
cursor at the end of what changed."
  (multiple-value-bind (start end) (change-span (input-text rv) text)
    (declare (ignore start))
    (let ((*undoing* t))
      (replace-input rv text (- (length text) end)))
    (setf (rv-last-text rv) text
          (rv-typing rv) nil)))

(defun undo-input (rv)
  "Take back the last change of the input of RV, when the page takes
input. Return true."
  (when (rv-editable rv)
    (history-reset (rv-mrepl rv))
    (let ((text (pop (rv-undo rv))))
      (when text
        (push (input-text rv) (rv-redo rv))
        (restore-input rv text))))
  t)

(defun redo-input (rv)
  "Make again the change that undo took back, when the page takes input.
Return true."
  (when (rv-editable rv)
    (history-reset (rv-mrepl rv))
    (let ((text (pop (rv-redo rv))))
      (when text
        (push (input-text rv) (rv-undo rv))
        (restore-input rv text))))
  t)

(defun selected-text (rv)
  "Return the text that is selected in RV, or NIL."
  (multiple-value-bind (from to) (selection-offsets rv)
    (and from (transcript-substring (rv-transcript rv) from to))))

(defun copy-to-kill-ring (rv)
  "Put the text that is selected in RV on the kill ring, and so on the
clipboard, and let go of the selection, as M-w does in Emacs. Return true
when there was a selection."
  (let ((text (selected-text rv)))
    (when (and text (plusp (length text)))
      (use-clipboard (cell-view-area (rv-cells rv)))
      (kill-new text)
      (cell-view-clear-selection (rv-cells rv))
      (setf (rv-mark rv) nil)
      t)))

(defun insert-in-input (rv string)
  "Put STRING in the input of RV at the cursor, in the place of what is
selected there, and the cursor after it."
  (let* ((text (input-text rv))
         (at (min (length text) (cursor-in-input rv)))
         (from at)
         (to at))
    (multiple-value-bind (start end) (selection-offsets rv)
      (when (and start (>= start (rv-input-start rv)))
        (setf from (- start (rv-input-start rv))
              to (- end (rv-input-start rv)))))
    (when (> from to)
      (rotatef from to))
    (replace-input rv (concatenate 'string (subseq text 0 from) string
                                   (subseq text to))
                   (+ from (length string)))
    (scroll-to-end rv)))

(defun paste-in-input (rv)
  "Put in the input of RV what another program put on the clipboard, once
it is given, and take that text onto the kill ring too."
  (setf *clipboard-stale* nil)
  (cell-view-read-clipboard
   (rv-cells rv)
   (lambda (text)
     (when (and text (plusp (length text)) (rv-editable rv))
       (insert-in-input rv text)
       (kill-receive text)))))

(defun yank-input (rv)
  "Put the newest entry of the kill ring in the input of RV at the cursor,
or, when another program put something on the clipboard since, that, when
the page takes input. Return true."
  (when (rv-editable rv)
    (history-reset (rv-mrepl rv))
    (use-clipboard (cell-view-area (rv-cells rv)))
    (if *clipboard-stale*
        (paste-in-input rv)
        (let ((kill (current-kill 0)))
          (when kill
            (insert-in-input rv kill)))))
  t)

(defparameter *structural*
  (list (list :lisp-open-paren #'open-paren nil)
        (list :lisp-close-paren #'close-paren nil)
        (list :lisp-double-quote #'double-quote nil)
        (list :lisp-backspace #'backspace nil)
        (list "C-d" #'delete-forward nil)
        (list :lisp-slurp-forward #'slurp-forward t)
        (list :lisp-barf-forward #'barf-forward t)
        (list :lisp-slurp-backward #'slurp-backward t)
        (list :lisp-barf-backward #'barf-backward t)
        (list :lisp-wrap-round #'wrap-round t)
        (list :lisp-raise #'raise t)
        (list :lisp-forward-sexp #'forward-sexp t)
        (list :lisp-backward-sexp #'backward-sexp t)
        (list :lisp-backward-up-list #'backward-up-list t)
        (list :lisp-forward-up-list #'forward-up-list t)
        (list :lisp-down-list #'down-list t)
        (list :lisp-backward-down-list #'backward-down-list t))
  "The keys that edit the input as Lisp: a command of the :LISP keymap,
whose keys are used, or the keys themselves, the function of the text and
the point that says what to do, and whether it is done with text
selected.")

(defun structural-key (rv chord)
  "Edit the input of RV as the keys of Lisp in the editor do, when CHORD is
one of them and there is something to do. Return true if it did."
  (dolist (entry *structural*)
    (destructuring-bind (key function selected) entry
      (when (equal chord (if (stringp key) key (command-keys key)))
        (when (or selected (not (selection-p rv)))
          (let* ((text (input-text rv))
                 (answer (funcall function text
                                  (min (length text)
                                       (cursor-in-input rv)))))
            (when answer
              (destructuring-bind (edits cursor) answer
                (replace-input rv (apply-edits text edits) cursor))
              (scroll-to-end rv)
              (return t))))))))

(defun kill-input (rv function)
  "Kill the part of the input of RV that FUNCTION, of the text and the
point, gives the start and end of, onto the kill ring. Return true if it
did."
  (let* ((text (input-text rv))
         (point (min (length text) (cursor-in-input rv)))
         (region (funcall function text point)))
    (when region
      (destructuring-bind (start end) region
        (kill-new (subseq text start end))
        (replace-input rv (concatenate 'string (subseq text 0 start)
                                       (subseq text end))
                       start)
        t))))

(defun move-in-input (rv function)
  "Move the cursor of RV in the input to the place FUNCTION gives for its
place in it and its length."
  (let* ((text (input-text rv))
         (to (funcall function (cursor-in-input rv) (length text))))
    (place-cursor rv (+ (rv-input-start rv)
                        (max 0 (min to (length text)))))))


;;; Moving and typing, as a text view does

(defun word-char-p (char)
  "True when CHAR is part of a word of Lisp, for the keys that move by
words."
  (not (or (member char '(#\Space #\Tab #\Newline #\( #\) #\" #\' #\` #\,
                          #\;)))))

(defun word-end (text point direction)
  "Return where the word of TEXT that is next to POINT in DIRECTION, 1 for
forward and -1 for back, ends: past the space, then past the word."
  (let ((index point))
    (flet ((at (index) (char text (if (plusp direction) index (1- index))))
           (inside (index) (if (plusp direction)
                               (< index (length text))
                               (plusp index))))
      (loop :while (and (inside index) (not (word-char-p (at index))))
            :do (incf index direction))
      (loop :while (and (inside index) (word-char-p (at index)))
            :do (incf index direction)))
    index))

(defun line-place (text point direction)
  "Return the place in TEXT that is on the line before, when DIRECTION is
-1, or after, when it is 1, the one of POINT, in the same column, kept to
its line, or NIL when there is no such line."
  (let* ((start (let ((newline (position #\Newline text :end point
                                                        :from-end t)))
                  (if newline (1+ newline) 0)))
         (column (- point start)))
    (if (minusp direction)
        (when (plusp start)
          (let ((before (let ((newline (position #\Newline text
                                                 :end (1- start)
                                                 :from-end t)))
                          (if newline (1+ newline) 0))))
            (min (+ before column) (1- start))))
        (let ((newline (position #\Newline text :start point)))
          (when newline
            (let ((after (1+ newline))
                  (end (or (position #\Newline text :start (1+ newline))
                           (length text))))
              (min (+ after column) end)))))))

(defun extend-or-move (rv to extend)
  "Put the cursor of RV at the offset TO, and select what is between it and
where it was when EXTEND is true, else select nothing."
  (let ((from (rv-cursor rv)))
    (cond (extend
           (unless (rv-mark rv)
             (setf (rv-mark rv) from))
           (place-cursor rv to)
           (select-offsets rv (rv-mark rv) (rv-cursor rv)))
          (t
           (setf (rv-mark rv) nil)
           (cell-view-clear-selection (rv-cells rv))
           (place-cursor rv to)))))

(defun delete-selection (rv)
  "Take out of the input of RV what is selected in it. Return true when
something was."
  (multiple-value-bind (from to) (selection-offsets rv)
    (when (and from (>= from (rv-input-start rv)) (< from to))
      (let ((text (input-text rv))
            (start (- from (rv-input-start rv)))
            (end (- to (rv-input-start rv))))
        (replace-input rv (concatenate 'string (subseq text 0 start)
                                       (subseq text end))
                       start)
        t))))

(defun typed-character (keyval state)
  "Return the character that the key with KEYVAL types, when no Control or
Alt is held, else NIL."
  (when (and (not (logtest state 4)) (not (logtest state 8)))
    (let ((code (ignore-errors
                 (cffi:foreign-funcall "gdk_keyval_to_unicode"
                                       :uint keyval :uint32))))
      (and code (>= code 32) (/= code 127) (code-char code)))))

(defun plain-key (rv keyval state chord)
  "Do what a text view does for the key CHORD, with KEYVAL and STATE, in the
input of RV: type a character, delete one, or move the cursor, by a
character, a word or a line, selecting as it goes when Shift is held.
Return true if it did."
  (let* ((text (input-text rv))
         (point (min (length text) (cursor-in-input rv)))
         (base (rv-input-start rv))
         (shift (logtest state 1))
         (name (and chord (string-left-trim "CMS-" chord))))
    (flet ((move (to) (extend-or-move rv (+ base (max 0 (min to
                                                             (length text))))
                                      shift)
             t))
      (cond
        ((string= chord "BackSpace")
         (or (delete-selection rv)
             (when (plusp point)
               (replace-input rv (concatenate 'string
                                              (subseq text 0 (1- point))
                                              (subseq text point))
                              (1- point))))
         t)
        ((string= chord "Delete")
         (or (delete-selection rv)
             (when (< point (length text))
               (replace-input rv (concatenate 'string (subseq text 0 point)
                                              (subseq text (1+ point)))
                              point)))
         t)
        ((member name '("Left") :test #'string=)
         (if (and (not shift) (selection-p rv))
             (move (or (let ((from (selection-offsets rv)))
                         (and from (- from base)))
                       point))
             (move (if (logtest state 4)
                       (word-end text point -1)
                       (1- point)))))
        ((member name '("Right") :test #'string=)
         (if (and (not shift) (selection-p rv))
             (move (or (let ((to (nth-value 1 (selection-offsets rv))))
                         (and to (- to base)))
                       point))
             (move (if (logtest state 4)
                       (word-end text point 1)
                       (1+ point)))))
        ((string= name "Home")
         (move (let ((newline (position #\Newline text :end point
                                                       :from-end t)))
                 (if (logtest state 4) 0 (if newline (1+ newline) 0)))))
        ((string= name "End")
         (move (if (logtest state 4)
                   (length text)
                   (or (position #\Newline text :start point)
                       (length text)))))
        ((string= name "Up")
         (let ((to (line-place text point -1)))
           (when to (move to))
           t))
        ((string= name "Down")
         (let ((to (line-place text point 1)))
           (when to (move to))
           t))
        ((and (string= chord "Escape") (selection-p rv))
         (extend-or-move rv (rv-cursor rv) nil)
         t)
        ((typed-character keyval state)
         (insert-in-input rv (string (typed-character keyval state)))
         t)))))

(defun edit-key (rv chord)
  "Do what CHORD does to the input of RV when it is a key that edits Lisp
or moves in a line, and return true. Nothing is done while the page does
not take input."
  (when (rv-editable rv)
    (cond ((structural-key rv chord) t)
          ((string= chord "C-k") (kill-input rv #'kill-line-region))
          ((equal chord "C-M-k") (kill-input rv #'kill-sexp-region))
          ((string= chord "C-e")
           (move-in-input rv (lambda (point size)
                               (declare (ignore point))
                               size))
           t)
          ((string= chord "C-f")
           (move-in-input rv (lambda (point size)
                               (declare (ignore size))
                               (1+ point)))
           t)
          ((string= chord "C-b")
           (move-in-input rv (lambda (point size)
                               (declare (ignore size))
                               (1- point)))
           t))))

(defun page-key (rv chord)
  "Scroll the view of RV by a page for PageUp and PageDown. Return true if
CHORD is one of them."
  (let* ((rows (or (cell-view-size (rv-cells rv)) 2))
         (page (max 1 (1- rows))))
    (cond ((string= chord "PageUp")
           (cell-view-scroll (rv-cells rv) (- page))
           t)
          ((string= chord "PageDown")
           (cell-view-scroll (rv-cells rv) page)
           t))))

(defun copy-selected (rv)
  "Put what is selected in RV on the clipboard, as C-c does. Return true when
something was."
  (let ((text (selected-text rv)))
    (when (and text (plusp (length text)))
      (cell-view-copy (rv-cells rv) text)
      t)))

(defun cut-selected (rv)
  "Put what is selected in RV on the clipboard and take it out of the input,
as C-x does. Return true when something was."
  (when (and (copy-selected rv) (rv-editable rv))
    (delete-selection rv)
    t))

(defun handle-key (rv keyval state)
  "Do what the key with KEYVAL and STATE means in the page of RV. Return
true when it is used up."
  (let ((chord (chord-string keyval state))
        (pending (rv-pending-control-c rv)))
    (setf (rv-pending-control-c rv) nil)
    (cond ((and (null chord) (not (typed-character keyval state))) nil)
          ((and pending (equal chord "C-c"))
           (mrepl-interrupt (rv-mrepl rv))
           t)
          ((and (equal chord "C-c") (selection-p rv))
           (copy-selected rv)
           t)
          ((equal chord "C-c")
           (setf (rv-pending-control-c rv) t)
           t)
          ((member chord '("C-S-c" "C-S-C") :test #'equal)
           (copy-selected rv)
           t)
          ((equal chord "C-x")
           (cut-selected rv)
           t)
          ((member chord '("C-v" "C-S-v" "C-S-V" "S-Insert") :test #'equal)
           (when (rv-editable rv)
             (paste-in-input rv))
           t)
          ((equal chord "Return")
           (when (rv-editable rv)
             (submit rv))
           t)
          ((equal chord "Tab")
           (when (rv-editable rv)
             (complete-input rv))
           t)
          ((equal chord "M-w") (copy-to-kill-ring rv))
          ((equal chord "C-y") (yank-input rv))
          ((equal chord "C-/") (undo-input rv))
          ((equal chord "C-?") (redo-input rv))
          ((equal chord "M-p") (step-history rv :previous) t)
          ((equal chord "M-n") (step-history rv :next) t)
          ((equal chord "C-a")
           (extend-or-move rv (rv-input-start rv) nil)
           t)
          ((and chord (page-key rv chord)) t)
          (t (history-reset (rv-mrepl rv))
             (when (rv-editable rv)
               (or (and chord (edit-key rv chord))
                   (and (or chord (typed-character keyval state))
                        (plain-key rv keyval state (or chord ""))
                        (progn (scroll-to-end rv) t))))))))


;;; Drawing it

(defun fetch-rows (rv chooser rows)
  "Return what the cells of RV show, copied, as CELLVIEW asks for it: the
number of rows there are, 0 lines dropped, the rows from the first, which
CHOOSER gives for that number, as conses of characters and attributes, the
cursor, or NIL when the input is not taken, and the first row."
  (let* ((transcript (rv-transcript rv))
         (cols (nth-value 1 (cell-view-size (rv-cells rv)))))
    (when cols
      (transcript-wrap transcript cols))
    (let* ((total (transcript-row-count transcript))
           (first (funcall chooser total 0))
           (brackets (bracket-offsets rv)))
      (flet ((style (offset)
               (if (member offset brackets)
                   +bracket-style+
                   (transcript-style-at transcript offset))))
        (values total 0
                (loop :for row :from first :below (min total (+ first rows))
                      :collect (multiple-value-bind (chars attrs)
                                   (transcript-row-cells transcript row
                                                         #'style)
                                 (cons chars attrs)))
                (and (rv-editable rv)
                     (multiple-value-bind (row cell)
                         (offset-place transcript (rv-cursor rv))
                       (cons row cell)))
                first)))))

(defun rows-text (rv line column to-line to-column)
  "Return the text of RV between two cells, given as lines and cells of
rows."
  (let ((transcript (rv-transcript rv)))
    (transcript-substring transcript
                          (place-offset transcript line column)
                          (place-offset transcript to-line to-column))))

(defun row-word (rv line column)
  "Return the first cell and the one after the last of the word of the row
LINE at the cell COLUMN, or NIL when the cell is not in one."
  (let ((transcript (rv-transcript rv)))
    (multiple-value-bind (start end) (transcript-row-bounds transcript line)
      (when start
        (let* ((offset (place-offset transcript line column))
               (text (transcript-substring transcript start end))
               (at (- offset start)))
          (when (and (< at (length text)) (word-char-p (char text at)))
            (let ((from at) (to at))
              (loop :while (and (plusp from)
                                (word-char-p (char text (1- from))))
                    :do (decf from))
              (loop :while (and (< to (length text))
                                (word-char-p (char text to)))
                    :do (incf to))
              (values (nth-value 1 (offset-place transcript (+ start from)))
                      (nth-value 1 (offset-place transcript
                                                 (+ start to)))))))))))

(defun click-in-input (rv line column)
  "Put the cursor of RV where a press of the mouse is, at the cell COLUMN
of the row LINE, when that is in the input."
  (when (rv-editable rv)
    (let ((offset (place-offset (rv-transcript rv) line column)))
      (when (>= offset (rv-input-start rv))
        (setf (rv-mark rv) nil)
        (place-cursor rv offset)))))


;;; The page

(defun install-gui-runner ()
  "Have GUI run on this thread, the thread of the window."
  (setf *gui-runner*
        (make-gui-runner (lambda (function)
                           (run-on-main (lambda ()
                                          (funcall function)
                                          nil)))
                         (bt2:current-thread))))

(defparameter +local-group+ "yogi (inferior)"
  "The group of the REPLs that evaluate in this image, which is yogi.")

(defstruct (link (:copier nil))
  "A Lisp that REPLs are connected to, other than this one: its NAME, which
is the group it is listed under, where its agent listens, with the HOST,
PORT and TOKEN, the PROCESS when yogi started it, and how many REPLs of
it there are, as COUNT. It is ended when the last of them is closed."
  name host port token process (count 0))

(defvar *links* (make-hash-table :test 'eq :weakness :key)
  "The links of each window, a list for each frame.")

(defun frame-links (frame)
  "Return the links that are made in the window of FRAME."
  (gethash frame *links*))

(defun find-link (frame name)
  "Return the link of FRAME that is called NAME, or NIL."
  (find name (frame-links frame) :key #'link-name :test #'string=))

(defun unique-name (frame base)
  "Return BASE, or BASE and a number, so that no link of FRAME has it, and
it is not the name of the group of this image."
  (loop :for n :from 1
        :for name := (if (= n 1) base (format nil "~A ~D" base n))
        :unless (or (string-equal name +local-group+)
                    (find-link frame name))
          :return name))

(defun add-link (frame link)
  "Keep LINK among the links of FRAME."
  (setf (gethash frame *links*)
        (append (frame-links frame) (list link))))

(defun drop-link (frame link)
  "Forget LINK of FRAME, and end the Lisp that yogi started for it."
  (setf (gethash frame *links*) (remove link (frame-links frame)))
  (kill-agent (link-process link)))

(defun release-link (frame link)
  "Note that a REPL of LINK was closed, and drop it with the last one."
  (when (<= (decf (link-count link)) 0)
    (drop-link frame link)))

(defun frame-directory (frame)
  "Return the directory of the active pane of FRAME, as a string, or NIL."
  (ignore-errors
   (let ((location (directory-location
                    (pane-directory (frame-active frame)))))
     (and (stringp location)
          (probe-file location)
          location))))

(defun make-page (frame &optional group)
  "Return the page of one REPL for the window of FRAME: a REPL that
evaluates in this image, or in the Lisp that the link called GROUP is of.
The other values are the group it is listed under, the function that ends
it, the widget that has the keyboard, and a function that says what Lisp
it is and what package it is in."
  (let* ((link (and group (find-link frame group)))
         (backend (and link
                       (connect-backend (link-host link) (link-port link)
                                        (link-token link)
                                        :name (link-name link))))
         (rv (make-repl-view :transcript (make-transcript)))
         (cells (make-cell-view
                 :fetch (lambda (chooser rows)
                          (fetch-rows rv chooser rows))
                 :style (make-looks)
                 :text (lambda (line column to-line to-column)
                         (rows-text rv line column to-line to-column))
                 :words (lambda (line column) (row-word rv line column))
                 :on-resize (lambda (rows cols)
                              (declare (ignore rows))
                              (transcript-wrap (rv-transcript rv) cols))
                 :on-click (lambda (line column)
                             (click-in-input rv line column))))
         (area (cell-view-area cells)))
    (setf (rv-cells rv) cells
          (rv-changed rv) *instance-changed*)
    (widget-add-css-class (cell-view-widget cells) "dock-page")
    (flet ((listener (event) (post-event rv event)))
      (setf (rv-mrepl rv)
            (if link
                (make-mrepl :backend backend :package "COMMON-LISP-USER"
                            :listener #'listener)
                (make-mrepl :package (or (find-package :yogi-user)
                                         (find-package :cl-user))
                            :history-file (history-file-name)
                            :listener #'listener))))
    (when link
      (incf (link-count link)))
    (install-gui-runner)
    (append-text rv (format nil "; Return sends whole forms, Tab completes, ~
M-p and M-n step through the history,~%; C-c C-c stops an evaluation.~%")
                 "note")
    (show-prompt rv)
    (claim-keys area)
    (let ((cycle (cycle-key-handler area frame)))
      (connect-keys area (lambda (keyval state)
                           (or (funcall cycle keyval state)
                               (handle-key rv keyval state)))
                    :owned nil))
    (values (cell-view-widget cells) (if link (link-name link) +local-group+)
            (lambda ()
              (ignore-errors (mrepl-interrupt (rv-mrepl rv)))
              (when link
                (ignore-errors (close-backend backend))
                (release-link frame link)))
            area
            (lambda ()
              (values (implementation-label
                       (or (and backend
                                (remote-backend-implementation backend))
                           (lisp-implementation-type)))
                      (package-label (mrepl-package (rv-mrepl rv))))))))


;;; Other Lisps

(defun adopt-link (pane link)
  "Add a REPL of LINK to PANE, in a group of its own, and make that the one
that the button adds to. When that cannot be done the link is dropped."
  (let ((frame (pane-frame pane)))
    (add-link frame link)
    (if (add-page pane :group (link-name link))
        (set-target pane (link-name link))
        (drop-link frame link))))

(defun start-sbcl (pane)
  "Start an SBCL for PANE, in the directory of the active pane, and add a
REPL of it. Starting takes some seconds, which are spent in a thread of
its own, so that the window goes on."
  (let* ((frame (pane-frame pane))
         (directory (frame-directory frame)))
    (log-message (the-messages-buffer) "mrepl: starting an SBCL")
    (bt2:make-thread
     (lambda ()
       (handler-case
           (multiple-value-bind (port token process)
               (spawn-agent :directory directory)
             (run-on-main
              (lambda ()
                (adopt-link pane
                            (make-link
                             :name (unique-name frame "sbcl")
                             :host "127.0.0.1" :port port :token token
                             :process process))
                nil)))
         (error (condition)
           (run-on-main
            (lambda ()
              (log-problem "mrepl: ~A" condition)
              nil)))))
     :name "mrepl spawn")))

(defun connect-to (pane name host port-text token)
  "Connect PANE to the agent of another Lisp at HOST and the port that
PORT-TEXT says, with TOKEN, and add a REPL of it, in a group called NAME,
or the host and port when that is empty."
  (let ((port (ignore-errors (parse-integer port-text :junk-allowed nil))))
    (if (and port (plusp port))
        (let ((frame (pane-frame pane)))
          (adopt-link pane (make-link
                            :name (unique-name
                                   frame
                                   (if (string= name "")
                                       (format nil "~A:~D" host port)
                                       name))
                            :host host :port port :token token)))
        (log-problem "mrepl: ~S is not a port" port-text))))

(defun connect-form (pane box popover)
  "Fill BOX, the menu of POPOVER, with the entries that say what to
connect to, and a button that connects PANE."
  (let ((entries '()))
    (flet ((field (label text)
             (let ((row (make-box :orientation +orientation-horizontal+
                                  :spacing 6))
                   (name (make-label :str label))
                   (entry (make-entry)))
               (setf (gir:property name "xalign") 0.0
                     (editable-text entry) text
                     (gir:property entry "width-chars") 24
                     (gtk:widget-hexpand-p entry) t)
               (gir:invoke (name 'set-size-request) 52 -1)
               (box-append row name)
               (box-append row entry)
               (box-append box row)
               (push entry entries)
               entry)))
      (let* ((name (field "Name" ""))
             (host (field "Host" "127.0.0.1"))
             (port (field "Port" ""))
             (token (field "Token" ""))
             (button (make-button :label "Connect")))
        (widget-add-css-class button "suggested-action")
        (flet ((finish ()
                 (popover-popdown popover)
                 (connect-to pane (editable-text name)
                             (editable-text host) (editable-text port)
                             (editable-text token))))
          (connect button "clicked"
                   (lambda (button) (declare (ignore button)) (finish)))
          (dolist (entry entries)
            (connect entry "activate"
                     (lambda (entry) (declare (ignore entry)) (finish)))))
        (box-append box button)
        (glib:idle-add (lambda ()
                         (ignore-errors (gtk:widget-grab-focus port))
                         nil))))))

(defun mrepl-groups (frame)
  "Return the names of the groups that a REPL can be added to in the window
of FRAME: this image, then the Lisps that are connected."
  (cons +local-group+ (mapcar #'link-name (frame-links frame))))

(defun make-mrepl-page (frame)
  "Return the page of the MREPL tab for FRAME: its REPLs, in a list, with
one of them made, or NIL, with the reason in the messages, when it cannot
be made. The menu of its button adds an SBCL that yogi starts, or connects
to a Lisp that has the agent."
  (make-instances frame #'make-page "mREPL" "No REPL is running."
                  :groups #'mrepl-groups
                  :extras (list (list "New SBCL" #'start-sbcl)
                                (list "Connect..." :form #'connect-form))))

(define-dock-tab :mrepl "MREPL" :widget #'make-mrepl-page)
