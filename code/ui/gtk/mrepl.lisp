(defpackage :yogi/ui/gtk/mrepl
  (:use :cl)
  (:import-from :yogi/core/process
                #:run-on-main)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+orientation-horizontal+
                #:+orientation-vertical+
                #:+policy-type-automatic+
                #:box-append
                #:connect
                #:editable-text
                #:make-box
                #:make-button
                #:make-entry
                #:make-label
                #:make-scrolled-window
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-policy
                #:popover-popdown
                #:text-view-buffer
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
  (:import-from :yogi/ui/gtk/buffer
                #:emit)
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
a text view that holds what has been said, as in the buffer of SLIME,
with the prompt at the end and what is typed after it.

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
  "The page of one REPL: the REPL, the VIEW and its SBUF, where the prompt
and the input are (PROMPT-START and INPUT-START, offsets into the text),
the EVENTS that came from the thread of the evaluation and have not been
handled, with the LOCK that guards them and whether a call to handle them
is SCHEDULED, whether the key C-c was just pressed, the restarts and
frames that the debugger told last, and what the input was before its
changes, for UNDO, and what undo took back, for REDO, with the text of the
input as it was last noted, and, while characters are typed one after the
other, the place of the last one."
  mrepl view sbuf changed
  (prompt-start 0)
  (input-start 0)
  (events '())
  (lock (bt2:make-lock :name "mrepl view"))
  (scheduled nil)
  (pending-control-c nil)
  (restarts '())
  (frames '())
  (undo '())
  (redo '())
  (last-text "")
  (typing nil))

(defvar *quiet* nil
  "True while the text is changed by the page itself, which is not what
is typed, so that the input is not colored again for it.")

(defvar *undoing* nil
  "True while undo or redo put the input back, which is not a change to
keep for them.")

(defvar *batching* nil
  "True while the input is replaced in more than one step, which are one
change to keep for undo, and are noted when they are done.")

(defvar *lisp-kinds* '()
  "The kinds of token that have a tag, which the tags of the input are
named after.")

(defparameter *tag-colors*
  '(("prompt" :nord15 t) ("input" nil nil) ("output" :nord4 nil)
    ("value" :nord14 nil) ("error" :nord11 nil) ("debug" :nord13 nil)
    ("note" :nord3 nil))
  "The tags that style the text of the transcript, each with the Nord color
of its text and whether it is bold.")


;;; The text

(defun make-tag (sbuf name properties)
  "Make a tag called NAME in SBUF with PROPERTIES, a list of a property name
and its value each."
  (let ((tag (gir:invoke ((gir:require-namespace "Gtk" "4.0") "TextTag" 'new)
                         name)))
    (loop :for (key value) :on properties :by #'cddr
          :do (setf (gir:property tag key) value))
    (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'add) tag)
    tag))

(defun make-tags (sbuf)
  "Make the tags of the transcript in SBUF: the one that locks it, and a
style each."
  (make-tag sbuf "locked" '("editable" nil))
  (loop :for (name color bold) :in *tag-colors*
        :when color
          :do (make-tag sbuf name
                        (append (list "foreground" (nord-color color))
                                (and bold (list "weight" 700)))))
  (setf *lisp-kinds* '())
  (loop :for (kind . spec) :in (syntax-palette)
        :for color := (if (consp spec) (first spec) spec)
        :for words := (and (consp spec) (rest spec))
        :do (push kind *lisp-kinds*)
            (make-tag sbuf (lisp-tag-name kind)
                      (append (list "foreground" color)
                              (and (member :bold words) (list "weight" 700))
                              (and (member :italic words)
                                   (list "style" 2)))))
  ;; Made last, so that it wins over the colors.
  (make-tag sbuf "bracket"
            (list "foreground" (nord-color :nord12) "weight" 700)))

(defun lisp-tag-name (kind)
  "Return the name of the tag for the tokens of KIND."
  (format nil "lisp-~(~A~)" kind))

(defun iter-at (rv offset)
  "Return the iterator of the text of RV at OFFSET."
  (nth-value 1 (gir:invoke ((rv-sbuf rv) 'get-iter-at-offset) offset)))

(defun end-offset (rv)
  "Return the offset of the end of the text of RV."
  (gir:invoke ((rv-sbuf rv) 'get-char-count)))

(defun apply-named-tag (rv name start end)
  "Give the text of RV from START to END the tag NAME."
  (let* ((sbuf (rv-sbuf rv))
         (tag (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'lookup)
                          name)))
    (when tag
      (gir:invoke (sbuf 'apply-tag) tag (iter-at rv start)
                  (iter-at rv end)))))

(defun lock-text (rv start end)
  "Make the text of RV from START to END not editable."
  (apply-named-tag rv "locked" start end))

(defun scroll-to-end (rv)
  "Scroll the view of RV to the cursor, once it is laid out."
  (glib:idle-add
   (lambda ()
     (let ((view (rv-view rv)))
       (gir:invoke (view 'scroll-to-mark)
                   (gir:invoke ((rv-sbuf rv) 'get-insert))
                   0d0 nil 0d0 0d0))
     nil)))

(defun append-text (rv text tag)
  "Add TEXT, locked and in the style TAG, at the end of the text of RV."
  (let ((start (end-offset rv))
        (sbuf (rv-sbuf rv))
        (*quiet* t))
    (gir:invoke (sbuf 'insert) (iter-at rv start) text -1)
    (let ((end (end-offset rv)))
      (lock-text rv start end)
      (when tag
        (apply-named-tag rv tag start end)))))

(defun start-line (rv)
  "Start a new line at the end of the text of RV, unless it is at one."
  (let ((end (end-offset rv)))
    (when (and (plusp end)
               (/= (char-code #\Newline)
                   (gir:invoke ((iter-at rv (1- end)) 'get-char))))
      (append-text rv (string #\Newline) nil))))

(defun insert-above-prompt (rv text tag)
  "Add TEXT, locked and in the style TAG, before the prompt of RV."
  (let ((start (rv-prompt-start rv))
        (sbuf (rv-sbuf rv))
        (*quiet* t))
    (gir:invoke (sbuf 'insert) (iter-at rv start) text -1)
    (let ((end (+ start (length text))))
      (lock-text rv start end)
      (apply-named-tag rv tag start end)
      (incf (rv-prompt-start rv) (length text))
      (incf (rv-input-start rv) (length text)))))

(defun set-editable (rv editable)
  "Let what is typed into the view of RV change the text, or not."
  (setf (gir:property (rv-view rv) "editable") editable))

(defun show-prompt (rv)
  "Add the prompt of the REPL at the end of the text of RV, and make what
follows it the input."
  (start-line rv)
  (setf (rv-prompt-start rv) (end-offset rv))
  (append-text rv (mrepl-prompt (rv-mrepl rv)) "prompt")
  (setf (rv-input-start rv) (end-offset rv))
  (set-editable rv t)
  (gir:invoke ((rv-sbuf rv) 'place-cursor) (iter-at rv (end-offset rv)))
  (forget-input-edits rv)
  (scroll-to-end rv)
  (when (rv-changed rv)
    (funcall (rv-changed rv))))

(defun input-text (rv)
  "Return what is typed after the prompt of RV."
  (let ((end (end-offset rv)))
    (gir:invoke ((rv-sbuf rv) 'get-text)
                (iter-at rv (min (rv-input-start rv) end))
                (iter-at rv end)
                nil)))

(defun set-input (rv text)
  "Put TEXT in the place of the input of RV, with the cursor after it."
  (let ((sbuf (rv-sbuf rv)))
    (let ((*batching* t))
      (gir:invoke (sbuf 'delete) (iter-at rv (rv-input-start rv))
                  (iter-at rv (end-offset rv)))
      (gir:invoke (sbuf 'insert) (iter-at rv (rv-input-start rv)) text -1))
    (gir:invoke (sbuf 'place-cursor) (iter-at rv (end-offset rv)))
    (unless (or *undoing* *batching*)
      (note-input-edit rv))))

(defun cursor-in-input (rv)
  "Return where the cursor of RV is in the input, as a number of
characters."
  (let ((offset (gir:property (rv-sbuf rv) "cursor-position")))
    (max 0 (- offset (rv-input-start rv)))))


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
  (lock-text rv (rv-input-start rv) (end-offset rv))
  (append-text rv (string #\Newline) nil)
  (set-editable rv nil))

(defun newline-and-indent (rv)
  "Start a new line of the input of RV, indented as the forms are."
  (let* ((text (format nil "~A~%" (input-text rv)))
         (column (or (indentation text (length text)) 0))
         (sbuf (rv-sbuf rv)))
    (gir:invoke (sbuf 'insert) (iter-at rv (end-offset rv))
                (format nil "~%~A" (make-string column :initial-element
                                                #\Space))
                -1)
    (gir:invoke (sbuf 'place-cursor) (iter-at rv (end-offset rv)))))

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
              (let ((sbuf (rv-sbuf rv))
                    (at (+ (rv-input-start rv) start)))
                (gir:invoke (sbuf 'delete) (iter-at rv at)
                            (iter-at rv (+ at (length prefix))))
                (gir:invoke (sbuf 'insert) (iter-at rv at) common -1)
                (gir:invoke (sbuf 'place-cursor)
                            (iter-at rv (+ at (length common)))))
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

(defun selection-p (rv)
  "True when some of the text of RV is selected."
  (gir:invoke ((rv-sbuf rv) 'get-has-selection)))

(defun remove-named-tag (rv name start end)
  "Take the tag NAME off the text of RV from START to END."
  (let* ((sbuf (rv-sbuf rv))
         (tag (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'lookup)
                          name)))
    (when tag
      (gir:invoke (sbuf 'remove-tag) tag (iter-at rv start)
                  (iter-at rv end)))))

(defun recolor-input (rv)
  "Color the input of RV as the editor colors Lisp."
  (let ((start (rv-input-start rv))
        (end (end-offset rv)))
    (when (< start end)
      (dolist (kind *lisp-kinds*)
        (remove-named-tag rv (lisp-tag-name kind) start end))
      (loop :for (from to kind) :in (lex-text (input-text rv))
            :when (member kind *lisp-kinds*)
              :do (apply-named-tag rv (lisp-tag-name kind)
                                   (+ start from) (+ start to))))))

(defun mark-brackets (rv)
  "Mark the parenthesis of the input of RV that the cursor is next to, and
the one that goes with it, and no other."
  (let ((start (rv-input-start rv))
        (end (end-offset rv)))
    (when (<= start end)
      (remove-named-tag rv "bracket" start end)
      (when (gir:property (rv-view rv) "editable")
        (let ((pair (bracket-partner (input-text rv) (cursor-in-input rv))))
          (dolist (offset pair)
            (apply-named-tag rv "bracket" (+ start offset)
                             (+ start offset 1))))))))

(defun watch-input (rv)
  "Color the input of RV, and mark the parentheses, as it is typed in and
the cursor moves."
  (let ((sbuf (rv-sbuf rv)))
    (connect sbuf "changed"
             (lambda (sbuf)
               (declare (ignore sbuf))
               (unless *quiet*
                 (recolor-input rv)
                 (mark-brackets rv)
                 (unless (or *undoing* *batching*)
                   (note-input-edit rv)))))
    (connect sbuf "notify::cursor-position"
             (lambda (sbuf pspec)
               (declare (ignore sbuf pspec))
               (unless *quiet*
                 (mark-brackets rv))))))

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
  (gir:invoke ((rv-sbuf rv) 'place-cursor)
              (iter-at rv (+ (rv-input-start rv)
                             (max 0 (min cursor (length text)))))))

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
  (when (gir:property (rv-view rv) "editable")
    (history-reset (rv-mrepl rv))
    (let ((text (pop (rv-undo rv))))
      (when text
        (push (input-text rv) (rv-redo rv))
        (restore-input rv text))))
  t)

(defun redo-input (rv)
  "Make again the change that undo took back, when the page takes input.
Return true."
  (when (gir:property (rv-view rv) "editable")
    (history-reset (rv-mrepl rv))
    (let ((text (pop (rv-redo rv))))
      (when text
        (push (input-text rv) (rv-undo rv))
        (restore-input rv text))))
  t)

(defun copy-to-kill-ring (rv)
  "Put the text that is selected in RV on the kill ring, and so on the
clipboard, and let go of the selection, as M-w does in Emacs. Return true
when there was a selection."
  (let ((sbuf (rv-sbuf rv)))
    (multiple-value-bind (selected start end)
        (gir:invoke (sbuf 'get-selection-bounds))
      (when selected
        (use-clipboard (rv-view rv))
        (kill-new (gir:invoke (sbuf 'get-text) start end nil))
        (gir:invoke (sbuf 'place-cursor) end)
        t))))

(defun insert-in-input (rv string)
  "Put STRING in the input of RV at the cursor, and the cursor after it."
  (let* ((text (input-text rv))
         (at (min (length text) (cursor-in-input rv))))
    (replace-input rv (concatenate 'string (subseq text 0 at) string
                                   (subseq text at))
                   (+ at (length string)))))

(defun paste-in-input (rv)
  "Have GTK put in the input of RV what another program put on the
clipboard, and take that text onto the kill ring when it has come in."
  (let ((before (input-text rv))
        (at (cursor-in-input rv)))
    (setf *clipboard-stale* nil)
    (emit (rv-view rv) "paste-clipboard")
    (glib:timeout-add
     150
     (lambda ()
       (let* ((text (input-text rv))
              (grew (- (length text) (length before))))
         (when (plusp grew)
           (kill-receive (subseq text at (+ at grew)))))
       nil))))

(defun yank-input (rv)
  "Put the newest entry of the kill ring in the input of RV at the cursor,
or, when another program put something on the clipboard since, that, when
the page takes input. Return true."
  (when (gir:property (rv-view rv) "editable")
    (history-reset (rv-mrepl rv))
    (use-clipboard (rv-view rv))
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
    (gir:invoke ((rv-sbuf rv) 'place-cursor)
                (iter-at rv (+ (rv-input-start rv)
                               (max 0 (min to (length text))))))))

(defun edit-key (rv chord)
  "Do what CHORD does to the input of RV when it is a key that edits Lisp
or moves in a line, and return true. Nothing is done while the page does
not take input."
  (when (gir:property (rv-view rv) "editable")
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

(defun handle-key (rv keyval state)
  "Do what the key with KEYVAL and STATE means in the page of RV. Return
true when it is used up."
  (let ((chord (chord-string keyval state))
        (pending (rv-pending-control-c rv)))
    (setf (rv-pending-control-c rv) nil)
    (cond ((null chord) nil)
          ((and pending (string= chord "C-c"))
           (mrepl-interrupt (rv-mrepl rv))
           t)
          ((and (string= chord "C-c") (not (selection-p rv)))
           (setf (rv-pending-control-c rv) t)
           t)
          ((string= chord "Return")
           (when (gir:property (rv-view rv) "editable")
             (submit rv))
           t)
          ((string= chord "Tab")
           (when (gir:property (rv-view rv) "editable")
             (complete-input rv))
           t)
          ((string= chord "M-w") (copy-to-kill-ring rv))
          ((string= chord "C-y") (yank-input rv))
          ((string= chord "C-/") (undo-input rv))
          ((string= chord "C-?") (redo-input rv))
          ((string= chord "M-p") (step-history rv :previous) t)
          ((string= chord "M-n") (step-history rv :next) t)
          ((string= chord "C-a")
           (gir:invoke ((rv-sbuf rv) 'place-cursor)
                       (iter-at rv (rv-input-start rv)))
           t)
          (t (history-reset (rv-mrepl rv))
             (edit-key rv chord)))))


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
         (view (make-text-view))
         (scroller (make-scrolled-window))
         (sbuf (text-view-buffer view))
         (rv (make-repl-view :view view :sbuf sbuf)))
    (setf (rv-changed rv) *instance-changed*)
    (setf (gir:property view "monospace") t
          (gir:property view "left-margin") 4
          (gir:property view "right-margin") 4
          (gir:property view "top-margin") 0
          (gir:property view "bottom-margin") 0
          (gir:property view "wrap-mode") 3
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-policy scroller)
          (list +policy-type-automatic+ +policy-type-automatic+)
          (scrolled-window-child scroller) view)
    (widget-add-css-class view "dock-text")
    (widget-add-css-class scroller "dock-page")
    (make-tags sbuf)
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
    (watch-input rv)
    (claim-keys view)
    (let ((cycle (cycle-key-handler view frame)))
      (connect-keys view (lambda (keyval state)
                           (or (funcall cycle keyval state)
                               (handle-key rv keyval state)))
                    :owned nil))
    (values scroller (if link (link-name link) +local-group+)
            (lambda ()
              (ignore-errors (mrepl-interrupt (rv-mrepl rv)))
              (when link
                (ignore-errors (close-backend backend))
                (release-link frame link)))
            view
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
