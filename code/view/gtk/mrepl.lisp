(defpackage :yogi/view/gtk/mrepl
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :gtk
                #:+policy-type-automatic+
                #:make-scrolled-window
                #:make-text-view
                #:scrolled-window-child
                #:scrolled-window-policy
                #:text-view-buffer
                #:widget-add-css-class
                #:widget-hexpand-p
                #:widget-vexpand-p)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/keymap
                #:chord-string)
  (:import-from :yogi/core/lisp
                #:indentation
                #:input-complete-p)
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
                #:mrepl-prompt)
  (:import-from :yogi/view/dock
                #:define-dock-tab)
  (:import-from :yogi/view/faces
                #:nord-color)
  (:import-from :yogi/view/gtk/location
                #:claim-keys
                #:connect-keys)
  (:export #:make-mrepl-page)
  (:documentation "The page of the MREPL tab of the dock, drawn with GTK:
a text view that holds what has been said, as in the buffer of SLIME,
with the prompt at the end and what is typed after it.

What is above the prompt cannot be changed. Return sends the input when it
is whole forms, and starts a new line, indented, when it is not; Tab
completes the symbol before the cursor, M-p and M-n step through the lines
that were sent, which begin with what was typed, C-c C-c stops what is being
evaluated, and C-a goes to the start of the input.

When the evaluation stops on an error, the transcript lists the restarts
and the first frames, and the prompt becomes DEBUG n>: a number takes that
restart, q gives up, and bt lists all the frames.

What is evaluated runs on a thread of its own, and tells the window what
happens, which the window handles on its thread. This file also makes
GUI, which the evaluated forms may use, run on that thread."))

(in-package :yogi/view/gtk/mrepl)

;;; Code:

(defstruct (repl-view (:conc-name rv-) (:copier nil))
  "The page of one REPL: the REPL, the VIEW and its SBUF, where the prompt
and the input are (PROMPT-START and INPUT-START, offsets into the text),
the EVENTS that came from the thread of the evaluation and have not been
handled, with the LOCK that guards them and whether a call to handle them
is SCHEDULED, whether the key C-c was just pressed, and the restarts and
frames that the debugger told last."
  mrepl view sbuf
  (prompt-start 0)
  (input-start 0)
  (events '())
  (lock (bt2:make-lock :name "mrepl view"))
  (scheduled nil)
  (pending-control-c nil)
  (restarts '())
  (frames '()))

(defparameter *tag-colors*
  '(("prompt" :nord8 t) ("input" nil nil) ("output" :nord4 nil)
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
                                (and bold (list "weight" 700))))))

(defun iter-at (rv offset)
  "Return the iterator of the text of RV at OFFSET."
  (nth-value 1 (gir:invoke ((rv-sbuf rv) 'get-iter-at-offset) offset)))

(defun end-offset (rv)
  "Return the offset of the end of the text of RV."
  (gir:invoke ((rv-sbuf rv) 'get-char-count)))

(defun all-text (rv)
  "Return the whole text of RV."
  (gir:property (rv-sbuf rv) "text"))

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
        (sbuf (rv-sbuf rv)))
    (gir:invoke (sbuf 'insert) (iter-at rv start) text -1)
    (let ((end (end-offset rv)))
      (lock-text rv start end)
      (when tag
        (apply-named-tag rv tag start end)))))

(defun start-line (rv)
  "Start a new line at the end of the text of RV, unless it is at one."
  (let ((text (all-text rv)))
    (when (and (plusp (length text))
               (char/= #\Newline (char text (1- (length text)))))
      (append-text rv (string #\Newline) nil))))

(defun insert-above-prompt (rv text tag)
  "Add TEXT, locked and in the style TAG, before the prompt of RV."
  (let ((start (rv-prompt-start rv))
        (sbuf (rv-sbuf rv)))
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
  (scroll-to-end rv))

(defun input-text (rv)
  "Return what is typed after the prompt of RV."
  (let ((text (all-text rv)))
    (subseq text (min (rv-input-start rv) (length text)))))

(defun set-input (rv text)
  "Put TEXT in the place of the input of RV, with the cursor after it."
  (let ((sbuf (rv-sbuf rv)))
    (gir:invoke (sbuf 'delete) (iter-at rv (rv-input-start rv))
                (iter-at rv (end-offset rv)))
    (gir:invoke (sbuf 'insert) (iter-at rv (rv-input-start rv)) text -1)
    (gir:invoke (sbuf 'place-cursor) (iter-at rv (end-offset rv)))))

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
      (glib:idle-add (lambda () (handle-events rv) nil)))))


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
          ((string= chord "M-p") (step-history rv :previous) t)
          ((string= chord "M-n") (step-history rv :next) t)
          ((string= chord "C-a")
           (gir:invoke ((rv-sbuf rv) 'place-cursor)
                       (iter-at rv (rv-input-start rv)))
           t)
          (t (history-reset (rv-mrepl rv))
             nil))))


;;; The page

(defun install-gui-runner ()
  "Have GUI run on this thread, the thread of the window."
  (setf *gui-runner*
        (make-gui-runner (lambda (function)
                           (glib:idle-add (lambda () (funcall function) nil)))
                         (bt2:current-thread))))

(defun make-page (frame)
  "Return the page of the MREPL tab for the window of FRAME: a REPL that
evaluates in this image, with its transcript."
  (declare (ignore frame))
  (let* ((view (make-text-view))
         (scroller (make-scrolled-window))
         (sbuf (text-view-buffer view))
         (rv (make-repl-view :view view :sbuf sbuf)))
    (setf (gir:property view "monospace") t
          (gir:property view "left-margin") 8
          (gir:property view "top-margin") 4
          (gir:property view "wrap-mode") 3
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-policy scroller)
          (list +policy-type-automatic+ +policy-type-automatic+)
          (scrolled-window-child scroller) view)
    (widget-add-css-class view "dock-text")
    (make-tags sbuf)
    (setf (rv-mrepl rv)
          (make-mrepl :package (or (find-package :yogi-user)
                                   (find-package :cl-user))
                      :history-file (history-file-name)
                      :listener (lambda (event) (post-event rv event))))
    (install-gui-runner)
    (append-text rv (format nil "; Return sends whole forms, Tab completes, ~
M-p and M-n step through the history,~%; C-c C-c stops an evaluation.~%")
                 "note")
    (show-prompt rv)
    (claim-keys view)
    (connect-keys view (lambda (keyval state)
                         (handle-key rv keyval state))
                  :owned nil)
    scroller))

(defun make-mrepl-page (frame)
  "Return the page of the MREPL tab for FRAME, or NIL, with the reason in
the messages, when it cannot be made."
  (handler-case (make-page frame)
    (error (condition)
      (log-message (the-messages-buffer)
                   (format nil "mrepl: ~A" condition))
      nil)))

(define-dock-tab :mrepl "MREPL" :widget #'make-mrepl-page)
