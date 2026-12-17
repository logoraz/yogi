(defpackage :yogi/view/gtk/editor
  (:use :cl)
  (:import-from :gtk
                #:connect)
  (:import-from :yogi/core/buffer
                #:add-change-hook
                #:buffer-insert
                #:buffer-kind
                #:buffer-replace
                #:buffer-size
                #:buffer-string
                #:buffer-redo
                #:buffer-undo
                #:clear-mark
                #:editor-buffer
                #:editor-mark-kind
                #:editor-point
                #:remove-change-hook
                #:set-mark
                #:with-change-group)
  (:import-from :yogi/core/fill
                #:fill-break
                #:fill-paragraph-region)
  (:import-from :yogi/core/kill
                #:*kill-send-function*
                #:copy-region-as-kill
                #:kill-receive
                #:kill-region
                #:line-kill-end
                #:note-yank
                #:yank
                #:yank-pop)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/core/mode
                #:buffer-mode
                #:buffer-setting
                #:mode-keymaps)
  (:import-from :yogi/view/gtk/buffer-view
                #:refresh-editor-settings
                #:editor-state
                #:emit
                #:iter-at
                #:sbuf-of)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view-buffer
                #:browser-view-editors
                #:browser-view-frame
                #:browser-view-prompt
                #:resolve-view)
  (:import-from :yogi/view/gtk/frame
                #:frame-prefix
                #:say)
  (:import-from :yogi/view/gtk/location
                #:connect-keys
                #:typing-p)
  (:export #:connect-editor-keys
           #:editor-of
           #:*mark-listeners*
           #:*rectangle-kill*
           #:*rectangle-copy*
           #:*delete-char-hook*
           #:*kill-line-hook*
           #:give-up-mark
           #:kill-offsets
           #:place-point
           #:select-offsets
           #:selection-offsets)
  (:documentation "Emacs keys for moving about and editing in the text of
a pane, which is the text of a file, the scratch buffer or the messages.
They are the keys of the :EDITOR keymap, and each does what GtkTextView
does for the same thing, so moving by lines, words and pages, and the
clipboard, work as they do everywhere else in GTK.

C-f and C-b move by a character, M-f and M-b by a word, C-n and C-p by a
line, C-a and C-e to the ends of the line, C-v and M-v by a page, and M-<
and M-> to the ends of the buffer. C-d, M-d and M-BackSpace delete a
character and a word, C-k kills to the end of the line, C-w kills the
region and M-w copies it, C-y yanks, C-/ undoes and C-? does again what
was undone. C-SPC sets the mark: moves extend the region until C-g, or a
kill, gives it up. The kills go on the kill ring of the core, which is
shared by every text, and M-y after a yank puts in the entry before. The
ring is copied to the clipboard of the desktop, and what another program
puts on the clipboard joins the ring when it is yanked.

The cursor and the mark are markers of the buffer, which moves them as
the text changes, so they stay by their words. Undo is the buffer's."))

(in-package :yogi/view/gtk/editor)


;;; Code:

(defconstant +logical-positions+ 0
  "GtkMovementStep: by a character.")
(defconstant +words+ 2
  "GtkMovementStep: by a word.")
(defconstant +display-lines+ 3
  "GtkMovementStep: by a line, as it is shown.")
(defconstant +display-line-ends+ 4
  "GtkMovementStep: to the end of a line, as it is shown.")
(defconstant +paragraph-ends+ 6
  "GtkMovementStep: to the end of a paragraph, a line of the text.")
(defconstant +pages+ 7
  "GtkMovementStep: by a page.")
(defconstant +buffer-ends+ 8
  "GtkMovementStep: to the start or the end of the text.")

(defconstant +delete-chars+ 0
  "GtkDeleteType: a character.")
(defconstant +delete-word-ends+ 1
  "GtkDeleteType: to the end of a word.")

(defvar *mark-listeners* '()
  "Functions of an editor, called when its mark is given up.")

(defvar *rectangle-kill* nil
  "A function of an editor that kills its rectangle, for C-w, or NIL.")

(defvar *rectangle-copy* nil
  "A function of an editor that copies its rectangle, for M-w, or NIL.")

(defvar *delete-char-hook* nil
  "A function of a view, called by C-d, or NIL. It gives true when it did
the deletion, as the Lisp mode does to keep parentheses balanced.")

(defvar *kill-line-hook* nil
  "A function of a view, called by C-k, or NIL. It gives true when it did
the killing.")

(defun rectangle-mark-p (editor)
  "True when the region of EDITOR is a rectangle."
  (eq (editor-mark-kind (editor-state editor)) :rectangle))

(defun mark-set-p (editor)
  "True when the mark of EDITOR is set."
  (editor-mark-kind (editor-state editor)))

(defun move (editor step count)
  "Move the cursor of EDITOR by STEP, a GtkMovementStep, COUNT times,
which is backwards when it is negative. Extend the region when the mark
is set."
  (emit editor "move-cursor" step count
        (if (eq (editor-mark-kind (editor-state editor)) :region) 1 0)))

(defun give-up-mark (editor)
  "Take the mark of EDITOR away, and the region with it."
  (let* ((state (editor-state editor))
         (kind (editor-mark-kind state)))
    (when kind
      (clear-mark state)
      (dolist (listener *mark-listeners*)
        (funcall listener editor))
      (when (eq kind :region)
        (emit editor "select-all" 0)))))

(defun editor-of (view)
  "Return the widget that edits the text VIEW shows."
  (let ((buffer (browser-view-buffer view)))
    (gethash buffer (browser-view-editors view))))

(defmacro define-motion (name keys documentation step count)
  "Define the command NAME, for a view, that moves the cursor by STEP,
COUNT times, and bind it to KEYS in the :EDITOR keymap."
  `(progn
     (define-command ,name (view) ,documentation
       (let ((editor (editor-of view)))
         (if editor (move editor ,step ,count) :pass)))
     (bind-key :editor ,keys ,name)))

(define-motion :editor-forward-char "C-f" "Move forward a character."
  +logical-positions+ 1)
(define-motion :editor-backward-char "C-b" "Move back a character."
  +logical-positions+ -1)
(define-motion :editor-next-line "C-n" "Move to the next line."
  +display-lines+ 1)
(define-motion :editor-previous-line "C-p" "Move to the previous line."
  +display-lines+ -1)
(define-motion :editor-line-start "C-a" "Move to the start of the line."
  +display-line-ends+ -1)
(define-motion :editor-line-end "C-e" "Move to the end of the line."
  +display-line-ends+ 1)
(define-motion :editor-forward-word "M-f" "Move forward a word."
  +words+ 1)
(define-motion :editor-backward-word "M-b" "Move back a word."
  +words+ -1)
(define-motion :editor-page-down "C-v" "Move down a page."
  +pages+ 1)
(define-motion :editor-page-up "M-v" "Move up a page."
  +pages+ -1)
(define-motion :editor-buffer-start "M-<" "Move to the start of the text."
  +buffer-ends+ -1)
(define-motion :editor-buffer-end "M->" "Move to the end of the text."
  +buffer-ends+ 1)

(defmacro define-editing (name keys documentation (editor) &body body)
  "Define the command NAME, for a view, that does BODY with EDITOR bound
to the widget that edits its text, and bind it to KEYS in the :EDITOR
keymap. It gives :PASS when the view has no text."
  `(progn
     (define-command ,name (view) ,documentation
       (let ((,editor (editor-of view)))
         (if ,editor (progn ,@body t) :pass)))
     (bind-key :editor ,keys ,name)))

(define-editing :editor-delete-char "C-d" "Delete the character at the
cursor." (editor)
  (unless (and *delete-char-hook* (funcall *delete-char-hook* view))
    (emit editor "delete-from-cursor" +delete-chars+ 1)))

(defvar *clipboard-editor* nil
  "The widget of the last editor that killed or yanked, which the
clipboard of the desktop is asked of.")

(defvar *clipboard-connected* nil
  "True once the clipboard has been told to say when it changes.")

(defvar *clipboard-sending* nil
  "True while the kill ring is being copied to the clipboard, whose change
is not another program's.")

(defvar *clipboard-stale* t
  "True when another program may have put something on the clipboard that
the kill ring has not got. It is true at the start, as the clipboard may
hold something already.")

(defvar *pending-paste* nil
  "The change hook of a paste that is waiting for GTK to put in the text
of the clipboard, as a list of the buffer and the hook, or NIL.")

(defun clipboard-of (editor)
  "Return the clipboard of the desktop that EDITOR, a widget, is on."
  (gir:invoke (editor 'get-clipboard)))

(defun watch-clipboard (editor)
  "Have the clipboard that EDITOR is on say when it changes, once. A change
that is not the kill ring being copied to it is another program's, so
what it holds is to be yanked."
  (unless *clipboard-connected*
    (let ((clipboard (clipboard-of editor)))
      (connect clipboard "changed"
               (lambda (clipboard)
                 (declare (ignore clipboard))
                 (unless *clipboard-sending*
                   (setf *clipboard-stale* t))))
      (setf *clipboard-connected* t))))

(defun send-to-clipboard (string)
  "Put STRING on the clipboard of the desktop, as the newest of the kill
ring. Do nothing when no editor has been used yet, or there is no display."
  (when *clipboard-editor*
    (ignore-errors
     (let ((*clipboard-sending* t))
       (gir:invoke ((clipboard-of *clipboard-editor*) 'set-text) string))
     (setf *clipboard-stale* nil))))

(setf *kill-send-function* #'send-to-clipboard)

(defun use-clipboard (editor)
  "Note that EDITOR is the one the clipboard is asked of, and watch the
clipboard if that was not done yet."
  (setf *clipboard-editor* editor)
  (ignore-errors (watch-clipboard editor)))

(defun text-of (editor)
  "Return the buffer that EDITOR, a widget, edits."
  (editor-buffer (editor-state editor)))

(defun point-of (editor)
  "Return the offset of the cursor of EDITOR."
  (editor-point (editor-state editor)))

(defun kill-offsets (editor start end &key backward)
  "Kill the text of EDITOR from START up to END onto the kill ring, and
give up the mark. BACKWARD is true for a kill that goes back from the
cursor, which joins the one before it at its start."
  (use-clipboard editor)
  (kill-region (text-of editor) start end :backward backward)
  (give-up-mark editor))

(defun word-offset (editor step)
  "Return the offset a word on from the cursor of EDITOR, STEP being 1 or
-1, as GTK counts words, leaving the cursor where it was."
  (let ((sbuf (sbuf-of editor))
        (here (point-of editor)))
    (emit editor "move-cursor" +words+ step 0)
    (let ((there (gir:property sbuf "cursor-position")))
      (place-point editor here)
      there)))

(define-editing :editor-kill-word "M-d" "Kill to the end of the word."
    (editor)
  (give-up-mark editor)
  (let ((here (point-of editor))
        (there (word-offset editor 1)))
    (kill-offsets editor here there)))

(define-editing :editor-backward-kill-word "M-BackSpace"
  "Kill back to the start of the word." (editor)
  (give-up-mark editor)
  (let ((here (point-of editor))
        (there (word-offset editor -1)))
    (kill-offsets editor there here :backward t)))

(define-editing :editor-kill-line "C-k"
  "Kill to the end of the line, or the line break when there is nothing
left of it; what is killed goes on the kill ring, and the clipboard."
  (editor)
  (give-up-mark editor)
  (use-clipboard editor)
  (unless (and *kill-line-hook* (funcall *kill-line-hook* view))
    (let ((here (point-of editor)))
      (kill-offsets editor here (line-kill-end (text-of editor) here)))))

(define-editing :editor-kill-region "C-w"
  "Kill the region, which the mark and the cursor are the ends of; it goes
on the kill ring, and the clipboard." (editor)
  (if (and (rectangle-mark-p editor) *rectangle-kill*)
      (funcall *rectangle-kill* editor)
      (multiple-value-bind (start end) (selection-offsets editor)
        (if (and start (< start end))
            (kill-offsets editor start end)
            (give-up-mark editor)))))

(define-editing :editor-copy-region "M-w"
  "Copy the region to the kill ring, and the clipboard." (editor)
  (if (and (rectangle-mark-p editor) *rectangle-copy*)
      (funcall *rectangle-copy* editor)
      (progn
        (use-clipboard editor)
        (multiple-value-bind (start end) (selection-offsets editor)
          (when (and start (< start end))
            (copy-region-as-kill (text-of editor) start end)))
        (give-up-mark editor))))

(defun cancel-paste ()
  "Forget a paste that was waiting for the text of the clipboard."
  (when *pending-paste*
    (remove-change-hook (first *pending-paste*) (second *pending-paste*))
    (setf *pending-paste* nil)))

(defun paste-from-program (editor)
  "Have GTK put in what another program put on the clipboard, which it
does when it can, and take that text onto the kill ring as it comes in,
so that it can be yanked again, and M-y can replace it."
  (cancel-paste)
  (let* ((buffer (text-of editor))
         (hook nil))
    (setf hook
          (add-change-hook
           buffer
           (lambda (buffer start deleted inserted origin)
             (declare (ignore deleted))
             (when (and (plusp (length inserted))
                        (not (member origin '(:undo :program :reload))))
               (cancel-paste)
               (kill-receive inserted)
               (note-yank buffer start (+ start (length inserted)))
               (setf *clipboard-stale* nil)))))
    (setf *pending-paste* (list buffer hook))
    (emit editor "paste-clipboard")))

(define-editing :editor-yank "C-y"
  "Put the newest entry of the kill ring at the cursor. What another
program put on the clipboard since is put in instead, and joins the ring."
  (editor)
  (use-clipboard editor)
  (cond (*clipboard-stale* (paste-from-program editor))
        ((null (yank (text-of editor) (point-of editor)))
         (say (browser-view-frame view) "The kill ring is empty"))))

(define-editing :editor-yank-pop "M-y"
  "After a yank, replace the text it put in with the entry before it on
the kill ring." (editor)
  (multiple-value-bind (end reason)
      (yank-pop (text-of editor) (point-of editor))
    (unless end
      (say (browser-view-frame view)
           (if (eq reason :empty)
               "The kill ring is empty"
               "The last command was not a yank")))))

(define-editing :editor-undo "C-/" "Undo the last change." (editor)
  (let ((place (buffer-undo (editor-buffer (editor-state editor)))))
    (if place
        (place-point editor place)
        (say (browser-view-frame view) "No further undo information"))))

(define-editing :editor-redo "C-?" "Make again the change that undo took
back." (editor)
  (let ((place (buffer-redo (editor-buffer (editor-state editor)))))
    (if place
        (place-point editor place)
        (say (browser-view-frame view) "Nothing to redo"))))

(define-editing :editor-set-mark "C-SPC"
  "Set the mark at the cursor: moving extends the region until the mark
is given up, with C-g." (editor)
  (give-up-mark editor)
  (set-mark (editor-state editor)))

(define-command :editor-quit (view)
  "Give up the mark, if there is one."
  (let ((editor (editor-of view)))
    (if (and editor (mark-set-p editor))
        (progn (give-up-mark editor) t)
        :pass)))

(bind-key :editor "C-g" :editor-quit)

(defun place-point (editor offset)
  "Put the cursor of EDITOR at the character OFFSET, with nothing
selected."
  (let ((sbuf (sbuf-of editor)))
    (gir:invoke (sbuf 'place-cursor) (iter-at sbuf offset))))

(defun select-offsets (editor insert bound)
  "Select the text of EDITOR between the characters INSERT and BOUND,
with the cursor at INSERT."
  (let ((sbuf (sbuf-of editor)))
    (gir:invoke (sbuf 'select-range) (iter-at sbuf insert)
                (iter-at sbuf bound))))

(defun selection-offsets (editor)
  "Return the start and the end offset of the selection of EDITOR, or NIL
when there is none."
  (let ((bounds (multiple-value-list
                 (gir:invoke ((sbuf-of editor) 'get-selection-bounds)))))
    (when (first bounds)
      (values (gir:invoke ((second bounds) 'get-offset))
              (gir:invoke ((third bounds) 'get-offset))))))

(defun editor-key (view keyval state)
  "Do what the key with the key value KEYVAL does in the text of VIEW, if
it does anything: what the :AUTO-FILL keymap has for it when the text
breaks its lines, what the keymaps of its mode have for it, the nearest
mode first, else what the :EDITOR keymap has. Return true if it did."
  (or (and (buffer-setting (browser-view-buffer view) :auto-fill)
           (run-key :auto-fill keyval state view))
      (some (lambda (keymap) (run-key keymap keyval state view))
            (mode-keymaps (buffer-mode (browser-view-buffer view))))
      (run-key :editor keyval state view)))

(defun toggle-buffer-setting (view name words)
  "Turn the setting NAME, which is true or false, around for the text of
VIEW alone, show it in every pane that has the text, and say what it is
now, in WORDS, such as \"Word wrap\". Return true when VIEW has a text."
  (let ((buffer (browser-view-buffer view)))
    (when (eq (buffer-kind buffer) :text)
      (setf (buffer-setting buffer name) (not (buffer-setting buffer name)))
      (refresh-editor-settings)
      (say (browser-view-frame view)
           (format nil "~A is ~:[off~;on~] in this text" words
                   (buffer-setting buffer name)))
      t)))

(define-command :toggle-word-wrap (view)
  "Wrap the lines of this text at the window, or stop wrapping them."
  (or (toggle-buffer-setting view :word-wrap "Word wrap") :pass))

(define-command :toggle-line-numbers (view)
  "Show the numbers of the lines of this text, or hide them."
  (or (toggle-buffer-setting view :line-numbers "Line numbers") :pass))


;;; Hard wrapping

(defparameter *fill-window* 20000
  "How many characters on each side of the cursor are looked at to fill,
in a text with more than twice that, so that a huge text is not copied for
each space typed.")

(defun fill-text (buffer point)
  "Return the text of BUFFER to fill at POINT, which is all of it, or a
part of it of whole lines about POINT when it is large, and the offset
of that part in the text."
  (if (<= (buffer-size buffer) (* 2 *fill-window*))
      (values (buffer-string buffer) 0)
      (let* ((from (max 0 (- point *fill-window*)))
             (to (min (buffer-size buffer) (+ point *fill-window*)))
             (text (buffer-string buffer from to))
             (skip (if (zerop from) 0
                       (let ((newline (position #\Newline text)))
                         (if newline (1+ newline) 0)))))
        (values (subseq text skip) (+ from skip)))))

(defun word-count-before (text end)
  "Return how many characters of TEXT before END are not blank."
  (count-if-not (lambda (c) (member c '(#\Space #\Tab #\Newline)))
                text :end end))

(defun place-after-words (new count)
  "Return the offset in NEW after COUNT characters that are not blank."
  (let ((seen 0))
    (dotimes (i (length new) (length new))
      (when (= seen count) (return i))
      (unless (member (char new i) '(#\Space #\Tab #\Newline))
        (incf seen)))))

(define-editing :fill-paragraph "M-q" "Fill the paragraph at the cursor:
set its lines to the fill column, as Emacs does. In Lisp it is a comment or
a docstring, and in Markdown a paragraph, a list item or a quote."
    (editor)
  (let* ((state (editor-state editor))
         (buffer (editor-buffer state))
         (point (editor-point state)))
    (multiple-value-bind (text offset) (fill-text buffer point)
      (multiple-value-bind (start end new)
          (fill-paragraph-region (buffer-setting buffer :fill-style) text
                                 (- point offset)
                                 (buffer-setting buffer :fill-column))
        (cond
          (start
           (let ((count (if (<= start (- point offset) end)
                            (word-count-before (subseq text start end)
                                               (- point offset start))
                            nil)))
             (with-change-group (buffer)
               (buffer-replace buffer (+ offset start) (+ offset end) new))
             (place-point editor
                          (if count
                              (+ offset start (place-after-words new count))
                              (min point (buffer-size buffer))))))
          (t (say (browser-view-frame view)
                  "Nothing to fill here")))))))

(defun break-line-for-space (editor)
  "Break the line of EDITOR at the cursor when a space typed there would go
past the fill column, and then type the space, and return true. NIL when
the line is not to be broken, so that the space is typed as it is."
  (let* ((state (editor-state editor))
         (buffer (editor-buffer state))
         (point (editor-point state)))
    (when (and (null (selection-offsets editor))
               (> (buffer-setting buffer :fill-column)
                  0))
      (multiple-value-bind (text offset) (fill-text buffer point)
        (multiple-value-bind (start end prefix)
            (fill-break (buffer-setting buffer :fill-style) text
                        (- point offset)
                        (buffer-setting buffer :fill-column))
          (when start
            (with-change-group (buffer)
              (buffer-replace buffer (+ offset start) (+ offset end)
                              (concatenate 'string (string #\Newline)
                                           prefix))
              (buffer-insert buffer (editor-point state) " "))
            t))))))

(define-command :auto-fill-space (view)
  "Type a space, but first break the line if it is past the fill column."
  (let ((editor (editor-of view)))
    (if (and editor (eq (buffer-kind (browser-view-buffer view)) :text)
             (break-line-for-space editor))
        t
        :pass)))

(bind-key :auto-fill "SPC" :auto-fill-space)

(define-command :toggle-auto-fill (view)
  "Break the lines of this text at the fill column as they are typed, or
stop doing it."
  (or (toggle-buffer-setting view :auto-fill "Auto fill") :pass))

(defun connect-editor-keys (source window)
  "Make the keys of this file work in WINDOW for the view that SOURCE
stands for, while its text has the focus, and no key of a prefix, as
Control+X, is waited for, nor is a question open or a location typed."
  (connect-keys window
                (lambda (keyval state)
                  (let* ((view (resolve-view source))
                         (frame (browser-view-frame view))
                         (editor (editor-of view)))
                    (when (and editor
                               (member (buffer-kind (browser-view-buffer
                                                     view))
                                       '(:text :messages))
                               (not (and frame (frame-prefix frame)))
                               (not (typing-p view))
                               (not (browser-view-prompt view))
                               (gir:property editor "has-focus"))
                      (editor-key view keyval state))))))
