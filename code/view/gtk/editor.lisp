(defpackage :yogi/view/gtk/editor
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-redo
                #:buffer-undo
                #:clear-mark
                #:editor-buffer
                #:editor-mark-kind
                #:set-mark)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-key)
  (:import-from :yogi/view/gtk/buffer-view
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
kill, gives it up. The kills use the clipboard of the desktop as the
kill ring.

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

(define-editing :editor-kill-word "M-d" "Delete to the end of the word."
    (editor)
  (emit editor "delete-from-cursor" +delete-word-ends+ 1))

(define-editing :editor-backward-kill-word "M-BackSpace"
  "Delete back to the start of the word." (editor)
  (emit editor "delete-from-cursor" +delete-word-ends+ -1))

(define-editing :editor-kill-line "C-k"
  "Kill to the end of the line, or the line break when there is nothing
left of it; what is killed is put on the clipboard." (editor)
  (give-up-mark editor)
  (unless (and *kill-line-hook* (funcall *kill-line-hook* view))
    (emit editor "move-cursor" +paragraph-ends+ 1 1)
    (unless (gir:property (sbuf-of editor) "has-selection")
      (emit editor "move-cursor" +logical-positions+ 1 1))
    (emit editor "cut-clipboard")))

(define-editing :editor-kill-region "C-w"
  "Kill the region, which the mark and the cursor are the ends of; it is
put on the clipboard." (editor)
  (if (and (rectangle-mark-p editor) *rectangle-kill*)
      (funcall *rectangle-kill* editor)
      (progn (emit editor "cut-clipboard")
             (give-up-mark editor))))

(define-editing :editor-copy-region "M-w"
  "Copy the region to the clipboard." (editor)
  (if (and (rectangle-mark-p editor) *rectangle-copy*)
      (funcall *rectangle-copy* editor)
      (progn (emit editor "copy-clipboard")
             (give-up-mark editor))))

(define-editing :editor-yank "C-y" "Put what is on the clipboard at the
cursor." (editor)
  (emit editor "paste-clipboard"))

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
  "Do what the key with the key value KEYVAL does in the text of VIEW,
as the :EDITOR keymap has it, if it does anything. Return true if it
did."
  (run-key :editor keyval state view))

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
