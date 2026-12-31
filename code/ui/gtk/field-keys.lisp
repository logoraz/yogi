(defpackage :yogi/ui/gtk/field-keys
  (:use :cl)
  (:import-from :gtk
                #:connect
                #:editable-position
                #:editable-select-region
                #:editable-selection-bounds
                #:editable-text
                #:text-view-buffer)
  (:import-from :yogi/core/kill
                #:current-kill
                #:kill-new
                #:kill-receive)
  (:import-from :yogi/core/keymap
                #:chord-string)
  (:import-from :yogi/workbench/editor
                #:*clipboard-stale*
                #:use-clipboard)
  (:import-from :yogi/workbench/find
                #:field-edit
                #:text-edit)
  (:export #:entry-key-handler
           #:view-key-handler)
  (:documentation "Emacs keys for a text entry and for a text view: moving,
killing and yanking text, and the mark."))

(in-package :yogi/ui/gtk/field-keys)


;;; Code:

(defvar *entry-marks* (make-hash-table :test #'eq :weakness :key)
  "For each entry that has a mark, as C-SPC sets it, the place of it.")

(defvar *editing-entry* nil
  "True while an Emacs key changes the text of an entry, as against the
user typing in it.")

(defparameter *entry-actions*
  '(("C-f" . :forward-char) ("C-b" . :backward-char)
    ("C-a" . :line-start) ("C-e" . :line-end)
    ("M-f" . :forward-word) ("M-b" . :backward-word)
    ("C-d" . :delete-char) ("C-k" . :kill-line)
    ("M-d" . :kill-word) ("M-BackSpace" . :backward-kill-word)
    ("C-SPC" . :set-mark) ("C-w" . :kill-region) ("C-y" . :yank))
  "The keys that edit an entry as Emacs does, with the action of each.
They are the ones of the entries of the find bar.")

(defparameter *motions*
  '(:forward-char :backward-char :line-start :line-end :forward-word
    :backward-word)
  "The actions that only move the cursor, which keep the mark.")

(defun entry-region (entry)
  "Return the start and the end of the region of ENTRY: between the mark
and the cursor, or what is selected with the pointer. NIL when none."
  (let ((mark (gethash entry *entry-marks*))
        (position (editable-position entry)))
    (if mark
        (values (min mark position) (max mark position))
        (multiple-value-bind (selected start end)
            (editable-selection-bounds entry)
          (and selected (< start end) (values start end))))))

(defun put-entry (entry text position mark)
  "Make TEXT what ENTRY holds, with the cursor at POSITION and the text
between MARK and POSITION selected when MARK is not NIL."
  (let ((*editing-entry* t))
    (unless (string= text (editable-text entry))
      (setf (editable-text entry) text))
    (setf (editable-position entry) position)
    (when mark
      (editable-select-region entry mark position))))

(defun insert-in-entry (entry string)
  "Put STRING in ENTRY at the cursor, in place of the region if there is
one, and leave the cursor after it."
  (let ((text (editable-text entry)))
    (multiple-value-bind (start end) (entry-region entry)
      (let ((start (or start (editable-position entry)))
            (end (or end (editable-position entry))))
        (remhash entry *entry-marks*)
        (put-entry entry
                   (concatenate 'string (subseq text 0 start) string
                                (subseq text end))
                   (+ start (length string))
                   nil)))))

(defun emit-paste (entry)
  "Have the text inside ENTRY paste what is on the clipboard, as Control+V
does, by emitting its paste-clipboard signal. GtkEntry has no such action
of its own; the text widget that it holds does."
  (let ((pointer (gir::this-of (gir:invoke (entry 'get-delegate))))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (cffi:foreign-funcall-pointer name () :pointer pointer
                                          :string "paste-clipboard"
                                          :void)))

(defun paste-from-program (entry)
  "Have GTK put in ENTRY what another program put on the clipboard, and
take that text onto the kill ring when it has come in, so that it can be
yanked again."
  (let ((before (editable-text entry))
        (start (editable-position entry)))
    (setf *clipboard-stale* nil)
    (emit-paste entry)
    (glib:timeout-add
     150
     (lambda ()
       (let ((grew (- (length (editable-text entry)) (length before))))
         (when (plusp grew)
           (kill-receive (subseq (editable-text entry) start
                                 (+ start grew)))))
       nil))))

(defun yank-in-entry (entry)
  "Put the newest entry of the kill ring in ENTRY, or, when another
program put something on the clipboard since, that."
  (use-clipboard entry)
  (if *clipboard-stale*
      (paste-from-program entry)
      (let ((kill (current-kill 0)))
        (when kill
          (insert-in-entry entry kill)))))

(defun edit-entry (entry action)
  "Do the Emacs key ACTION in ENTRY: one that FIELD-EDIT does, or
:SET-MARK, :KILL-REGION or :YANK. Kills go on the kill ring, and so on
the clipboard. Return true."
  (use-clipboard entry)
  (let* ((text (editable-text entry))
         (position (editable-position entry))
         (mark (let ((mark (gethash entry *entry-marks*)))
                 (and mark (<= mark (length text)) mark)))
         (new text) (new-position position) (new-mark mark))
    (case action
      (:set-mark (setf new-mark position))
      (:kill-region
       (multiple-value-bind (start end) (entry-region entry)
         (when (and start (< start end))
           (kill-new (subseq text start end))
           (setf new (concatenate 'string (subseq text 0 start)
                                  (subseq text end))
                 new-position start)))
       (setf new-mark nil))
      (:yank
       (remhash entry *entry-marks*)
       (yank-in-entry entry)
       (setf new-mark :done))
      (t
       (multiple-value-bind (edited at killed)
           (field-edit text position action)
         (setf new edited
               new-position at)
         (cond (killed (kill-new killed)
                       (setf new-mark nil))
               ((not (member action *motions*))
                (setf new-mark nil))))))
    (unless (eq new-mark :done)
      (if new-mark
          (setf (gethash entry *entry-marks*) new-mark)
          (remhash entry *entry-marks*))
      (put-entry entry new new-position
                 (and new-mark (min new-mark (length new)))))
    t))

(defun entry-key-handler (entry)
  "Return a key handler, for CONNECT-KEYS, that edits ENTRY with the keys
of *ENTRY-ACTIONS*, as Emacs does, and uses them up. An entry that hides
what is typed in it takes none, as what it holds is not for the kill ring.
Typing in ENTRY gives up the mark."
  (connect entry "changed"
           (lambda (entry)
             (unless *editing-entry*
               (remhash entry *entry-marks*))))
  (lambda (keyval state)
    (let ((action (cdr (assoc (chord-string keyval state) *entry-actions*
                              :test #'equal))))
      (and action
           (gir:property entry "visibility")
           (edit-entry entry action)))))

;;; Text views

(defvar *view-marks* (make-hash-table :test #'eq :weakness :key)
  "For each text view that has a mark, as C-SPC sets it, the place of it.")

(defparameter *view-actions*
  (append *entry-actions*
          '(("C-n" . :next-line) ("C-p" . :previous-line)
            ("M-w" . :copy-region)))
  "The keys that edit a text view as Emacs does: those of the entries, and
the keys for the lines and for copying.")

(defun view-text (view)
  "Return the text that VIEW holds."
  (gir:property (text-view-buffer view) "text"))

(defun view-position (view)
  "Return the offset of the cursor of VIEW."
  (gir:property (text-view-buffer view) "cursor-position"))

(defun view-iter (view offset)
  "Return the iterator of VIEW at the character OFFSET."
  (nth-value 1 (gir:invoke ((text-view-buffer view) 'get-iter-at-offset)
                           offset)))

(defun view-region (view)
  "Return the start and the end of the region of VIEW: between the mark
and the cursor, or what is selected with the pointer. NIL when none."
  (let ((mark (gethash view *view-marks*))
        (position (view-position view)))
    (if mark
        (values (min mark position) (max mark position))
        (let ((bounds (multiple-value-list
                       (gir:invoke ((text-view-buffer view)
                                    'get-selection-bounds)))))
          (when (first bounds)
            (let ((one (gir:invoke ((second bounds) 'get-offset)))
                  (two (gir:invoke ((third bounds) 'get-offset))))
              (and (< one two) (values (min one two) (max one two)))))))))

(defun put-view (view text position mark)
  "Make TEXT what VIEW holds, changing only the part that differs, with the
cursor at POSITION and the text between MARK and POSITION selected when
MARK is not NIL."
  (let* ((*editing-entry* t)
         (buffer (text-view-buffer view))
         (old (view-text view))
         (start (mismatch old text)))
    (when start
      (let* ((old-end (mismatch old text :from-end t :start1 start
                                         :start2 start))
             (new-end (- (length text) (- (length old) old-end))))
        (gir:invoke (buffer 'delete) (view-iter view start)
                    (view-iter view old-end))
        (gir:invoke (buffer 'insert) (view-iter view start)
                    (subseq text start new-end) -1)))
    (if mark
        (gir:invoke (buffer 'select-range) (view-iter view position)
                    (view-iter view mark))
        (gir:invoke (buffer 'place-cursor) (view-iter view position)))
    (gir:invoke (view 'scroll-mark-onscreen)
                (gir:invoke (buffer 'get-insert)))))

(defun insert-in-view (view string)
  "Put STRING in VIEW at the cursor, in place of the region if there is
one, and leave the cursor after it."
  (let ((text (view-text view)))
    (multiple-value-bind (start end) (view-region view)
      (let ((start (or start (view-position view)))
            (end (or end (view-position view))))
        (remhash view *view-marks*)
        (put-view view
                  (concatenate 'string (subseq text 0 start) string
                               (subseq text end))
                  (+ start (length string))
                  nil)))))

(defun emit-view (view signal &rest integers)
  "Emit SIGNAL, a string, on the text view VIEW, with INTEGERS as its
arguments, of which there are none or three."
  (let ((pointer (gir::this-of view))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (if integers
        (cffi:foreign-funcall-pointer name () :pointer pointer
                                              :string signal
                                              :int (first integers)
                                              :int (second integers)
                                              :int (third integers)
                                              :void)
        (cffi:foreign-funcall-pointer name () :pointer pointer
                                              :string signal :void))))

(defun paste-in-view (view)
  "Have GTK put in VIEW what another program put on the clipboard, and
take that text onto the kill ring when it has come in."
  (let ((before (view-text view))
        (start (view-position view)))
    (setf *clipboard-stale* nil)
    (emit-view view "paste-clipboard")
    (glib:timeout-add
     150
     (lambda ()
       (let ((grew (- (length (view-text view)) (length before))))
         (when (plusp grew)
           (kill-receive (subseq (view-text view) start (+ start grew)))))
       nil))))

(defun yank-in-view (view)
  "Put the newest entry of the kill ring in VIEW, or, when another program
put something on the clipboard since, that."
  (use-clipboard view)
  (if *clipboard-stale*
      (paste-in-view view)
      (let ((kill (current-kill 0)))
        (when kill
          (insert-in-view view kill)))))

(defun move-view-lines (view step)
  "Move the cursor of VIEW STEP lines, 1 or -1, keeping the mark."
  (emit-view view "move-cursor" 3 step 0)
  (let ((mark (gethash view *view-marks*)))
    (when mark
      (put-view view (view-text view) (view-position view)
                (min mark (length (view-text view)))))))

(defun edit-view (view action)
  "Do the Emacs key ACTION in VIEW, a text view: one that TEXT-EDIT does,
or :SET-MARK, :KILL-REGION, :COPY-REGION, :YANK, :NEXT-LINE or
:PREVIOUS-LINE. Kills and copies go on the kill ring, and so on the
clipboard. Return true."
  (use-clipboard view)
  (let* ((text (view-text view))
         (position (view-position view))
         (mark (let ((mark (gethash view *view-marks*)))
                 (and mark (<= mark (length text)) mark)))
         (new text) (new-position position) (new-mark mark))
    (case action
      (:next-line (move-view-lines view 1) (setf new-mark :done))
      (:previous-line (move-view-lines view -1) (setf new-mark :done))
      (:set-mark (setf new-mark position))
      (:copy-region
       (multiple-value-bind (start end) (view-region view)
         (when (and start (< start end))
           (kill-new (subseq text start end))))
       (setf new-mark nil))
      (:kill-region
       (multiple-value-bind (start end) (view-region view)
         (when (and start (< start end))
           (kill-new (subseq text start end))
           (setf new (concatenate 'string (subseq text 0 start)
                                  (subseq text end))
                 new-position start)))
       (setf new-mark nil))
      (:yank
       (remhash view *view-marks*)
       (yank-in-view view)
       (setf new-mark :done))
      (t
       (multiple-value-bind (edited at killed)
           (text-edit text position action)
         (setf new edited
               new-position at)
         (cond ((and killed (plusp (length killed)))
                (kill-new killed)
                (setf new-mark nil))
               ((not (member action *motions*))
                (setf new-mark nil))))))
    (unless (eq new-mark :done)
      (if new-mark
          (setf (gethash view *view-marks*) new-mark)
          (remhash view *view-marks*))
      (put-view view new new-position
                (and new-mark (min new-mark (length new)))))
    t))

(defun view-key-handler (view)
  "Return a key handler, for the key controller of the text view VIEW,
that edits it with the keys of *VIEW-ACTIONS*, as Emacs does, and uses
them up. Typing in VIEW gives up the mark."
  (connect (text-view-buffer view) "changed"
           (lambda (buffer)
             (declare (ignore buffer))
             (unless *editing-entry*
               (remhash view *view-marks*))))
  (lambda (keyval state)
    (let ((action (cdr (assoc (chord-string keyval state) *view-actions*
                              :test #'equal))))
      (and action
           (edit-view view action)))))
