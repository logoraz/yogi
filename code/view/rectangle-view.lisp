(defpackage :yogi/view/rectangle-view
  (:use :cl)
  (:import-from :yogi/base/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/base/rectangle
                #:clear-edits
                #:delete-edits
                #:open-edits
                #:rectangle-lines
                #:rectangle-spans
                #:rectangle-width
                #:string-edits
                #:yank-edits)
  (:import-from :yogi/view/browser-view
                #:browser-view-frame)
  (:import-from :yogi/view/editor
                #:*mark-listeners*
                #:*marks*
                #:*rectangle-copy*
                #:*rectangle-kill*
                #:editor-buffer
                #:editor-of
                #:give-up-mark)
  (:import-from :yogi/view/frame
                #:frame-active
                #:say)
  (:import-from :yogi/view/minibuffer
                #:ask-text)
  (:import-from :yogi/view/palette
                #:nord-color)
  (:export #:*killed-rectangle*)
  (:documentation "Rectangles of text, the columns between the mark and
the cursor on each line from one to the other, as Emacs has them.

C-x SPC sets the mark and starts a rectangle: moving shows the rectangle
between the mark and the cursor, and C-g gives it up. C-w kills it, M-w
copies it, and C-x C-x swaps the cursor and the mark. The commands of
C-x r work on the rectangle, or on the region when it is an ordinary
one: k kills, M-w copies, d deletes, c clears to blanks, o opens it with
blanks, t replaces it with a string, y yanks the last rectangle killed.
Lines too short for a rectangle are left out of it."))

(in-package :yogi/view/rectangle-view)


;;; Code:

(defvar *killed-rectangle* '()
  "The lines of the rectangle that was last killed or copied.")

(defvar *tags* (make-hash-table :test #'eq :weakness :key)
  "The tag that shows the rectangle, for each GtkTextBuffer.")

(defvar *watched* (make-hash-table :test #'eq :weakness :key)
  "The editors whose cursor is watched, to show their rectangle.")

(defun iter-at (sbuf offset)
  "Return the iterator of SBUF at the character OFFSET."
  (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset) offset)))

(defun buffer-string (sbuf)
  "Return the text of SBUF."
  (gir:property sbuf "text"))

(defun cursor-offset (sbuf)
  "Return the offset of the cursor in SBUF."
  (gir:property sbuf "cursor-position"))

(defun rectangle-tag (sbuf)
  "Return the tag that shades the rectangle in SBUF, made the first time
it is asked for."
  (or (gethash sbuf *tags*)
      (let* ((gtk (gir:require-namespace "Gtk" "4.0"))
             (tag (gir:invoke (gtk "TextTag" 'new) nil)))
        (setf (gir:property tag "background") (nord-color :nord3))
        (gir:invoke ((gir:invoke (sbuf 'get-tag-table)) 'add) tag)
        (setf (gethash sbuf *tags*) tag))))

(defun corners (editor)
  "Return the two corners of the region of EDITOR, the offsets of its mark
and its cursor, or NIL when it has none. A region that is not a
rectangle has the mark where the selection ends that is not the cursor."
  (let* ((sbuf (editor-buffer editor))
         (mark (gethash editor *marks*))
         (cursor (cursor-offset sbuf)))
    (cond ((integerp mark) (values mark cursor))
          (mark
           (let ((bounds (multiple-value-list
                          (gir:invoke (sbuf 'get-selection-bounds)))))
             (when (first bounds)
               (let ((start (gir:property (second bounds) "offset"))
                     (end (gir:property (third bounds) "offset")))
                 (values (if (= cursor start) end start) cursor))))))))

(defun paint (editor)
  "Shade the rectangle of EDITOR, and nothing else, or nothing when its
region is not a rectangle."
  (let* ((sbuf (editor-buffer editor))
         (tag (rectangle-tag sbuf))
         (text (buffer-string sbuf))
         (mark (gethash editor *marks*)))
    (gir:invoke (sbuf 'remove-tag) tag (iter-at sbuf 0)
                (iter-at sbuf (length text)))
    (when (integerp mark)
      (loop :for (start end)
              :in (rectangle-spans text mark (cursor-offset sbuf))
            :when (< start end)
              :do (gir:invoke (sbuf 'apply-tag) tag (iter-at sbuf start)
                              (iter-at sbuf end))))))

(defun watch (editor)
  "Shade the rectangle of EDITOR again whenever its cursor moves."
  (unless (gethash editor *watched*)
    (setf (gethash editor *watched*) t)
    (gtk:connect (editor-buffer editor) "notify::cursor-position"
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (when (integerp (gethash editor *marks*))
                     (paint editor))))))

(pushnew (lambda (editor)
           (when (gethash (editor-buffer editor) *tags*)
             (paint editor)))
         *mark-listeners*)

(defun do-edits (sbuf edits)
  "Do EDITS, as APPLY-EDITS has them, in SBUF as one change, the last
first so that none moves the next, and the ones at one offset in the
order they are in."
  (gir:invoke (sbuf 'begin-user-action))
  (dolist (edit (stable-sort (reverse edits) #'> :key #'first))
    (destructuring-bind (offset delete insert) edit
      (when (plusp delete)
        (gir:invoke (sbuf 'delete) (iter-at sbuf offset)
                    (iter-at sbuf (+ offset delete))))
      (when (plusp (length insert))
        (gir:invoke (sbuf 'insert) (iter-at sbuf offset) insert -1))))
  (gir:invoke (sbuf 'end-user-action)))

(defun with-rectangle (view function)
  "Call FUNCTION with the editor of VIEW, the text, the spans of its
rectangle and the width of it, and then give up the mark. Say so when
there is no text or no region. Return true."
  (let ((editor (editor-of view)))
    (if (null editor)
        (say (browser-view-frame view) "No text here")
        (multiple-value-bind (mark point) (corners editor)
          (if (null mark)
              (say (browser-view-frame view) "No region")
              (let* ((text (buffer-string (editor-buffer editor)))
                     (spans (rectangle-spans text mark point)))
                (funcall function editor text spans
                         (rectangle-width text mark point))
                (give-up-mark editor)))))
    t))


;;; Commands

(defun copy-rectangle (editor text spans)
  "Keep the lines of SPANS in TEXT as the last rectangle killed."
  (declare (ignore editor))
  (setf *killed-rectangle* (rectangle-lines text spans)))

(defun kill-rectangle (editor)
  "Kill the rectangle of EDITOR: take it out, and keep it."
  (multiple-value-bind (mark point) (corners editor)
    (when mark
      (let* ((sbuf (editor-buffer editor))
             (text (buffer-string sbuf))
             (spans (rectangle-spans text mark point)))
        (copy-rectangle editor text spans)
        (do-edits sbuf (delete-edits spans))
        (give-up-mark editor)))))

(defun copy-rectangle-region (editor)
  "Keep the rectangle of EDITOR as the last killed, and leave it."
  (multiple-value-bind (mark point) (corners editor)
    (when mark
      (let ((text (buffer-string (editor-buffer editor))))
        (copy-rectangle editor text (rectangle-spans text mark point))
        (give-up-mark editor)))))

(setf *rectangle-kill* #'kill-rectangle
      *rectangle-copy* #'copy-rectangle-region)

(define-command :rectangle-mark (frame)
  "Set the mark, and start a rectangle between it and the cursor."
  (let ((editor (editor-of (frame-active frame))))
    (if editor
        (progn (give-up-mark editor)
               (setf (gethash editor *marks*)
                     (cursor-offset (editor-buffer editor)))
               (watch editor)
               (paint editor))
        (say frame "No text here"))
    t))

(define-command :exchange-point-and-mark (frame)
  "Put the cursor where the mark is, and the mark where the cursor was."
  (let ((editor (editor-of (frame-active frame))))
    (if (null editor)
        (say frame "No text here")
        (multiple-value-bind (mark point) (corners editor)
          (if (null mark)
              (say frame "No mark set")
              (let ((sbuf (editor-buffer editor)))
                (if (integerp (gethash editor *marks*))
                    (progn
                      (setf (gethash editor *marks*) point)
                      (gir:invoke (sbuf 'place-cursor)
                                  (iter-at sbuf mark)))
                    (gir:invoke (sbuf 'select-range) (iter-at sbuf mark)
                                (iter-at sbuf point)))))))
    t))

(define-command :kill-rectangle (frame)
  "Kill the rectangle: take it out of the text, and keep it."
  (with-rectangle (frame-active frame)
    (lambda (editor text spans width)
      (declare (ignore width))
      (copy-rectangle editor text spans)
      (do-edits (editor-buffer editor) (delete-edits spans)))))

(define-command :copy-rectangle (frame)
  "Keep the rectangle as the last killed, and leave the text as it is."
  (with-rectangle (frame-active frame)
    (lambda (editor text spans width)
      (declare (ignore width))
      (copy-rectangle editor text spans))))

(define-command :delete-rectangle (frame)
  "Take the rectangle out of the text, and do not keep it."
  (with-rectangle (frame-active frame)
    (lambda (editor text spans width)
      (declare (ignore text width))
      (do-edits (editor-buffer editor) (delete-edits spans)))))

(define-command :clear-rectangle (frame)
  "Put blanks where the rectangle is."
  (with-rectangle (frame-active frame)
    (lambda (editor text spans width)
      (declare (ignore text width))
      (do-edits (editor-buffer editor) (clear-edits spans)))))

(define-command :open-rectangle (frame)
  "Put blanks as wide as the rectangle at its left edge, which moves what
was there to the right."
  (with-rectangle (frame-active frame)
    (lambda (editor text spans width)
      (declare (ignore text))
      (do-edits (editor-buffer editor) (open-edits spans width)))))

(define-command :string-rectangle (frame)
  "Ask for a string, and put it in place of the rectangle on each line."
  (let* ((view (frame-active frame))
         (editor (editor-of view)))
    (cond ((null editor) (say frame "No text here"))
          ((not (corners editor)) (say frame "No region"))
          (t (multiple-value-bind (mark point) (corners editor)
               (let* ((text (buffer-string (editor-buffer editor)))
                      (spans (rectangle-spans text mark point)))
                 (ask-text view "String rectangle:"
                           (lambda (string)
                             (do-edits (editor-buffer editor)
                               (string-edits spans string))
                             (give-up-mark editor)))))))
    t))

(define-command :yank-rectangle (frame)
  "Put the last rectangle killed in the text, its top left corner at the
cursor."
  (let ((editor (editor-of (frame-active frame))))
    (cond ((null editor) (say frame "No text here"))
          ((null *killed-rectangle*) (say frame "No rectangle killed"))
          (t (let* ((sbuf (editor-buffer editor))
                    (text (buffer-string sbuf)))
               (do-edits sbuf (yank-edits text (cursor-offset sbuf)
                                          *killed-rectangle*)))))
    t))

(bind-key :frame "C-x SPC" :rectangle-mark)
(bind-key :frame "C-x C-x" :exchange-point-and-mark)
(bind-key :frame "C-x r k" :kill-rectangle)
(bind-key :frame "C-x r M-w" :copy-rectangle)
(bind-key :frame "C-x r d" :delete-rectangle)
(bind-key :frame "C-x r c" :clear-rectangle)
(bind-key :frame "C-x r o" :open-rectangle)
(bind-key :frame "C-x r t" :string-rectangle)
(bind-key :frame "C-x r y" :yank-rectangle)
