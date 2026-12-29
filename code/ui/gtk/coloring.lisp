(defpackage :yogi/ui/gtk/coloring
  (:use :cl)
  (:import-from :gtk
                #:connect
                #:adjustment-page-size
                #:adjustment-upper
                #:adjustment-value
                #:scrolled-window-vadjustment)
  (:import-from :yogi/core/buffer
                #:buffer-decorations
                #:buffer-size
                #:buffer-store)
  (:import-from :yogi/core/highlight
                #:*max-tokenized-line*
                #:find-lexer
                #:highlight-advance
                #:highlight-window
                #:make-highlighter)
  (:import-from :yogi/core/mode
                #:buffer-mode
                #:buffer-setting
                #:mode-lexer)
  (:import-from :yogi/core/decoration
                #:decorations-in)
  (:import-from :yogi/core/text
                #:store-length
                #:store-line-count
                #:store-line-start)
  (:import-from :yogi/workbench/faces
                #:*decoration-faces*
                #:syntax-palette)
  (:import-from :yogi/ui/gtk/buffer
                #:*editor-functions*
                #:*source-buffer-functions*
                #:*window-functions*
                #:document-line
                #:iter-at
                #:restore-markers
                #:sliced-editor-p)
  (:export #:color-lines
           #:coloring-of
           #:make-coloring
           #:coloring-colored
           #:coloring-faces
           #:coloring-tags
           #:*margin-lines*)
  (:documentation "Coloring the text of a pane as it is read, a window at
a time. A text whose mode has a lexer is colored by the tokens that the
lexer gives for the lines on show and some more on each side, and what
the decorations of its buffer say, as the lines come on show and as the
text is changed, and not all of it at once, so that a large file opens and
scrolls as a small one does. The color of a kind of token is the one that
the palette of the lexer gives, and the color of a kind of decoration the
one DEFINE-DECORATION-FACE gives, both as the name of a color."))

(in-package :yogi/ui/gtk/coloring)

;;; Code:

(defvar *margin-lines* 150
  "How many lines are colored above and below those on show, at least.")

(defvar *first-lines* 200
  "How many lines are colored before the view is known.")

(defvar *advance-lines* 5000
  "How many lines an idle step reads to get at the state of a window
that is far from what is known.")

(defstruct (coloring (:constructor make-coloring (buffer sbuf highlighter
                                                  tags faces)))
  "How the text of a buffer is colored in the GtkSource buffer of one of
its editors: the BUFFER and SBUF, the HIGHLIGHTER of the buffer, the TAGS
of the kinds of token and the FACES of the kinds of decoration, as lists
of the kind and a tag. EDITOR and SCROLLER are the view and the window it is
in, once there are. COLORED is the lines that are colored, as the first
and the last, or NIL. STALE is true when the text was changed since.
PENDING and SOON are true while a look at it is asked for, when idle and
before the window is drawn."
  buffer sbuf highlighter tags faces
  editor scroller (colored nil) (stale t) (pending nil) (soon nil))

(defvar *colorings* (make-hash-table :test 'eq :weakness :key)
  "The coloring of each GtkSource buffer that has one.")

(defun coloring-of (sbuf)
  "Return the coloring of SBUF, or NIL."
  (gethash sbuf *colorings*))


;;; Coloring lines

(defconstant +bold+ 700
  "The weight of Pango for bold text.")

(defconstant +italic+ 2
  "The style of Pango for italic text.")

(defun make-tag (sbuf spec)
  "Add to SBUF a tag for SPEC, and return it. SPEC is a color, or a list
of a color and the words :BOLD and :ITALIC, for what the text is as well."
  (let ((gtk (gir:require-namespace "Gtk" "4.0"))
        (table (gir:invoke (sbuf 'get-tag-table)))
        (color (if (consp spec) (first spec) spec))
        (words (and (consp spec) (rest spec))))
    (let ((tag (gir:invoke (gtk "TextTag" 'new) nil)))
      (setf (gir:property tag "foreground") color)
      (when (member :bold words)
        (setf (gir:property tag "weight") +bold+))
      (when (member :italic words)
        (setf (gir:property tag "style") +italic+))
      (gir:invoke (table 'add) tag)
      tag)))

(defun line-offsets (buffer first last)
  "Return the offset of the start of the line FIRST of BUFFER and of the
end of the line LAST, which is that of the text for the last line."
  (let ((store (buffer-store buffer)))
    (values (store-line-start store first)
            (or (store-line-start store (1+ last))
                (store-length store)))))

(defun apply-ranges (sbuf ranges tags)
  "Apply to SBUF the tag that TAGS, a list of a kind and a tag, has for the
kind of each of RANGES, which are (START END KIND)."
  (loop :for (start end kind) :in ranges
        :for tag := (cdr (assoc kind tags))
        :when tag
          :do (gir:invoke (sbuf 'apply-tag) tag
                          (iter-at sbuf start) (iter-at sbuf end))))

(defun color-lines (coloring first last)
  "Color the lines FIRST up to LAST of the text of COLORING, and nothing
else, with what the lexer and the decorations say. Return true, or NIL when
the lines cannot be read yet because what comes before them is not."
  (let* ((buffer (coloring-buffer coloring))
         (sbuf (coloring-sbuf coloring))
         (*max-tokenized-line* (buffer-setting buffer :max-colored-line))
         (count (store-line-count (buffer-store buffer)))
         (first (max 0 (min first (1- count))))
         (last (max first (min last (1- count))))
         (size (buffer-size buffer)))
    (multiple-value-bind (tokens ready)
        (highlight-window (coloring-highlighter coloring) first last)
      (gir:invoke (sbuf 'remove-all-tags) (iter-at sbuf 0)
                  (iter-at sbuf size))
      (restore-markers sbuf)
      (setf (coloring-colored coloring) nil
            (coloring-stale coloring) nil)
      (when ready
        (apply-ranges sbuf tokens (coloring-tags coloring))
        (multiple-value-bind (from to) (line-offsets buffer first last)
          (apply-ranges sbuf
                        (mapcar (lambda (found)
                                  (list (first found) (second found)
                                        (third found)))
                                (decorations-in
                                 (buffer-decorations buffer) from to))
                        (coloring-faces coloring)))
        (setf (coloring-colored coloring) (cons first last))
        t))))


;;; What is on show

(defun line-at (editor y sbuf)
  "Return the line of the text of the buffer that is at the height Y of
EDITOR, a GtkSource view of SBUF, or NIL when that cannot be told."
  (handler-case
      (let* ((values (multiple-value-list
                      (gir:invoke (editor 'get-iter-at-location)
                                  0 (max 0 (round y)))))
             (iter (car (last values))))
        (document-line sbuf (gir:invoke (iter 'get-line))))
    (error () nil)))

(defun lines-on-show (coloring)
  "Return the first and the last line of the text that are on show in the
view of COLORING, or NIL when there is no view or it cannot be told."
  (let ((editor (coloring-editor coloring))
        (scroller (coloring-scroller coloring)))
    (when (and editor scroller)
      (let* ((adjustment (scrolled-window-vadjustment scroller))
             (top (adjustment-value adjustment))
             (page (adjustment-page-size adjustment))
             (upper (adjustment-upper adjustment))
             (count (store-line-count
                     (buffer-store (coloring-buffer coloring))))
             (sbuf (coloring-sbuf coloring))
             (whole (not (sliced-editor-p sbuf)))
             (first (or (line-at editor top sbuf)
                        (and whole (plusp upper)
                             (floor (* count top) upper))))
             (last (or (line-at editor (+ top page) sbuf)
                       (and whole (plusp upper)
                            (ceiling (* count (+ top page)) upper)))))
        (when last (setf last (min last (1- count))))
        (when (and first last)
          (values first (max first last)))))))

(defun wanted-lines (coloring)
  "Return the first and the last line that should be colored now: those on
show with a margin about them, or the first lines before it is known."
  (multiple-value-bind (first last) (lines-on-show coloring)
    (if first
        (let ((margin (max *margin-lines* (- last first))))
          (values (max 0 (- first margin)) (+ last margin)))
        (values 0 *first-lines*))))

(defun needs-coloring-p (coloring)
  "True when the lines on show are not all colored, or the text has
changed since."
  (let ((colored (coloring-colored coloring)))
    (or (coloring-stale coloring)
        (null colored)
        (multiple-value-bind (first last) (lines-on-show coloring)
          (and first
               (or (< first (car colored))
                   (> last (cdr colored))))))))

(defun recolor (coloring)
  "Color the lines that are wanted now when they need it, and keep working
at the state before them when it is far off, a step each time the main
loop is idle. Return true while there is more to do."
  (when (needs-coloring-p coloring)
    (multiple-value-bind (first last) (wanted-lines coloring)
      (unless (color-lines coloring first last)
        (let ((*max-tokenized-line*
                (buffer-setting (coloring-buffer coloring)
                                :max-colored-line)))
          (highlight-advance (coloring-highlighter coloring)
                             *advance-lines*))
        (return-from recolor t))))
  nil)

(defconstant +before-redraw+ 100
  "The priority of what is to be done once the window has laid out what it
shows, and before it draws it: just above that of the window's drawing.")

(defun color-before-redraw (coloring)
  "Color what is on show of COLORING before the window draws it again, and
once for any number of asks before then. It is not done where it is asked,
for a scroll range that changes as the window is laid out says so in the
middle of it, and coloring asks the view where its lines are and changes
its tags, which GTK does not survive while the view is laid out."
  (unless (coloring-soon coloring)
    (setf (coloring-soon coloring) t)
    (glib:idle-add
     (lambda ()
       (setf (coloring-soon coloring) nil)
       (when (recolor coloring)
         (schedule coloring))
       nil)
     +before-redraw+)))

(defun schedule (coloring)
  "Have COLORING looked at when the main loop is idle, once for any number
of asks before then."
  (unless (coloring-pending coloring)
    (setf (coloring-pending coloring) t)
    (glib:idle-add
     (lambda ()
       (setf (coloring-pending coloring) nil)
       (when (recolor coloring)
         (schedule coloring))
       nil))))


;;; Giving a text its colors

(defun make-faces (sbuf)
  "Return the tag of each kind of decoration that has a color, for SBUF."
  (loop :for (kind . color) :in *decoration-faces*
        :collect (cons kind (make-tag sbuf color))))

(defun enter-coloring (buffer sbuf)
  "Color the text of BUFFER in SBUF, its GtkSource buffer, by the lexer of
its mode, when it has one, and keep it colored as it changes."
  (let* ((mode (buffer-mode buffer))
         (name (and mode (mode-lexer mode)))
         (lexer (and name (find-lexer name))))
    (when lexer
      (gir:invoke (sbuf 'set-highlight-syntax) nil)
      (let ((coloring
              (make-coloring
               buffer sbuf (make-highlighter buffer lexer)
               (loop :for (kind . color) :in (syntax-palette)
                     :collect (cons kind (make-tag sbuf color)))
               (make-faces sbuf))))
        (setf (gethash sbuf *colorings*) coloring)
        (connect sbuf "changed"
                 (lambda (changed)
                   (declare (ignore changed))
                   (setf (coloring-stale coloring) t)
                   (schedule coloring)))
        (recolor coloring)))))

(defun attach-coloring (buffer sbuf editor scroller)
  "Tell the coloring of SBUF, if it has one, which view and window show it,
so that only what is on show is colored, and color when it scrolls, at
once for a whole text, and when the size of the view is known."
  (declare (ignore buffer))
  (let ((coloring (coloring-of sbuf)))
    (when coloring
      (setf (coloring-editor coloring) editor
            (coloring-scroller coloring) scroller)
      (let ((adjustment (scrolled-window-vadjustment scroller))
            (sbuf (coloring-sbuf coloring)))
        (connect adjustment "value-changed"
                 (lambda (adjustment)
                   (declare (ignore adjustment))
                   (if (sliced-editor-p sbuf)
                       (schedule coloring)
                       (color-before-redraw coloring))))
        (connect adjustment "changed"
                 (lambda (adjustment)
                   (declare (ignore adjustment))
                   (schedule coloring))))
      (schedule coloring))))

(defun window-changed (sbuf)
  "Color again what is on show of SBUF, a window of a big text, which was
given other text, so that nothing of it is colored."
  (let ((coloring (coloring-of sbuf)))
    (when coloring
      (setf (coloring-colored coloring) nil
            (coloring-stale coloring) t)
      (schedule coloring))))

(pushnew 'window-changed *window-functions*)
(pushnew 'enter-coloring *source-buffer-functions*)
(pushnew 'attach-coloring *editor-functions*)
