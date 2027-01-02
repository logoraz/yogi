(defpackage :yogi/workbench/buffer
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-name
                #:buffer-size
                #:buffer-store
                #:buffer-string
                #:cancel-buffer-job
                #:find-preview-buffer
                #:find-text-buffer
                #:make-search-buffer
                #:make-text-buffer
                #:neighbor-buffer
                #:notify-buffers
                #:note-buffer-entry
                #:note-buffer-viewed
                #:preview-buffer-source
                #:register-buffer
                #:save-buffer-text
                #:scratch-buffer
                #:text-buffer-modified-p
                #:text-buffer-path
                #:buffer-entries
                #:the-messages-buffer
                #:the-scratch-buffer
                #:the-scribe-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/dired
                #:directory-location
                #:directory-show-hidden-p
                #:make-directory-buffer
                #:open-entry)
  (:import-from :yogi/core/mode
                #:open-in-yogi-p)
  (:import-from :yogi/workbench/dock
                #:show-dock)
  (:import-from :yogi/workbench/pane
                #:*entering-entry*
                #:*entry-scope-function*
                #:*rest-function*
                #:*entry-open-functions*
                #:*file-opened-functions*
                #:*files-changed-functions*
                #:*saved-functions*
                #:*saving-functions*
                #:act
                #:alert-pane
                #:entry-at-point
                #:pane-back
                #:pane-buffer
                #:pane-directory
                #:directory-buffers
                #:directory-owner
                #:drop-directory
                #:note-directory
                #:pane-frame
                #:refresh-status-line
                #:say-pane
                #:show-home)
  (:import-from :yogi/core/text
                #:store-line-count
                #:store-line-start
                #:store-offset-line)
  (:import-from :yogi/workbench/prompt
                #:ask-path
                #:ask-yes-or-no)
  (:import-from :yogi/workbench/frame
                #:other-view
                #:say
                #:select-view
                #:frame-active
                #:frame-layout
                #:frame-views)
  (:import-from :yogi/core/buffers-basket
                #:listed-buffers)
  (:export #:show-buffer
           #:forget-editor
           #:go-to-buffer
           #:peek-buffer
           #:open-text-file
           #:save-text-buffer
           #:write-buffer-file
           #:close-text-buffer
           #:close-buffer-asking
           #:buffer-closable-p
           #:*slice-threshold*
           #:*slice-margin*
           #:*slice-guard*
           #:*slice-line-limit*
           #:slice
           #:slice-buffer
           #:slice-start
           #:slice-end
           #:slice-at-end
           #:line-offset
           #:sliced-p
           #:make-slice
           #:slice-text
           #:slice-length
           #:slice-first-line
           #:slice-end-line
           #:slice-line-total
           #:slice-contains-p
           #:slice-local
           #:slice-global
           #:slice-local-line
           #:slice-global-line
           #:slice-adjust
           #:slice-needs-move-p
           #:slice-move
           #:slice-markers
           #:slice-cuts
           #:cut-marker)
  (:documentation "The buffers that a pane shows, and the window of lines
through which a big text is shown.

Buffers in panes, whatever draws them. A pane shows its
directory, or the text of a file, or the messages, which is the log of
what yogi said, or a search or the Scribe page. The toolkit shows a
buffer, with methods of SHOW-BUFFER and FORGET-EDITOR.

A buffer may be shown in more than one pane. The text is the buffer's,
and each pane has an editor of its own on it.

C-x C-f opens a file with Quick Open, C-x C-d asks for its path, C-x C-s
or C-x s saves it and C-x k closes the buffer, which asks first when there
is unsaved text. C-x d goes back to
the directory and C-h e shows the messages. e, in a directory, opens the
file at the point.

A window of lines over the text of a buffer, for a text
too big to hand to a toolkit whole. The text stays in the buffer; a view
holds only the lines of the window, with a margin on each side of what is
on show, and moves the window when what is on show comes near its edge.

The window is two offsets of the buffer, both at the start of a line, or
at its end, so everything that is in the buffer at an offset between them
is in the view at that offset less where the window starts.

A line longer than a limit is not given whole to the view, which would
stall on it: the view has the start of it and a marker, and the rest of the
line, the cut, stays in the buffer. The offsets of the view are then not
quite those of the buffer less where the window starts, and the offsets of
a cut are the start of its marker for any in it.

This file knows nothing of any toolkit: the view puts the text of the
window in what it draws and asks here where things are."))

(in-package :yogi/workbench/buffer)


;;; Code:

(defgeneric show-buffer (view buffer &key focus)
  (:documentation "Make the pane VIEW show BUFFER: its text or messages,
or, for a directory buffer, its listing, which becomes the directory the
pane browses. The focus goes to it unless FOCUS is false, which is for a
look at it."))

(defgeneric forget-editor (view buffer)
  (:documentation "Take what shows BUFFER out of the pane VIEW."))

(defparameter *back-limit* 64
  "The most buffers that a pane remembers having shown.")

(defmethod show-buffer :before ((view yogi/workbench/pane:pane) buffer
                                &key (focus t))
  "Note that BUFFER is viewed, unless it is only looked at, as the list
of buffers does while its rows are passed over, which would move them. The
buffer the pane shows now is the one it goes back to when BUFFER is closed."
  (when focus
    (note-buffer-viewed buffer)
    (let ((frame (pane-frame view)))
      (when (and frame (eq (buffer-kind buffer) :text)
                 (text-buffer-path buffer))
        (let ((entry (or *entering-entry* (frame-layout frame))))
          (note-buffer-entry buffer entry)
          (let ((scope (and *entry-scope-function*
                            (funcall *entry-scope-function* frame entry))))
            (when scope
              (note-buffer-entry buffer scope))))))
    (let ((old (pane-buffer view)))
      (setf (pane-back view)
            (remove buffer (pane-back view)))
      (when (and old (not (eq old buffer)))
        (setf (pane-back view)
              (cons old (remove old (pane-back view))))
        (when (> (length (pane-back view)) *back-limit*)
          (setf (pane-back view)
                (subseq (pane-back view) 0 *back-limit*)))))))

(defmethod show-home ((view yogi/workbench/pane:pane))
  (show-buffer view (pane-directory view)))

(defun open-text-file (view path)
  "Show the file at PATH, as text, in the pane VIEW, opening a buffer
for it if there is none. When it cannot be read as text, say so and
leave the pane as it was. Return true when it was opened."
  (handler-case
      (let ((buffer (or (find-text-buffer path)
                        (let ((new (make-text-buffer path)))
                          (buffer-size new)
                          (register-buffer new)))))
        (show-buffer view buffer)
        (dolist (function *file-opened-functions*)
          (funcall function path))
        t)
    (error (condition)
      (alert-pane view (princ-to-string condition))
      nil)))

(defun save-text-buffer (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW. The
scratch buffer is not saved: it says so. A buffer with no file yet asks
for where to put it."
  (cond
    ((typep buffer 'scratch-buffer)
     (say-pane view "The scratch buffer cannot be saved"))
    ((text-buffer-path buffer)
     (write-buffer-file view buffer))
    (t
     (ask-path view "Write file:"
               (format nil "~A/" (directory-location
                                  (pane-directory view)))
               (lambda (path)
                 (setf (text-buffer-path buffer) path)
                 (write-buffer-file view buffer)
                 (notify-buffers))))))

(defun write-buffer-file (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW, after
what wants the text made ready for it has done so. A file that was not
there yet is a change of the files."
  (handler-case
      (let ((new-p (not (probe-file (text-buffer-path buffer)))))
        (dolist (function *saving-functions*)
          (funcall function view buffer))
        (save-buffer-text buffer (text-buffer-path buffer))
        (notify-buffers)
        (refresh-status-line view)
        (say-pane view (format nil "Wrote ~A" (text-buffer-path buffer)))
        (dolist (function *saved-functions*)
          (funcall function view buffer))
        (when new-p
          (dolist (function *files-changed-functions*)
            (funcall function view))))
    (error (condition)
      (alert-pane view (princ-to-string condition)))))

(defun in-scope-p (view buffer)
  "True when BUFFER is not a file that belongs to another context or
project than the one that the view of the rail that VIEW is laid out for
has now."
  (let* ((frame (pane-frame view))
         (scope (and frame *entry-scope-function*
                     (funcall *entry-scope-function* frame
                              (frame-layout frame)))))
    (or (null scope)
        (not (eq (buffer-kind buffer) :text))
        (null (text-buffer-path buffer))
        (member scope (buffer-entries buffer) :test #'equal))))

(defun show-previous (view closing)
  "Show in the pane VIEW what it showed before the buffers CLOSING, which
are going away, so that closing a buffer goes back to where it was opened
from: the text a link was followed in, or the file shown before, of the
context or project that is there. When that is a directory, or there is
nothing, the pane rests on the page of its view of the rail, or goes home
when that has none, so that closing a file never changes the view."
  (let ((target (find-if (lambda (buffer)
                           (and (not (member buffer closing))
                                (or (eq buffer (pane-directory view))
                                    (member buffer *buffers*))
                                (in-scope-p view buffer)))
                         (pane-back view))))
    (if (and target (not (eq (buffer-kind target) :directory)))
        (show-buffer view target)
        (let ((rest (and *rest-function*
                         (funcall *rest-function* view))))
          (if rest
              (show-buffer view rest)
              (show-home view))))))

(defun close-text-buffer (frame buffer)
  "Close the text BUFFER: every pane of FRAME that shows it, or its
preview, goes back to the buffer that was viewed before it, or to its
directory, and the text and its preview are let go."
  (let ((preview (find-preview-buffer buffer)))
    (dolist (view (frame-views frame))
      (when (member (pane-buffer view) (list buffer preview))
        (show-previous view (list buffer preview)))
      (setf (pane-back view)
            (remove-if (lambda (old) (member old (list buffer preview)))
                       (pane-back view)))
      (when preview
        (forget-editor view preview))
      (forget-editor view buffer)))
  (cancel-buffer-job buffer)
  (unregister-buffer buffer))

(defun go-to-buffer (frame buffer)
  "Show BUFFER in FRAME: a directory buffer in the pane that browses it,
which becomes the active one, or else in the active pane; any other
buffer in the active pane."
  (let ((view (and (eq (buffer-kind buffer) :directory)
                   (find-if (lambda (view)
                              (member buffer (directory-buffers view)))
                            (frame-views frame)))))
    (cond (view
           (select-view frame view)
           (setf (pane-directory view) buffer)
           (show-home view))
          (t (show-buffer (frame-active frame) buffer)))))

(defun peek-buffer (frame buffer)
  "Show BUFFER in the active pane of FRAME to look at it: the focus stays
where it is. A directory is the one of its pane,
which is shown only when that pane is the active one."
  (let ((view (frame-active frame)))
    (when (or (not (eq (buffer-kind buffer) :directory))
              (member buffer (directory-buffers view)))
      (show-buffer view buffer :focus nil))))

(defun cycle-class (buffer)
  "Return what BUFFER is cycled among: a directory with the directories,
a search with the searches, and any text, the messages and the Scribe
page with each other."
  (case (buffer-kind buffer)
    (:directory :directory)
    (:search :search)
    (t :text)))

(defun cycle-buffer (frame step)
  "Show the buffer STEP places on from the one in the active pane of
FRAME, among the open buffers of its kind, going round at the ends,
which is what C-x Right and C-x Left do."
  (let* ((current (pane-buffer (frame-active frame)))
         (class (cycle-class current))
         (buffers (remove-if-not
                   (lambda (buffer) (eq class (cycle-class buffer)))
                   (listed-buffers)))
         (target (neighbor-buffer buffers current step)))
    (cond ((null target) (say frame "No buffer of this kind"))
          ((eq target current) (say frame "Only buffer of this kind"))
          (t (go-to-buffer frame target)))))

;;; Commands

(defun open-entry-as-text (view entry)
  "Open ENTRY, a file, as text in the pane VIEW when its type is one that
yogi opens itself, and return true. Otherwise do nothing."
  (and (open-in-yogi-p (entry-path entry))
       (open-text-file view (entry-path entry))))

(pushnew 'open-entry-as-text *entry-open-functions*)

(define-command :edit-entry (view)
  "Edit the file at the point as text, or go into a directory."
  (let ((entry (entry-at-point view)))
    (cond ((null entry) :pass)
          ((entry-directory-p entry)
           (act view (lambda ()
                       (open-entry (pane-directory view) entry))))
          (t (open-text-file view (entry-path entry))))))

(define-command :open-path (frame)
  "Ask for the path of a file, with completion, and edit it as text."
  (let ((view (frame-active frame)))
    (ask-path view "Find file:"
              (format nil "~A/" (directory-location
                                 (pane-directory view)))
              (lambda (path) (open-text-file view path)))))

(define-command :save-buffer (frame)
  "Save the text in the active pane to its file."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (if (eq (buffer-kind buffer) :text)
        (save-text-buffer view buffer)
        (say frame "Nothing to save"))))

(defun buffer-closable-p (buffer)
  "True when BUFFER is one that is closed by itself, as a text, a search
or a viewer is: not a preview, or what yogi says or shows at the start,
which go away by showing something else, and a directory only when its
pane has another."
  (if (eq (buffer-kind buffer) :directory)
      (let ((view (directory-owner buffer)))
        (and view (rest (directory-buffers view)) t))
      (not (member (buffer-kind buffer)
                   '(:preview :messages :scribe :splash)))))

(defun close-directory-buffer (frame buffer)
  "Close the directory BUFFER, which is one of several of its pane: the
pane browses another, the one before it, and BUFFER is let go. When the
pane has no other, say there is nothing to close."
  (let ((view (or (directory-owner buffer)
                  (find buffer (frame-views frame)
                        :key #'pane-directory))))
    (if (or (null view) (null (rest (directory-buffers view))))
        (say frame "Nothing to close")
        (let ((shown (eq (pane-buffer view) buffer))
              (next (drop-directory view buffer)))
          (dolist (one (frame-views frame))
            (setf (pane-back one) (remove buffer (pane-back one))))
          (when shown
            ;; Where the view is not Dired, the pane rests on the page of
            ;; its view, so that closing never changes the view.
            (show-buffer view (or (and *rest-function*
                                       (funcall *rest-function* view))
                                  next)))
          (unregister-buffer buffer)))))

(defun new-directory-buffer (view)
  "Make another directory buffer for the pane VIEW, at the directory it is
in, and show it. Return it."
  (let* ((old (pane-directory view))
         (buffer (register-buffer
                  (make-directory-buffer
                   :location (directory-location old)
                   :show-hidden-p (directory-show-hidden-p old)))))
    (note-directory view buffer)
    (show-buffer view buffer)
    buffer))

(define-command :new-dired (frame)
  "Open another Dired buffer in the active pane, at the directory it is
in: each keeps its own place and history."
  (new-directory-buffer (frame-active frame)))

(defun close-buffer-asking (frame buffer)
  "Close BUFFER, which is closable, in FRAME, asking first when its text
has not been saved."
  (cond
    ((eq (buffer-kind buffer) :directory)
     (close-directory-buffer frame buffer))
    ((and (eq (buffer-kind buffer) :text)
           (not (typep buffer 'scratch-buffer))
           (text-buffer-modified-p buffer))
      (ask-yes-or-no (frame-active frame)
                     (format nil "~A has unsaved changes. Close it?"
                             (buffer-name buffer))
                     (lambda () (close-text-buffer frame buffer))))
    (t (close-text-buffer frame buffer))))

(define-command :close-buffer (frame)
  "Close the buffer of the active pane, asking first when its text has
not been saved. A directory is closed when its pane has another."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (cond ((eq (buffer-kind buffer) :directory)
           (close-directory-buffer frame buffer))
          ((eq (buffer-kind buffer) :preview)
           (show-buffer view (preview-buffer-source buffer)))
          ((member (buffer-kind buffer) '(:messages :scribe :splash))
           (show-home view))
          (t (close-buffer-asking frame buffer)))))

(define-command :search-files (frame)
  "Search for files by name under the directory of the active pane, and
show what is found, as it is found, in that pane."
  (let* ((view (frame-active frame))
         (root (directory-location (pane-directory view)))
         (buffer (register-buffer (make-search-buffer root))))
    (show-buffer view buffer)))

(define-command :next-buffer (frame)
  "Show the next buffer of the kind of the active pane."
  (cycle-buffer frame 1))

(define-command :previous-buffer (frame)
  "Show the previous buffer of the kind of the active pane."
  (cycle-buffer frame -1))

(define-command :show-scratch (frame)
  "Show the scratch buffer, in the active pane."
  (show-buffer (frame-active frame) (the-scratch-buffer)))

(define-command :new-file (frame)
  "Show a new text buffer that is in no file yet, in the active pane. It
asks where to put it when it is saved."
  (let ((buffer (make-text-buffer nil "Untitled")))
    (buffer-size buffer)
    (show-buffer (frame-active frame) (register-buffer buffer))))

(define-command :show-messages (frame)
  "Show what yogi has said, in the Messages tab of the dock, or in the
active pane when the window has no dock."
  (or (show-dock frame :messages)
      (show-buffer (frame-active frame) (the-messages-buffer))))

(define-command :show-directory (frame)
  "Show the directory of the active pane again. When the pane shows it
already, go on to the directory of the next pane, which is how one goes
round all the directories there are."
  (let ((view (frame-active frame)))
    (if (eq (pane-buffer view) (pane-directory view))
        (let ((next (other-view frame)))
          (if next
              (go-to-buffer frame (pane-directory next))
              (say frame "Only one directory")))
        (show-home view))))

(bind-key :frame "C-x C-d" :open-path)
(bind-key :frame "C-x C-s" :save-buffer)
(bind-key :frame "C-x s" :save-buffer)
(bind-key :frame "C-x k" :close-buffer)
(bind-key :frame "C-x d" :show-directory)
(bind-key :frame-base "C-h e" :show-messages)
(bind-key :frame "C-x x s" :show-scratch)

(bind-key :frame "C-x x n" :new-file)
(bind-key :frame "C-x x d" :new-dired)
(bind-key :frame "C-x Right" :next-buffer)
(bind-key :frame "C-x Left" :previous-buffer)
(bind-key :frame "M-s f" :search-files)
(bind-key :dired "e" :edit-entry)


;;; Slice

(defvar *slice-threshold* 4000000
  "The number of characters above which the text of a buffer is shown
through a window of lines and not whole.")

(defvar *slice-margin* 500
  "The number of lines the window holds on each side of the line at the
top of what is on show.")

(defvar *slice-guard* 100
  "The number of lines of the window that are to be left between what is
on show and either edge, before the window moves.")

(defvar *slice-line-limit* 10000
  "The number of characters of a line that a window shows, when it is
longer than that. The rest of it is cut.")

(defstruct (slice (:constructor %make-slice))
  "A window of lines over BUFFER, from the offset START up to END, which
is the start of a line or the end of the text. AT-END is true when the
window reaches the end of the text, so that text added there is in it.
CUTS are the long lines that are cut, as (AT . HIDDEN), the offset of
the buffer where what is hidden starts and how many characters it is, in
the order of the offsets."
  (buffer nil)
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (at-end nil)
  (cuts '()))

(defun cut-marker (hidden)
  "Return the marker that stands in the view for HIDDEN characters of a
long line."
  (format nil "...[~:D more characters]" hidden))

(defun marker-length (hidden)
  "Return the length of the marker for HIDDEN characters."
  (length (cut-marker hidden)))

(defun find-cuts (text base)
  "Return the cuts of the lines of TEXT, which starts at the offset BASE
of the buffer."
  (let ((cuts '())
        (position 0)
        (size (length text)))
    (loop :while (< position size)
          :do (let* ((break (or (position #\Newline text :start position)
                                size))
                     (length (- break position)))
                (when (> length *slice-line-limit*)
                  (push (cons (+ base position *slice-line-limit*)
                              (- length *slice-line-limit*))
                        cuts))
                (setf position (1+ break))))
    (nreverse cuts)))

(defun cut-text (text base cuts)
  "Return TEXT, which starts at the offset BASE of the buffer, with what
CUTS hide taken out and a marker in its place."
  (if (null cuts)
      text
      (with-output-to-string (out)
        (let ((from 0))
          (dolist (cut cuts)
            (let ((at (- (car cut) base)))
              (write-string text out :start from :end at)
              (write-string (cut-marker (cdr cut)) out)
              (setf from (+ at (cdr cut)))))
          (write-string text out :start from)))))

(defun fragment (slice start end)
  "Return the text of the buffer from START up to END as the view shows
it, and its cuts, as two values."
  (let* ((text (buffer-string (slice-buffer slice) start end))
         (cuts (find-cuts text start)))
    (values (cut-text text start cuts) cuts)))

(defun sliced-p (buffer)
  "True when the text of BUFFER is too big to be shown whole."
  (> (buffer-size buffer) *slice-threshold*))

(defun line-total (buffer)
  "Return the number of lines of BUFFER."
  (store-line-count (buffer-store buffer)))

(defun line-offset (buffer line)
  "Return the offset where LINE of BUFFER starts, or the size of the text
when there is no such line."
  (or (store-line-start (buffer-store buffer) line)
      (buffer-size buffer)))

(defun set-window (slice first end-line)
  "Make SLICE hold the lines from FIRST up to, not with, END-LINE."
  (let* ((buffer (slice-buffer slice))
         (total (line-total buffer)))
    (setf (slice-start slice) (line-offset buffer first)
          (slice-end slice) (line-offset buffer end-line)
          (slice-at-end slice) (>= end-line total))
    slice))

(defun make-slice (buffer line)
  "Return a window over BUFFER with LINE, counted from zero, in the
middle of the margin that is before what is on show."
  (let ((total (line-total buffer))
        (first (max 0 (- line *slice-margin*))))
    (set-window (%make-slice :buffer buffer) first
                (min total (+ line (* 2 *slice-margin*))))))

(defun slice-length (slice)
  "Return the number of characters of the text of SLICE as the view has
it."
  (+ (- (slice-end slice) (slice-start slice))
     (loop :for (nil . hidden) :in (slice-cuts slice)
           :sum (- (marker-length hidden) hidden))))

(defun slice-text (slice)
  "Return the text of the lines of SLICE as the view has it, and make
what SLICE knows of its cuts that of this text."
  (multiple-value-bind (text cuts)
      (fragment slice (slice-start slice) (slice-end slice))
    (setf (slice-cuts slice) cuts)
    text))

(defun slice-markers (slice)
  "Return where the markers of the cuts of SLICE are in the text of the
view, as lists of the offset and the length."
  (let ((shift 0))
    (loop :for (at . hidden) :in (slice-cuts slice)
          :collect (list (+ (- at (slice-start slice)) shift)
                         (marker-length hidden))
          :do (incf shift (- (marker-length hidden) hidden)))))

(defun slice-line-total (slice)
  "Return the number of lines of the whole text SLICE is a window over."
  (line-total (slice-buffer slice)))

(defun slice-first-line (slice)
  "Return the line, counted from zero, where SLICE starts."
  (store-offset-line (buffer-store (slice-buffer slice)) (slice-start slice)))

(defun slice-end-line (slice)
  "Return the line where SLICE ends, which is not in it, and is the
number of lines of the text when it reaches the end."
  (if (slice-at-end slice)
      (slice-line-total slice)
      (store-offset-line (buffer-store (slice-buffer slice))
                         (slice-end slice))))

(defun slice-contains-p (slice offset)
  "True when the text at OFFSET of the buffer is in the window, which
includes the place at its end."
  (<= (slice-start slice) offset (slice-end slice)))

(defun slice-local (slice offset)
  "Return where the OFFSET of the buffer is in the text of the view of
SLICE, kept inside it when it is not in the window. Any place in a cut is
the start of its marker."
  (let ((offset (max (slice-start slice) (min (slice-end slice) offset)))
        (shift 0))
    (loop :for (at . hidden) :in (slice-cuts slice)
          :do (cond ((>= offset (+ at hidden))
                     (incf shift (- (marker-length hidden) hidden)))
                    (t (return))))
    (let ((inside (find-if (lambda (cut)
                             (< (car cut) offset (+ (car cut) (cdr cut))))
                           (slice-cuts slice))))
      (when inside
        (setf offset (car inside))))
    (+ (- offset (slice-start slice)) shift)))

(defun slice-global (slice local)
  "Return the offset of the buffer where the offset LOCAL of the text of
the view of SLICE is. Any place in a marker is the end of its cut."
  (let ((shift 0))
    (loop :for (at . hidden) :in (slice-cuts slice)
          :for marker := (marker-length hidden)
          :for from := (+ (- at (slice-start slice)) shift)
          :do (cond ((>= local (+ from marker))
                     (incf shift (- marker hidden)))
                    ((> local from)
                     (return-from slice-global (+ at hidden)))
                    (t (return))))
    (+ (slice-start slice) (- local shift))))

(defun slice-local-line (slice line)
  "Return the line of the text of SLICE for the LINE of the buffer."
  (- line (slice-first-line slice)))

(defun slice-global-line (slice line)
  "Return the line of the buffer for the LINE of the text of SLICE."
  (+ line (slice-first-line slice)))

(defun shift-cuts (slice from difference)
  "Move the cuts of SLICE that are at FROM or after by DIFFERENCE."
  (setf (slice-cuts slice)
        (mapcar (lambda (cut)
                  (if (>= (car cut) from)
                      (cons (+ (car cut) difference) (cdr cut))
                      cut))
                (slice-cuts slice))))

(defun touches-cut-p (slice start stop)
  "True when what is between START and STOP of the buffer is in a cut."
  (some (lambda (cut)
          (and (< start (+ (car cut) (cdr cut))) (> stop (car cut))))
        (slice-cuts slice)))

(defun slice-adjust (slice start deleted inserted)
  "Keep SLICE true to a change of the buffer that put INSERTED characters
in place of the DELETED ones that began at START, which is done when it
is made, and say where the change is as against the window.
:BEFORE means the window only moved, :INSIDE that the text of it changed
at the place START less where the window starts, :AFTER that nothing of
it changed, and :OVERLAP that the change touches an edge or a cut, so that
the window is to be made again. The place in the view of what is
:INSIDE is that of SLICE-LOCAL before this is called."
  (let* ((from (slice-start slice))
         (to (slice-end slice))
         (stop (+ start deleted))
         (difference (- inserted deleted)))
    (cond
      ((and (plusp from) (< stop from))
       (incf (slice-start slice) difference)
       (incf (slice-end slice) difference)
       (shift-cuts slice 0 difference)
       :before)
      ((and (>= start from)
            (<= stop to)
            (or (< start to) (slice-at-end slice) (plusp deleted))
            (not (touches-cut-p slice start stop)))
       (incf (slice-end slice) difference)
       (shift-cuts slice stop difference)
       :inside)
      ((and (>= start to) (not (slice-at-end slice)))
       :after)
      (t :overlap))))

(defun slice-needs-move-p (slice first-shown last-shown)
  "True when what is on show, from the line FIRST-SHOWN up to LAST-SHOWN
of the buffer, is closer to an edge of the window than the guard allows,
and there is more text beyond that edge."
  (or (and (plusp (slice-start slice))
           (< (- first-shown (slice-first-line slice)) *slice-guard*))
      (and (not (slice-at-end slice))
           (< (- (slice-end-line slice) last-shown) *slice-guard*))))

(defun slice-move (slice line)
  "Move SLICE to the margins around LINE, as the window of a new slice
would be, and return the changes, in the order to make them, that turn the
text of the view of the old window into that of the new one. They are
lists: (:DELETE FROM TO) takes out what is between two offsets of the
text of the view as it is then, (:INSERT AT TEXT) puts TEXT in at AT, and
when the windows share nothing the plan is one (:REPLACE TEXT)."
  (let* ((old (copy-slice slice))
         (old-start (slice-start old))
         (old-end (slice-end old))
         (total (slice-line-total slice)))
    (set-window slice (max 0 (- line *slice-margin*))
                (min total (+ line (* 2 *slice-margin*))))
    (let ((new-start (slice-start slice))
          (new-end (slice-end slice)))
      (if (or (>= new-start old-end) (<= new-end old-start))
          (list (list :replace (slice-text slice)))
          (let ((plan '())
                (cuts '()))
            (cond ((< new-end old-end)
                   (push (list :delete (slice-local old new-end)
                               (slice-local old old-end))
                         plan))
                  ((> new-end old-end)
                   (multiple-value-bind (text found)
                       (fragment slice old-end new-end)
                     (push (list :insert (slice-local old old-end) text)
                           plan)
                     (setf cuts (append cuts found)))))
            (cond ((> new-start old-start)
                   (push (list :delete 0 (slice-local old new-start)) plan))
                  ((< new-start old-start)
                   (multiple-value-bind (text found)
                       (fragment slice new-start old-start)
                     (push (list :insert 0 text) plan)
                     (setf cuts (append found cuts)))))
            (setf (slice-cuts slice)
                  (sort (append (remove-if-not
                                 (lambda (cut)
                                   (and (>= (car cut) new-start)
                                        (< (car cut) new-end)))
                                 (slice-cuts old))
                                cuts)
                        #'< :key #'car))
            (nreverse plan))))))
