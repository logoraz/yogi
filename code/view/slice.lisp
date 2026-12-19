(defpackage :yogi/view/slice
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-size
                #:buffer-store
                #:buffer-string
                #:editor-point)
  (:import-from :yogi/view/echo
                #:define-segment)
  (:import-from :yogi/view/editor
                #:editor-state)
  (:import-from :yogi/view/pane
                #:pane-buffer
                #:pane-editors)
  (:import-from :yogi/core/text
                #:store-line-count
                #:store-line-start
                #:store-offset-line)
  (:export #:*slice-threshold*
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
  (:documentation "A window of lines over the text of a buffer, for a text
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

(in-package :yogi/view/slice)


;;; Code:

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


;;; Where the cursor is

(define-segment :line :right 105
  (lambda (view)
    (let* ((buffer (pane-buffer view))
           (editor (and (eq (buffer-kind buffer) :text)
                        (sliced-p buffer)
                        (gethash buffer (pane-editors view))))
           (state (and editor (editor-state editor))))
      (and state
           (format nil "Line ~:D of ~:D"
                   (1+ (store-offset-line (buffer-store buffer)
                                          (editor-point state)))
                   (line-total buffer)))))
  :tooltip "The line of the cursor, as a big text has no line numbers")
