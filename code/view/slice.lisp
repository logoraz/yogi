(defpackage :yogi/view/slice
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-size
                #:buffer-store
                #:buffer-string)
  (:import-from :yogi/core/text
                #:store-line-count
                #:store-line-start
                #:store-offset-line)
  (:export #:*slice-threshold*
           #:*slice-margin*
           #:*slice-guard*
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
           #:slice-plan)
  (:documentation "A window of lines over the text of a buffer, for a text
too big to hand to a toolkit whole. The text stays in the buffer; a view
holds only the lines of the window, with a margin on each side of what is
on show, and moves the window when what is on show comes near its edge.

The window is two offsets of the buffer, both at the start of a line, or
at its end, so everything that is in the buffer at an offset between them
is in the view at that offset less where the window starts. This file
knows nothing of any toolkit: the view puts the text of the window in
what it draws and asks here where things are."))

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

(defstruct (slice (:constructor %make-slice))
  "A window of lines over BUFFER, from the offset START up to END, which
is the start of a line or the end of the text. AT-END is true when the
window reaches the end of the text, so that text added there is in it."
  (buffer nil)
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (at-end nil))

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
  "Return the number of characters in SLICE."
  (- (slice-end slice) (slice-start slice)))

(defun slice-text (slice)
  "Return the text of the lines of SLICE."
  (buffer-string (slice-buffer slice) (slice-start slice) (slice-end slice)))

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
  "Return where the OFFSET of the buffer is in the text of SLICE, kept
inside it when it is not in the window."
  (max 0 (min (slice-length slice) (- offset (slice-start slice)))))

(defun slice-global (slice local)
  "Return the offset of the buffer where the offset LOCAL of the text of
SLICE is."
  (+ (slice-start slice) local))

(defun slice-local-line (slice line)
  "Return the line of the text of SLICE for the LINE of the buffer."
  (- line (slice-first-line slice)))

(defun slice-global-line (slice line)
  "Return the line of the buffer for the LINE of the text of SLICE."
  (+ line (slice-first-line slice)))

(defun slice-adjust (slice start deleted inserted)
  "Keep SLICE true to a change of the buffer that put INSERTED characters
in place of the DELETED ones that began at START, which is done when it
is made, and say where the change is as against the window.
:BEFORE means the window only moved, :INSIDE that the text of it changed
at the place START less where the window starts, :AFTER that nothing of
it changed, and :OVERLAP that the change touches an edge, so that the
window is to be made again."
  (let* ((from (slice-start slice))
         (to (slice-end slice))
         (stop (+ start deleted))
         (difference (- inserted deleted)))
    (cond
      ((and (plusp from) (< stop from))
       (incf (slice-start slice) difference)
       (incf (slice-end slice) difference)
       :before)
      ((and (>= start from)
            (<= stop to)
            (or (< start to) (slice-at-end slice) (plusp deleted)))
       (incf (slice-end slice) difference)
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
would be. Return the offsets where it was, as two values."
  (let ((old-start (slice-start slice))
        (old-end (slice-end slice))
        (total (slice-line-total slice)))
    (set-window slice (max 0 (- line *slice-margin*))
                (min total (+ line (* 2 *slice-margin*))))
    (values old-start old-end)))

(defun slice-plan (old-start old-end new-start new-end)
  "Return the changes, in the order to make them, that turn the text of
the window from OLD-START up to OLD-END into that from NEW-START up to
NEW-END, as lists. (:DELETE FROM TO) takes out what is between two
offsets of the text of the view as it is then, and (:INSERT AT START END)
puts in at AT the text of the buffer from START up to END. When the two
windows share nothing, the plan is one :REPLACE of the whole."
  (if (or (>= new-start old-end) (<= new-end old-start))
      (list (list :replace new-start new-end))
      (let ((plan '()))
        (cond ((< new-end old-end)
               (push (list :delete (- new-end old-start)
                           (- old-end old-start))
                     plan))
              ((> new-end old-end)
               (push (list :insert (- old-end old-start) old-end new-end)
                     plan)))
        (cond ((> new-start old-start)
               (push (list :delete 0 (- new-start old-start)) plan))
              ((< new-start old-start)
               (push (list :insert 0 new-start old-start) plan)))
        (nreverse plan))))
