(defpackage :yogi/core/kill
  (:use :cl)
  (:import-from :yogi/core/text
                #:store-length
                #:store-line-start
                #:store-offset-line)
  (:import-from :yogi/core/buffer
                #:buffer-replace
                #:buffer-store
                #:buffer-string)
  (:export #:*kill-ring*
           #:*kill-ring-max*
           #:*kill-send-function*
           #:kill-new
           #:kill-receive
           #:current-kill
           #:kill-region
           #:copy-region-as-kill
           #:line-kill-end
           #:yank
           #:yank-pop
           #:note-yank
           #:reset-kills)
  (:documentation "The kill ring: what was cut or copied, newest first,
shared by every buffer of the session, as in Emacs.

A kill puts the text on the ring, and a yank puts it in a text again, so
a kill in one buffer can be yanked into another. Kills made one after
another, at one place, make one entry of the ring, as KILL-REGION does
for C-k C-k. After a yank, YANK-POP replaces the text yanked with the
entry before it.

The ring is the source of truth for the clipboard of the desktop. What is
put on the ring is handed to *KILL-SEND-FUNCTION*, which a window sets to
copy it there, and the window gives what another program put on the
clipboard to KILL-RECEIVE. Nothing here needs a window."))

(in-package :yogi/core/kill)

;;; Code:

(defvar *kill-ring* '()
  "The strings that were killed, the newest first.")

(defvar *kill-ring-max* 120
  "How many entries the kill ring keeps.")

(defvar *kill-send-function* nil
  "A function of a string, called when the newest entry of the ring is
made or grows, so that it can be put on the clipboard; or NIL.")

(defvar *yank-pointer* '()
  "The tail of *KILL-RING* whose first entry is the one a yank puts in.")

(defvar *chain* nil
  "Where the last kill left things, as a list of the buffer, the place the
text was taken from and the size of the text after it, or NIL. A kill
that starts there, or for a backward one ends there, with the text as
big as it was left, is a continuation of it.")

(defvar *last-yank* nil
  "The last yank, as a list of the buffer, the start and end of the text
put in and that text, or NIL.")

(defun reset-kills ()
  "Empty the kill ring, and forget the last kill and the last yank."
  (setf *kill-ring* '()
        *yank-pointer* '()
        *chain* nil
        *last-yank* nil))

(defun send (string)
  "Hand STRING to the function that puts it on the clipboard."
  (when *kill-send-function*
    (funcall *kill-send-function* string)))

(defun push-entry (string)
  "Put STRING at the head of the ring, dropping the oldest entries that
are over the limit, and make it the one a yank puts in."
  (push string *kill-ring*)
  (when (> (length *kill-ring*) *kill-ring-max*)
    (setf *kill-ring* (subseq *kill-ring* 0 *kill-ring-max*)))
  (setf *yank-pointer* *kill-ring*))

(defun kill-new (string)
  "Put STRING on the kill ring as a new entry, and on the clipboard.
Return STRING."
  (push-entry string)
  (setf *chain* nil)
  (send string)
  string)

(defun kill-receive (string)
  "Put STRING, which another program put on the clipboard, on the kill
ring, unless it is empty or already the newest entry. It is not sent
back to the clipboard. Return true when it was put on."
  (when (and (plusp (length string))
             (not (equal string (first *kill-ring*))))
    (push-entry string)
    (setf *chain* nil)
    t))

(defun current-kill (n)
  "Return the entry of the ring that a yank puts in after the pointer is
moved N entries towards the older ones, going round at the ends, or NIL
when the ring is empty."
  (when *kill-ring*
    (let ((place (mod (+ (- (length *kill-ring*)
                            (length *yank-pointer*))
                         n)
                      (length *kill-ring*))))
      (setf *yank-pointer* (nthcdr place *kill-ring*))
      (first *yank-pointer*))))

(defun text-between (buffer start end)
  "Return the text of BUFFER from START up to END."
  (buffer-string buffer start end))

(defun kill-region (buffer start end &key backward (origin :program))
  "Take the text of BUFFER from START up to END out, and put it on the
kill ring. When the last kill left things as they are, with nothing typed
and the cursor not moved, the text joins that entry: after it, or before
it when BACKWARD is true, for a kill that goes back. Return the text, or
NIL when there was none."
  (let ((text (text-between buffer start end)))
    (when (plusp (length text))
      (let ((chained (and *kill-ring*
                          *chain*
                          (eq buffer (first *chain*))
                          (= (if backward end start) (second *chain*))
                          (= (store-length (buffer-store buffer))
                             (third *chain*)))))
        (buffer-replace buffer start end "" :origin origin)
        (if chained
            (let ((joined (if backward
                              (concatenate 'string text (first *kill-ring*))
                              (concatenate 'string (first *kill-ring*)
                                           text))))
              (setf (first *kill-ring*) joined
                    *yank-pointer* *kill-ring*)
              (send joined))
            (kill-new text))
        (setf *chain* (list buffer start
                            (store-length (buffer-store buffer)))))
      text)))

(defun copy-region-as-kill (buffer start end)
  "Put the text of BUFFER from START up to END on the kill ring, leaving
it in place. Return the text, or NIL when there was none."
  (let ((text (text-between buffer start end)))
    (when (plusp (length text))
      (kill-new text))))

(defun line-kill-end (buffer position)
  "Return the offset a kill to the end of the line goes up to, from
POSITION in BUFFER: the end of the line, or when the cursor is there
already, the start of the next, so that a kill of an empty rest takes the
line break. It is POSITION when the text is at its end."
  (let* ((store (buffer-store buffer))
         (size (store-length store))
         (line (store-offset-line store position))
         (next (store-line-start store (1+ line)))
         (end (if next (1- next) size)))
    (cond ((< position end) end)
          ((< position size) (1+ position))
          (t position))))

(defun note-yank (buffer start end)
  "Say that the text of BUFFER from START up to END was put in as a yank,
so that YANK-POP can replace it, as when the window put in what another
program had on the clipboard."
  (setf *last-yank* (list buffer start end (text-between buffer start end))))

(defun yank (buffer position &key (n 0) (origin :program))
  "Put the entry of the kill ring that is N entries on from the newest in
BUFFER at POSITION, and remember where it went. Return the end of it, or
NIL when the ring is empty."
  (let ((text (progn (setf *yank-pointer* *kill-ring*)
                     (current-kill n))))
    (when text
      (let ((end (buffer-replace buffer position position text
                                 :origin origin)))
        (setf *chain* nil)
        (note-yank buffer position end)
        end))))

(defun yank-pop (buffer position &key (origin :program))
  "Replace the text that the last yank put in BUFFER with the next entry
of the ring, when the cursor, at POSITION, is at the end of it and the
text is as it was put in. Return the end of the new text. Return NIL, and
a reason, :NO-YANK when there was no such yank, or :EMPTY when the ring
is empty."
  (destructuring-bind (&optional yanked-in start end text) *last-yank*
    (cond
      ((null *kill-ring*) (values nil :empty))
      ((not (and yanked-in
                 (eq yanked-in buffer)
                 (= position end)
                 (<= end (store-length (buffer-store buffer)))
                 (string= text (text-between buffer start end))))
       (values nil :no-yank))
      (t
       (let* ((next (current-kill 1))
              (new-end (buffer-replace buffer start end next
                                       :origin origin)))
         (setf *chain* nil
               *last-yank* (list buffer start new-end next))
         new-end)))))
