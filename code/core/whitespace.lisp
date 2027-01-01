(defpackage :yogi/core/whitespace
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:import-from :yogi/core/buffer
                #:buffer-delete
                #:buffer-string
                #:with-change-group)
  (:export #:trailing-whitespace-ranges
           #:delete-trailing-whitespace)
  (:documentation "Trailing whitespace: the spaces and tabs at the end of
a line, and the blank lines at the end of a text.

TRAILING-WHITESPACE-RANGES says where they are in a string, and
DELETE-TRAILING-WHITESPACE takes them out of a buffer, as one change for
undo. The setting :DELETE-TRAILING-WHITESPACE-ON-SAVE has a text cleaned
this way each time it is written."))

(in-package :yogi/core/whitespace)

;;; Code:

(define-setting :delete-trailing-whitespace-on-save nil
  :type 'boolean :kind :config
  :documentation "True to delete the spaces and tabs at the ends of the
lines of a text, and the blank lines at its end, each time it is saved.
A mode or a buffer can have its own value, as Markdown, where two spaces
end a line, may want false.")

(defun blank-char-p (char)
  "True when CHAR is one that is trailing whitespace at the end of a line:
a space or a tab."
  (or (char= char #\Space) (char= char #\Tab)))

(defun tail-limit (text start)
  "Return where the text of TEXT, looked at from START, that is kept ends
when the blank lines at its end go: after the first line break that
follows the last character that is not white, so that a text that ends in
a line break keeps exactly one. It is the length of TEXT when there is
nothing to take out."
  (let ((last (position-if-not (lambda (char)
                                 (or (blank-char-p char)
                                     (char= char #\Newline)
                                     (char= char #\Return)))
                               text :start start :from-end t)))
    (if last
        (let ((newline (position #\Newline text :start last)))
          (if newline (1+ newline) (length text)))
        (length text))))

(defun trailing-whitespace-ranges (text &key (start 0) (end (length text))
                                          lines)
  "Return the ranges of TEXT that are trailing whitespace, as a list of
(FROM . TO) in the order of the text: the spaces and tabs before the line
break of each line that the text from START up to END touches, or before
the end of TEXT. A carriage return before a line break ends the line, and
is left. With LINES true, and END the end of TEXT, the blank lines at the
end are a range too, all but the first line break after the last thing
that is not white, so that a text that ends in a line break ends in one."
  (let* ((length (length text))
         (limit (if lines (tail-limit text start) end))
         (ranges '()))
    (loop :with from := start
          :while (< from limit)
          :do (let* ((newline (position #\Newline text :start from))
                     (stop (or newline length))
                     (content (if (and newline (> stop from)
                                       (char= (char text (1- stop))
                                              #\Return))
                                  (1- stop)
                                  stop))
                     (white (position-if-not #'blank-char-p text
                                             :start from :end content
                                             :from-end t))
                     (first (if white (1+ white) from)))
                (when (< first content)
                  (push (cons first content) ranges))
                (setf from (1+ stop))))
    (when (and lines (< limit length))
      (push (cons limit length) ranges))
    (nreverse ranges)))

(defun delete-trailing-whitespace (buffer &key start end)
  "Take the trailing whitespace out of the text of BUFFER, as one change,
and return how many characters that was. With START and END only the lines
that the text between them touches are looked at, and the blank lines at
the end of the text are left; with neither the whole text is, and they
go."
  (let* ((whole (and (null start) (null end)))
         (text (buffer-string buffer))
         (ranges (trailing-whitespace-ranges
                  text :start (or start 0) :end (or end (length text))
                       :lines whole))
         (count 0))
    (when ranges
      (with-change-group (buffer)
        (dolist (range (reverse ranges))
          (buffer-delete buffer (car range) (cdr range))
          (incf count (- (cdr range) (car range))))))
    count))
