(defpackage :yogi/core/result
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:notify-buffers
                #:register-buffer)
  (:export #:result-buffer
           #:result-buffer-path
           #:result-buffer-matches
           #:result-buffer-current
           #:step-result-current
           #:open-result-buffer)
  (:documentation "A file that a search found text in, as a buffer that
reads it: the whole file, read only, with every match marked. It keeps
the matches, as (LINE START END) of the text, the lines counted from one
and the columns from zero, and which of them is the one that the pane is
at, for the keys that go from one to the next.

There is one for each file. It stays among the open buffers until it is
closed, and a search that finds the file again gives it the matches that
it found."))

(in-package :yogi/core/result)

;;; Code:

(defclass result-buffer (buffer)
  ((path :initarg :path :reader result-buffer-path
         :documentation "The absolute name of the file.")
   (matches :initarg :matches :initform '()
            :accessor result-buffer-matches
            :documentation "The places of the matches, in order, as
(LINE START END).")
   (current :initform 0 :accessor result-buffer-current
            :documentation "The index, in the matches, of the one that the
pane is at."))
  (:documentation "The whole of a file that a search found, read only."))

(defmethod buffer-kind ((buffer result-buffer))
  :result)

(defmethod buffer-label ((buffer result-buffer))
  (format nil "~A (Search)" (buffer-name buffer)))

(defun base-name (path)
  "Return the last part of PATH, a string with slashes."
  (let ((slash (position #\/ path :from-end t)))
    (if slash (subseq path (1+ slash)) path)))

(defun find-result-buffer (path)
  "Return the open result buffer of the file at PATH, or NIL."
  (find-if (lambda (buffer)
             (and (typep buffer 'result-buffer)
                  (string= path (result-buffer-path buffer))))
           *buffers*))

(defun open-result-buffer (path matches)
  "Return the result buffer of the file at PATH with the MATCHES, making it
when the file has none open, and at its first match. Its matches are those
of the search that found them, in either case."
  (let ((buffer (find-result-buffer path)))
    (cond (buffer
           (setf (result-buffer-matches buffer) matches
                 (result-buffer-current buffer) 0)
           (notify-buffers)
           buffer)
          (t
           (register-buffer
            (make-instance 'result-buffer :name (base-name path)
                                          :path path
                                          :matches matches))))))

(defun step-result-current (buffer step)
  "Move the current match of the result BUFFER by STEP, going round at the
ends, and return its index, or NIL when the buffer has no matches."
  (let ((count (length (result-buffer-matches buffer))))
    (when (plusp count)
      (setf (result-buffer-current buffer)
            (mod (+ (result-buffer-current buffer) step) count)))))
