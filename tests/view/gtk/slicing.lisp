(defpackage :yogi/tests/view/gtk/slicing
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/buffer
                #:buffer-delete
                #:buffer-insert
                #:buffer-size
                #:buffer-string
                #:buffer-undo
                #:editor-point
                #:make-text-buffer
                #:open-editor)
  (:import-from :yogi/view/slice
                #:*slice-line-limit*
                #:*slice-threshold*
                #:slice-end
                #:slice-start
                #:slice-text)
  (:import-from :yogi/view/gtk/buffer-view
                #:document-offset
                #:iter-at
                #:make-source-buffer
                #:reveal-offset
                #:sliced-editor-p)
  (:documentation "Tests for the GtkSource buffers that hold only a window
of a big text, in YOGI/VIEW/GTK/BUFFER-VIEW. They need no window."))

(in-package :yogi/tests/view/gtk/slicing)

(in-suite view-suite)


;;; Code:

(defun text (sbuf)
  "Return the text of the GtkSource buffer SBUF."
  (gir:property sbuf "text"))

(defun slicing-of (sbuf)
  "Return the window of SBUF."
  (yogi/view/gtk/buffer-view::slicing-slice
   (yogi/view/gtk/buffer-view::slicing-of sbuf)))

(defun is-window (sbuf)
  "True when the text of SBUF is that of its window of the buffer."
  (string= (text sbuf) (slice-text (slicing-of sbuf))))

(defmacro with-big-text ((buffer state sbuf) &body body)
  "Do BODY with BUFFER a text of 3000 lines, which is big when the
threshold is low, STATE an editor of it and SBUF its GtkSource buffer."
  `(let* ((*slice-threshold* 1000)
          (yogi/view/slice:*slice-margin* 20)
          (yogi/view/slice:*slice-guard* 5)
          (,buffer (make-text-buffer "/nonexistent/locutus.txt")))
     (buffer-insert ,buffer 0
                    (with-output-to-string (out)
                      (dotimes (n 3000)
                        (format out "line ~D~%" n))))
     (let* ((,state (open-editor ,buffer))
            (,sbuf (make-source-buffer ,buffer ,state)))
       ,@body)))

(test a-big-text-is-held-as-a-window
  "Only a window of a big text is in the GtkSource buffer."
  (with-big-text (buffer state sbuf)
    (is (eq t (sliced-editor-p sbuf)))
    (is (< (length (text sbuf)) (buffer-size buffer)))
    (is (eq t (is-window sbuf)))))

(test typing-in-a-window-is-put-where-it-is-in-the-text
  "What is typed in the window goes to the offset of the whole text."
  (with-big-text (buffer state sbuf)
    (reveal-offset sbuf 20000)
    (gir:invoke (sbuf 'insert)
                (iter-at sbuf 20000) "locutus" -1)
    (is (string= "locutus" (buffer-string buffer 20000 20007)))
    (is (eq t (is-window sbuf)))
    (is (= 20000 (document-offset sbuf
                                  (- 20000 (slice-start (slicing-of sbuf))))))))

(test a-change-from-elsewhere-keeps-the-window-true
  "Changes before, in and over the edge of the window leave its text
what the window of the text is."
  (with-big-text (buffer state sbuf)
    (reveal-offset sbuf 20000)
    (let ((start (slice-start (slicing-of sbuf)))
          (end (slice-end (slicing-of sbuf))))
      (buffer-insert buffer 0 "locutus" :origin :other)
      (is (eq t (is-window sbuf)))
      (buffer-insert buffer (+ start 50) "locutus" :origin :other)
      (is (eq t (is-window sbuf)))
      (buffer-delete buffer (+ start 60) (+ start 90) :origin :other)
      (is (eq t (is-window sbuf)))
      (buffer-delete buffer (- end 30) (+ end 30) :origin :other)
      (is (eq t (is-window sbuf)))
      (buffer-undo buffer)
      (is (eq t (is-window sbuf))))))

(test the-window-moves-with-a-line-that-is-asked-for
  "Moving the window to a line gives the window of that line, whatever
the way it moved from."
  (with-big-text (buffer state sbuf)
    (let ((slicing (yogi/view/gtk/buffer-view::slicing-of sbuf)))
      (dolist (line '(2900 100 150 160 2999 0 5 1500))
        (yogi/view/gtk/buffer-view::move-window slicing line)
        (is (eq t (is-window sbuf)))))))


;;; Long lines

(defun is-view (sbuf buffer)
  "True when the text of SBUF is the text of the window of BUFFER with
what the cuts of the window hide taken out, as they are now, which is not
what the window would cut if it was made again after the edits."
  (let* ((slice (slicing-of sbuf))
         (start (slice-start slice)))
    (string= (text sbuf)
             (yogi/view/slice::cut-text
              (buffer-string buffer start (slice-end slice))
              start (yogi/view/slice:slice-cuts slice)))))

(defmacro with-cut-text ((buffer state sbuf) &body body)
  "Do BODY with BUFFER a text of 3000 lines, every seventh of them with
forty more characters than the limit of the lines, STATE an editor of it
and SBUF its GtkSource buffer."
  `(let* ((*slice-threshold* 1000)
          (*slice-line-limit* 10)
          (yogi/view/slice:*slice-margin* 20)
          (yogi/view/slice:*slice-guard* 5)
          (,buffer (make-text-buffer "/nonexistent/locutus.txt")))
     (buffer-insert ,buffer 0
                    (with-output-to-string (out)
                      (dotimes (n 3000)
                        (format out "line ~D~:[~;~A~]~%" n
                                (zerop (mod n 7))
                                (make-string 40 :initial-element #\x)))))
     (let* ((,state (open-editor ,buffer))
            (,sbuf (make-source-buffer ,buffer ,state)))
       ,@body)))

(test a-long-line-has-a-marker-in-the-window
  "The text of the window has the start of a long line and a marker, and
not what is cut."
  (with-cut-text (buffer state sbuf)
    (is (search "...[" (text sbuf)))
    (is (null (search "xxxxxxxx" (text sbuf))))
    (is (eq t (is-view sbuf buffer)))))

(test a-window-with-cuts-moves-and-stays-true
  "Moving the window, and changing the text in and out of it, leave its
text what the window of the text is, cuts and all."
  (with-cut-text (buffer state sbuf)
    (let ((slicing (yogi/view/gtk/buffer-view::slicing-of sbuf)))
      (dolist (line '(100 130 170 20 1500 1510 1530 2990 0))
        (yogi/view/gtk/buffer-view::move-window slicing line)
        (is (eq t (is-view sbuf buffer)))))
    (reveal-offset sbuf 20000)
    (let ((start (slice-start (slicing-of sbuf))))
      (buffer-insert buffer 0 "locutus" :origin :other)
      (is (eq t (is-view sbuf buffer)))
      (buffer-insert buffer (+ start 60) "locutus" :origin :other)
      (is (eq t (is-view sbuf buffer))))))

(test typing-in-a-cut-line-goes-to-the-text
  "What is typed before the marker of a cut line goes to the place of the
text it is at, and the line stays cut."
  (with-cut-text (buffer state sbuf)
    (let* ((at (search (format nil "line 2100xxx") (buffer-string buffer 0)))
           (offset (+ at 2)))
      (reveal-offset sbuf offset)
      (gir:invoke (sbuf 'insert) (iter-at sbuf offset) "locutus" -1)
      (is (string= "lilocutusne"
                   (buffer-string buffer at (+ at 11))))
      (is (eq t (is-view sbuf buffer)))
      (is (search "lilocutusne 2100x...[39 more" (text sbuf))))))

(test a-change-in-a-cut-makes-the-window-again
  "A change from elsewhere in what is cut leaves the window true."
  (with-cut-text (buffer state sbuf)
    (let* ((at (search (format nil "line 2100xxx") (buffer-string buffer 0)))
           (offset (+ at 20)))
      (reveal-offset sbuf offset)
      (buffer-insert buffer offset "locutus" :origin :other)
      (is (eq t (is-view sbuf buffer)))
      (buffer-delete buffer offset (+ offset 3) :origin :other)
      (is (eq t (is-view sbuf buffer))))))
