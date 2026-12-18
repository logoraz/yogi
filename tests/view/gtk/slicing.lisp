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
