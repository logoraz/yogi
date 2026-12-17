(defpackage :yogi/tests/view/gtk/text-sync
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/buffer
                #:buffer-modified-p
                #:buffer-string
                #:buffer-redo
                #:buffer-undo
                #:buffer-insert
                #:editor-point
                #:make-text-buffer
                #:open-editor)
  (:import-from :yogi/core/kill
                #:kill-region
                #:reset-kills
                #:yank
                #:yank-pop)
  (:import-from :yogi/view/gtk/buffer-view
                #:iter-at
                #:make-source-buffer)
  (:documentation "Tests for how the GtkSource buffers of the editors keep
the text of a buffer, in YOGI/VIEW/GTK/BUFFER-VIEW. They need no
window."))

(in-package :yogi/tests/view/gtk/text-sync)

(in-suite view-suite)


;;; Code:

(defun text (sbuf)
  "Return the text of the GtkSource buffer SBUF."
  (gir:property sbuf "text"))

(defun cursor (sbuf)
  "Return the offset of the cursor in SBUF."
  (gir:property sbuf "cursor-position"))

(defmacro with-two-editors ((buffer one two sbuf-one sbuf-two) &body body)
  "Do BODY with BUFFER a text in no file, ONE and TWO two editors of it,
and SBUF-ONE and SBUF-TWO the GtkSource buffers that copy it for them."
  `(let* ((,buffer (make-text-buffer "/nonexistent/locutus.txt"))
          (,one (open-editor ,buffer))
          (,sbuf-one (make-source-buffer ,buffer ,one))
          (,two (open-editor ,buffer))
          (,sbuf-two (make-source-buffer ,buffer ,two)))
     ,@body))

(test typing-goes-to-the-buffer-and-the-other-editor
  "What is typed in one GtkSource buffer is in the text of the buffer,
and in the GtkSource buffer of the other editor, and the cursors stay
by their words in each."
  (with-two-editors (buffer one two sbuf-one sbuf-two)
    (gir:invoke (sbuf-one 'insert-at-cursor) "héllo wörld λ" -1)
    (is (string= "héllo wörld λ" (buffer-string buffer)))
    (is (string= "héllo wörld λ" (text sbuf-two)))
    (gir:invoke (sbuf-two 'place-cursor) (iter-at sbuf-two 3))
    (is (= 3 (editor-point two)))
    (gir:invoke (sbuf-one 'insert) (iter-at sbuf-one 0) "ab" -1)
    (is (string= "abhéllo wörld λ" (text sbuf-two)))
    (is (= 5 (cursor sbuf-two)))
    (is (= 5 (editor-point two)))
    (is (= 15 (editor-point one)))
    (gir:invoke (sbuf-one 'delete) (iter-at sbuf-one 0)
                (iter-at sbuf-one 8))
    (is (string= "wörld λ" (buffer-string buffer)))
    (is (string= "wörld λ" (text sbuf-two)))
    (is (= 0 (cursor sbuf-two)))))

(test a-change-of-the-buffer-reaches-every-editor
  "A change made in the buffer is put in the GtkSource buffers of all its
editors, and so is undo, which the GtkSource buffers do not keep."
  (with-two-editors (buffer one two sbuf-one sbuf-two)
    (gir:invoke (sbuf-one 'insert-at-cursor) "world" -1)
    (buffer-insert buffer 0 ">> ")
    (is (string= ">> world" (text sbuf-one)))
    (is (string= ">> world" (text sbuf-two)))
    (is (= 8 (editor-point one)))
    (gir:invoke (sbuf-one 'undo))
    (is (string= ">> world" (text sbuf-one)))
    (buffer-undo buffer)
    (is (string= "world" (text sbuf-one)))
    (is (string= "world" (text sbuf-two)))
    (buffer-undo buffer)
    (is (string= "" (text sbuf-two)))
    (is (not (buffer-modified-p buffer)))
    (buffer-redo buffer)
    (is (string= "world" (text sbuf-one)))
    (is (string= "world" (text sbuf-two)))
    (is (buffer-modified-p buffer))))

(test a-user-action-is-one-change-for-undo
  "Changes made between the beginning and the end of a user action are
taken back together."
  (with-two-editors (buffer one two sbuf-one sbuf-two)
    (gir:invoke (sbuf-one 'insert-at-cursor) "abc" -1)
    (gir:invoke (sbuf-one 'begin-user-action))
    (gir:invoke (sbuf-one 'insert-at-cursor) "X" -1)
    (gir:invoke (sbuf-one 'insert-at-cursor) (string #\Newline) -1)
    (gir:invoke (sbuf-one 'end-user-action))
    (buffer-undo buffer)
    (is (string= "abc" (buffer-string buffer)))
    (is (string= "abc" (text sbuf-two)))))

(test a-kill-and-a-yank-reach-every-editor
  "Text killed and yanked by the core is taken out of, and put in, the
GtkSource buffers of every editor, and the cursors stay by their words."
  (reset-kills)
  (with-two-editors (buffer one two sbuf-one sbuf-two)
    (gir:invoke (sbuf-one 'insert-at-cursor) "hello big world" -1)
    (gir:invoke (sbuf-two 'place-cursor) (iter-at sbuf-two 0))
    (kill-region buffer 5 9)
    (is (string= "hello world" (text sbuf-one)))
    (is (string= "hello world" (text sbuf-two)))
    (is (= 11 (cursor sbuf-one)))
    (is (= 0 (cursor sbuf-two)))
    (yank buffer 5)
    (is (string= "hello big world" (text sbuf-one)))
    (is (string= "hello big world" (text sbuf-two)))
    (is (= 15 (cursor sbuf-one)))
    (is (= 0 (cursor sbuf-two)))
    (kill-region buffer 0 5)
    (yank buffer 10)
    (is (string= " big worldhello" (text sbuf-two)))
    (is (= 14 (yank-pop buffer 15)))
    (is (string= " big world big" (text sbuf-two)))
    (is (string= " big world big" (text sbuf-one)))
    (reset-kills)))
