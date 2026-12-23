(defpackage :yogi/tests/ui/gtk/coloring
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/buffer
                #:buffer-decorations
                #:buffer-insert
                #:make-text-buffer
                #:open-editor)
  (:import-from :yogi/core/decoration
                #:add-decoration)
  (:import-from :yogi/core/mode
                #:buffer-setting)
  (:import-from :yogi/ui/gtk/buffer
                #:iter-at
                #:make-source-buffer)
  (:import-from :yogi/ui/gtk/coloring
                #:coloring-colored
                #:coloring-faces
                #:coloring-tags
                #:coloring-of
                #:color-lines)
  (:import-from :yogi/workbench/faces
                #:define-decoration-face)
  (:import-from :yogi/workbench/lisp-mode)
  (:documentation "Tests for the coloring of lines in
YOGI/UI/GTK/COLORING. They need no window."))

(in-package :yogi/tests/ui/gtk/coloring)

(in-suite workbench-suite)

;;; Code:

(defun lisp-text (text &optional (file "/nonexistent/locutus.lisp"))
  "Return a buffer for the file that has TEXT, a Lisp file if none is
given, and the GtkSource buffer of an editor of it."
  (let* ((buffer (make-text-buffer file)))
    (buffer-insert buffer 0 text)
    (values buffer (make-source-buffer buffer (open-editor buffer)))))

(defun has-tag-p (sbuf offset tag)
  "True when the character at OFFSET of SBUF has TAG."
  (let ((iter (iter-at sbuf offset)))
    (and (gir:invoke (iter 'has-tag) tag) t)))

(defun tagged-p (coloring sbuf offset kind)
  "True when the character at OFFSET of SBUF has the tag of KIND."
  (let ((tag (cdr (assoc kind (coloring-tags coloring)))))
    (and tag (has-tag-p sbuf offset tag))))

(test only-the-lines-asked-for-are-colored
  "The tokens of the lines given have tags, and those of other lines
have none."
  (let ((text (format nil "(defun a () 1)~%(defun b () 2)~%(defun c () 3)")))
    (multiple-value-bind (buffer sbuf) (lisp-text text)
      (declare (ignore buffer))
      (let ((coloring (coloring-of sbuf)))
        (is (color-lines coloring 1 1))
        (is (equal '(1 . 1) (coloring-colored coloring)))
        (is (not (tagged-p coloring sbuf 1 :definer)))
        (is (tagged-p coloring sbuf 16 :definer))
        (is (not (tagged-p coloring sbuf 32 :definer)))
        (is (color-lines coloring 0 2))
        (is (tagged-p coloring sbuf 1 :definer))
        (is (tagged-p coloring sbuf 32 :definer))))))

(test a-string-from-an-earlier-line-colors-the-window
  "A window that starts in a string is colored as the string it is."
  (let ((text (format nil "(a \"one~%two~%three\" b)~%(c)")))
    (multiple-value-bind (buffer sbuf) (lisp-text text)
      (declare (ignore buffer))
      (let ((coloring (coloring-of sbuf)))
        (is (color-lines coloring 2 2))
        (is (tagged-p coloring sbuf 12 :string))
        (is (not (tagged-p coloring sbuf 19 :string)))))))

(test a-long-line-is-not-colored
  "A line over :MAX-COLORED-LINE has no tags."
  (let ((text (format nil "(defun a ())~%\"~A\"~%(defun b ())"
                      (make-string 300 :initial-element #\x))))
    (multiple-value-bind (buffer sbuf) (lisp-text text)
      (setf (buffer-setting buffer :max-colored-line) 100)
      (let ((coloring (coloring-of sbuf)))
        (is (color-lines coloring 0 2))
        (is (tagged-p coloring sbuf 1 :definer))
        (is (not (tagged-p coloring sbuf 20 :string)))
        (is (tagged-p coloring sbuf (+ 13 303 1) :definer))))))

(test decorations-are-colored-by-their-faces
  "A decoration whose kind has a face has its color, in the lines
colored."
  (define-decoration-face :test-hit "#ff0000")
  (let ((text (format nil "(a b c)~%(d e f)")))
    (multiple-value-bind (buffer sbuf) (lisp-text text)
      (let* ((coloring (coloring-of sbuf))
             (tag (cdr (assoc :test-hit (coloring-faces coloring)))))
        (add-decoration (buffer-decorations buffer) 1 2 :test-hit)
        (add-decoration (buffer-decorations buffer) 9 10 :test-hit)
        (is (color-lines coloring 0 0))
        (is (has-tag-p sbuf 1 tag))
        (is (not (has-tag-p sbuf 9 tag)))))))

(test markdown-is-colored-with-weights-and-slants
  "A heading is bold, emphasis is italic, and a line is colored by the
state a fence before it left."
  (multiple-value-bind (buffer sbuf)
      (lisp-text (format nil "# Title~%*it*~%```~%# code~%```")
                 "/nonexistent/locutus.md")
    (declare (ignore buffer))
    (let* ((coloring (coloring-of sbuf))
           (heading (cdr (assoc :heading (coloring-tags coloring))))
           (emphasis (cdr (assoc :emphasis (coloring-tags coloring)))))
      (is (= 700 (gir:property heading "weight")))
      (is (= 2 (gir:property emphasis "style")))
      (is (color-lines coloring 0 4))
      (is (tagged-p coloring sbuf 2 :heading))
      (is (tagged-p coloring sbuf 9 :emphasis))
      (is (tagged-p coloring sbuf 21 :code))
      (is (not (tagged-p coloring sbuf 21 :heading))))))
