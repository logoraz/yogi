(defpackage :yogi/tests/core/highlight
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:buffer-delete
                #:buffer-insert
                #:buffer-replace
                #:buffer-size
                #:make-scratch-buffer)
  (:import-from :yogi/core/highlight
                #:*chunk-lines*
                #:*max-tokenized-line*
                #:*sync-lines*
                #:find-lexer
                #:highlight-advance
                #:highlight-complete-p
                #:highlight-window
                #:highlighter-valid
                #:make-highlighter)
  (:import-from :yogi/core/lisp
                #:scan)
  (:documentation "Tests for YOGI/CORE/HIGHLIGHT."))

(in-package :yogi/tests/core/highlight)

;;; Code:

(in-suite core-suite)

(defun buffer-with (text)
  "Return a scratch buffer that holds TEXT."
  (let ((buffer (make-scratch-buffer)))
    (buffer-replace buffer 0 (buffer-size buffer) text)
    buffer))

(defun lisp-highlighter (buffer)
  "Return a highlighter of the Lisp in BUFFER."
  (make-highlighter buffer (find-lexer :lisp)))

(defun line-numbered (n)
  "Return N lines of Lisp that have strings, comments and forms in them,
and some that go over the lines."
  (with-output-to-string (out)
    (dotimes (i n)
      (case (mod i 7)
        (0 (format out "(defun f~D (x) \"doc ~D~%" i i))
        (1 (format out "  more doc\" (let ((a 1)) ; c~%"))
        (2 (format out "  #| block~%"))
        (3 (format out "  still |# (+ a x :key #\\c))~%"))
        (4 (format out "  #+nil (skipped~%"))
        (5 (format out "     form) 'done)~%"))
        (t (format out "(defvar *v~D* 1.5)~%" i))))))

(defun kinds-of (text tokens first last)
  "Return the kinds of the characters of TEXT from FIRST up to LAST that
TOKENS give."
  (let ((kinds (make-array (- last first) :initial-element nil)))
    (loop :for (start end kind) :in tokens
          :do (loop :for i :from (max start first) :below (min end last)
                    :unless (char= (char text i) #\Newline)
                      :do (setf (aref kinds (- i first)) kind)))
    kinds))

(defun line-range (text first last)
  "Return the start of the line FIRST of TEXT and the end of the line
LAST, counting from zero."
  (let ((start 0))
    (dotimes (i first)
      (setf start (1+ (position #\Newline text :start start))))
    (let ((end start))
      (dotimes (i (1+ (- last first)))
        (setf end (or (position #\Newline text :start end) (length text)))
        (when (< end (length text)) (incf end)))
      (values start end))))

(defun window-agrees-p (buffer text first last
                        &optional (highlighter (lisp-highlighter buffer)))
  "True when the window of the lines FIRST up to LAST is colored as the
whole text is, as HIGHLIGHTER, which is new if not given, tells it."
  (multiple-value-bind (start end) (line-range text first last)
    (multiple-value-bind (tokens ready)
        (highlight-window highlighter first last)
      (and ready
           (equalp (kinds-of text tokens start end)
                   (kinds-of text (scan text) start end))))))

(test a-window-is-colored-as-the-whole-text-is
  "The lines of a window anywhere in a text get the colors that they have
in the whole text, whatever goes over the lines before them."
  (let* ((text (line-numbered 700))
         (buffer (buffer-with text)))
    (dolist (window '((0 20) (3 9) (100 140) (333 400) (680 699)))
      (is (window-agrees-p buffer text (first window) (second window))))))

(test states-are-kept-and-forgotten-after-an-edit
  "The states are kept as far as they are worked out, and an edit makes
those after its line wrong and no others."
  (let* ((text (line-numbered 700))
         (buffer (buffer-with text))
         (highlighter (lisp-highlighter buffer)))
    (is (= 1 (highlighter-valid highlighter)))
    (highlight-window highlighter 300 310)
    (is (= 312 (highlighter-valid highlighter)))
    (highlight-window highlighter 10 20)
    (is (= 312 (highlighter-valid highlighter)))
    (multiple-value-bind (start) (line-range text 200 200)
      (buffer-insert buffer start "\"")
      (highlight-window highlighter 0 1)
      (is (= 201 (highlighter-valid highlighter))))
    (buffer-delete buffer 0 1)
    (highlight-window highlighter 0 1)
    (is (= 3 (highlighter-valid highlighter)))))

(test an-edit-that-opens-a-string-colors-what-follows
  "After a quote is typed, the lines after it are colored as the text is,
and after it is deleted, as it was."
  (let* ((text (line-numbered 300))
         (buffer (buffer-with text))
         (highlighter (lisp-highlighter buffer)))
    (highlight-window highlighter 250 260)
    (buffer-insert buffer 5 "\"")
    (let ((now (yogi/core/buffer:buffer-string buffer)))
      (multiple-value-bind (start end) (line-range now 250 260)
        (is (equalp (kinds-of now (highlight-window highlighter 250 260)
                              start end)
                    (kinds-of now (scan now) start end)))))
    (buffer-delete buffer 5 6)
    (is (window-agrees-p buffer text 250 260))))

(defun ready-p (highlighter first last)
  "True when the window of the lines FIRST up to LAST can be told."
  (and (nth-value 1 (highlight-window highlighter first last)) t))

(test the-states-are-worked-out-in-steps
  "ADVANCE reads a number of lines at a time and says whether there are
more, and a window far off waits for it when it is past the limit."
  (let* ((text (line-numbered 1000))
         (buffer (buffer-with text))
         (highlighter (lisp-highlighter buffer))
         (*chunk-lines* 50)
         (*sync-lines* 100))
    (multiple-value-bind (tokens ready)
        (highlight-window highlighter 800 810)
      (is (null tokens))
      (is (null ready)))
    (is (highlight-advance highlighter 300))
    (is (= 301 (highlighter-valid highlighter)))
    (is (not (ready-p highlighter 800 810)))
    (is (highlight-advance highlighter 400))
    (is (ready-p highlighter 800 810))
    (is (not (highlight-advance highlighter 5000)))
    (is (highlight-complete-p highlighter))
    (is (window-agrees-p buffer text 900 999 highlighter))))

(test a-long-line-is-left-plain
  "A line over the limit gets no tokens, and the others are as before."
  (let* ((long (make-string 500 :initial-element #\x))
         (text (format nil "(defun a ()~%\"~A\"~%(defun b ()~%"
                       long))
         (buffer (buffer-with text))
         (*max-tokenized-line* 100)
         (tokens (highlight-window (lisp-highlighter buffer) 0 2)))
    (is (not (find :string tokens :key #'third)))
    (is (find :definer tokens :key #'third))
    (is (= 2 (count :definer tokens :key #'third)))))

(test a-window-in-a-fenced-block-is-code
  "A window that starts inside a fence is colored as code, and the lines
after the fence closes are Markdown again."
  (let* ((text (format nil "# t~%```c~%(a)~%# no~%```~%# yes~%"))
         (buffer (buffer-with text))
         (highlighter (make-highlighter buffer (find-lexer :markdown))))
    (is (equal '((9 12 :code) (13 17 :code) (18 21 :fence))
               (highlight-window highlighter 2 4)))
    (is (equal '((22 27 :heading))
               (highlight-window highlighter 5 5)))))

(test a-window-in-a-block-of-lisp-keeps-the-state-of-the-lisp
  "A window that starts inside a block of Emacs Lisp, in a string that the
block has open, colors the string and the code after it."
  (let* ((text (format nil "```elisp~%(setq x \"a~%b\" ?c)~%```~%"))
         (buffer (buffer-with text))
         (highlighter (make-highlighter buffer (find-lexer :markdown))))
    (is (equal '((20 22 :string) (23 25 :character))
               (highlight-window highlighter 2 2)))))
