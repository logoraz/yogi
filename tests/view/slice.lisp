(defpackage :yogi/tests/view/slice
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
                #:make-text-buffer)
  (:import-from :yogi/view/slice
                #:*slice-guard*
                #:*slice-margin*
                #:*slice-threshold*
                #:make-slice
                #:slice-adjust
                #:slice-at-end
                #:slice-end
                #:slice-end-line
                #:slice-first-line
                #:slice-global
                #:slice-local
                #:slice-move
                #:slice-needs-move-p
                #:slice-plan
                #:slice-start
                #:slice-text
                #:sliced-p)
  (:documentation "Tests for the window of lines over a buffer, in
YOGI/VIEW/SLICE. They need no toolkit."))

(in-package :yogi/tests/view/slice)

(in-suite view-suite)


;;; Code:

(defun lines-buffer (count)
  "Return a text buffer of COUNT lines, each the word line, a space and
its number counted from zero, with a break after it."
  (let ((buffer (make-text-buffer "/nonexistent/locutus.txt")))
    (buffer-insert buffer 0
                   (with-output-to-string (out)
                     (dotimes (n count)
                       (format out "line ~D~%" n))))
    buffer))

(defmacro with-margins ((margin guard) &body body)
  "Do BODY with the margin of the windows MARGIN lines and the guard
GUARD lines."
  `(let ((*slice-margin* ,margin)
         (*slice-guard* ,guard))
     ,@body))

(test big-texts-are-sliced
  "Only a text above the threshold is shown through a window."
  (let ((buffer (lines-buffer 10)))
    (let ((*slice-threshold* 1000000))
      (is (null (sliced-p buffer))))
    (let ((*slice-threshold* 10))
      (is (eq t (sliced-p buffer))))))

(test a-window-holds-the-margins-around-its-line
  "The window made around a line starts a margin before it, and holds
two margins after it, and its text is those lines."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100)))
      (is (= 90 (slice-first-line slice)))
      (is (= 120 (slice-end-line slice)))
      (is (string= (format nil "line 90~%") (subseq (slice-text slice) 0 8)))
      (is (string= (format nil "line 119~%")
                   (subseq (slice-text slice)
                           (- (length (slice-text slice)) 9)))))))

(test a-window-stops-at-the-ends-of-the-text
  "Near the start the window starts at the first line, and near the end it
reaches the end of the text."
  (with-margins (10 3)
    (let ((buffer (lines-buffer 50)))
      (let ((slice (make-slice buffer 2)))
        (is (= 0 (slice-first-line slice)))
        (is (= 0 (slice-start slice))))
      (let ((slice (make-slice buffer 45)))
        (is (= 51 (slice-end-line slice)))
        (is (eq t (slice-at-end slice)))
        (is (= (buffer-size buffer) (slice-end slice)))))))

(test offsets-go-both-ways
  "A place of the buffer and the place in the window agree, and a place
outside the window is kept inside it."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100)))
      (is (= 0 (slice-local slice (slice-start slice))))
      (is (= 5 (slice-local slice (+ 5 (slice-start slice)))))
      (is (= (+ 5 (slice-start slice)) (slice-global slice 5)))
      (is (= 0 (slice-local slice 0)))
      (is (= (- (slice-end slice) (slice-start slice))
             (slice-local slice (buffer-size buffer)))))))

(defun mirror (buffer slice local-text start deleted inserted)
  "Do on LOCAL-TEXT, the text of a view of SLICE, what a change of BUFFER
that put the string INSERTED in place of DELETED characters at START does,
as a view does, and return the new text. Return :REMAKE when the window
has to be made again."
  (let ((place (slice-adjust slice start deleted (length inserted))))
    (ecase place
      ((:before :after) local-text)
      (:inside
       (let ((at (slice-local slice start)))
         (concatenate 'string (subseq local-text 0 at) inserted
                      (subseq local-text (+ at deleted)))))
      (:overlap :remake))))

(defun check-window (buffer slice local-text)
  "True when LOCAL-TEXT is what the text of SLICE should be now."
  (and (string= local-text (slice-text slice))
       (string= local-text
                (buffer-string buffer (slice-start slice) (slice-end slice)))))

(test a-change-before-the-window-moves-it
  "Text put in or taken out before the window leaves its text, and moves
where it starts."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100))
           (text (slice-text slice)))
      (buffer-insert buffer 0 "locutus
")
      (is (eq :before (slice-adjust slice 0 0 8)))
      (is (check-window buffer slice text))
      (buffer-delete buffer 0 8)
      (is (eq :before (slice-adjust slice 0 8 0)))
      (is (check-window buffer slice text)))))

(test a-change-inside-the-window-is-made-in-its-text
  "Typing, deleting and joining lines inside the window go to the text
the view has, at the place in the window."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100))
           (text (slice-text slice))
           (at (+ (slice-start slice) 12)))
      (buffer-insert buffer at "locutus
")
      (setf text (mirror buffer slice text at 0 (format nil "locutus~%")))
      (is (check-window buffer slice text))
      (buffer-delete buffer (+ at 3) (+ at 14))
      (setf text (mirror buffer slice text (+ at 3) 11 ""))
      (is (check-window buffer slice text)))))

(test a-change-after-the-window-leaves-it
  "A change past its end changes nothing of it."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100))
           (text (slice-text slice))
           (end (slice-end slice)))
      (buffer-insert buffer end "locutus
")
      (is (eq :after (slice-adjust slice end 0 8)))
      (is (check-window buffer slice text)))))

(test text-added-at-the-end-is-in-a-window-that-reaches-it
  "A window that reaches the end of the text takes what is added there."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 50))
           (slice (make-slice buffer 45))
           (text (slice-text slice))
           (end (buffer-size buffer)))
      (buffer-insert buffer end "locutus")
      (setf text (mirror buffer slice text end 0 "locutus"))
      (is (check-window buffer slice text)))))

(test a-change-over-an-edge-makes-the-window-again
  "A change that reaches over an edge of the window, or takes the line
break before it, is not made in the text, but asks for a new window."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100))
           (start (slice-start slice))
           (end (slice-end slice)))
      (is (eq :overlap (slice-adjust slice (- start 3) 3 0)))
      (is (eq :overlap (slice-adjust slice (- end 3) 6 0))))))

(test the-window-moves-when-what-is-on-show-nears-an-edge
  "Within the guard of an edge that has more text beyond it, the window
is to move, and nowhere else."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100)))
      (is (null (slice-needs-move-p slice 100 110)))
      (is (eq t (slice-needs-move-p slice 91 100)))
      (is (eq t (slice-needs-move-p slice 100 118)))
      (let ((top (make-slice buffer 2)))
        (is (null (slice-needs-move-p top 0 10)))))))

(test moving-the-window-gives-a-plan-of-the-changes
  "The plan to turn the old window into the new one takes the lines that
are left out and puts in the ones that come, and the windows that share
nothing are replaced."
  (is (equal '((:insert 10 20 30) (:delete 0 5))
             (slice-plan 10 20 15 30)))
  (is (equal '((:delete 5 10) (:insert 0 5 10))
             (slice-plan 10 20 5 15)))
  (is (equal '((:replace 30 40)) (slice-plan 10 20 30 40)))
  (is (equal '((:replace 0 5)) (slice-plan 10 20 0 5))))

(defun apply-plan (buffer text plan old-start)
  "Return TEXT, the text of the window that began at OLD-START, after
the changes of PLAN, as a view makes them."
  (dolist (step plan text)
    (ecase (first step)
      (:replace (setf text (buffer-string buffer (second step)
                                          (third step))))
      (:delete (setf text (concatenate 'string
                                       (subseq text 0 (second step))
                                       (subseq text (third step)))))
      (:insert (setf text (concatenate
                           'string (subseq text 0 (second step))
                           (buffer-string buffer (third step) (fourth step))
                           (subseq text (second step))))))))

(test a-moved-window-has-the-text-of-the-new-one
  "Making the changes of the plan on the text of the old window gives the
text of the window where it moved to, whichever way it went."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100)))
      (dolist (line '(105 112 140 95 80 400 2 999 998))
        (let ((text (slice-text slice)))
          (multiple-value-bind (old-start old-end) (slice-move slice line)
            (let ((plan (slice-plan old-start old-end (slice-start slice)
                                    (slice-end slice))))
              (is (string= (slice-text slice)
                           (apply-plan buffer text plan old-start))))))))))
