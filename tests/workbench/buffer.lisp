(defpackage :yogi-tests/workbench/buffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/buffer
                #:buffer-delete
                #:buffer-insert
                #:buffer-size
                #:buffer-string
                #:make-messages-buffer
                #:make-text-buffer
                #:register-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-events
                #:make-fake-pane)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/workbench/pane
                #:*entry-scope-function*
                #:*files-changed-functions*
                #:*rest-function*
                #:pane-buffer
                #:pane-directory
                #:pane-frame)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p
                #:close-text-buffer
                #:forget-editor
                #:show-buffer
                #:write-buffer-file
                #:*slice-guard*
                #:*slice-margin*
                #:*slice-threshold*
                #:make-slice
                #:slice-adjust
                #:slice-at-end
                #:slice-end
                #:slice-end-line
                #:slice-first-line
                #:slice-length
                #:slice-global
                #:slice-local
                #:slice-move
                #:slice-needs-move-p
                #:slice-markers
                #:cut-marker
                #:slice-cuts
                #:*slice-line-limit*
                #:slice-start
                #:slice-text
                #:sliced-p)
  (:import-from :yogi/workbench/frame
                #:frame
                #:*pane-selected-functions*
                #:mark-views
                #:frame-active
                #:frame-views)
  (:documentation "Tests for the window of lines over a buffer, in
YOGI/WORKBENCH/BUFFER. They need no toolkit."))

(in-package :yogi-tests/workbench/buffer)


(in-suite workbench-suite)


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

(defun apply-plan (text plan)
  "Return TEXT, the text of the view of the old window, after the changes
of PLAN, as a view makes them."
  (dolist (step plan text)
    (ecase (first step)
      (:replace (setf text (second step)))
      (:delete (setf text (concatenate 'string
                                       (subseq text 0 (second step))
                                       (subseq text (third step)))))
      (:insert (setf text (concatenate
                           'string (subseq text 0 (second step))
                           (third step)
                           (subseq text (second step))))))))

(test a-moved-window-has-the-text-of-the-new-one
  "Making the changes of the plan on the text of the old window gives the
text of the window where it moved to, whichever way it went."
  (with-margins (10 3)
    (let* ((buffer (lines-buffer 1000))
           (slice (make-slice buffer 100)))
      (dolist (line '(105 112 140 95 80 400 2 999 998))
        (let ((text (slice-text slice)))
          (let ((plan (slice-move slice line)))
            (is (string= (slice-text slice) (apply-plan text plan)))))))))


;;; Long lines

(defmacro with-limit ((limit) &body body)
  "Do BODY with the lines of the windows cut after LIMIT characters."
  `(let ((*slice-line-limit* ,limit))
     ,@body))

(defun cut-lines-buffer (count longs)
  "Return a text buffer of COUNT lines like those of LINES-BUFFER, but
for the lines numbered LONGS, which have forty more characters."
  (let ((buffer (make-text-buffer "/nonexistent/locutus.txt")))
    (buffer-insert buffer 0
                   (with-output-to-string (out)
                     (dotimes (n count)
                       (format out "line ~D~:[~;~A~]~%" n (member n longs)
                               (make-string 40 :initial-element #\x)))))
    buffer))

(test a-long-line-is-cut-in-the-text-of-the-view
  "A line over the limit has its start and a marker in the view, and the
view is shorter than the text of the window."
  (with-limit (10)
    (with-margins (10 3)
      (let* ((buffer (cut-lines-buffer 30 '(12)))
             (slice (make-slice buffer 12))
             (text (slice-text slice)))
        (is (search "line 12xxx...[" text))
        (is (null (search "xxxxxxxx" text)))
        (is (= (length text) (slice-length slice)))
        (is (= 1 (length (slice-markers slice))))
        (destructuring-bind (at size) (first (slice-markers slice))
          (is (string= (cut-marker 37) (subseq text at (+ at size)))))))))

(test offsets-go-both-ways-through-a-cut
  "The offsets after a cut are shifted by the marker, a place in a cut
is the start of its marker, and a place in a marker is the end of its
cut."
  (with-limit (10)
    (with-margins (10 3)
      (let* ((buffer (cut-lines-buffer 30 '(12)))
             (slice (make-slice buffer 12))
             (hidden-at (+ (search "line 12xxxx" (buffer-string buffer 0))
                           10))
             (after (+ hidden-at 37))
             (size (length (cut-marker 37))))
        (slice-text slice)
        (is (= (- hidden-at (slice-start slice))
               (slice-local slice hidden-at)))
        (is (= (- hidden-at (slice-start slice))
               (slice-local slice (+ hidden-at 5))))
        (is (= (+ (- hidden-at (slice-start slice)) size)
               (slice-local slice after)))
        (is (= after (slice-global slice
                                   (+ (- hidden-at (slice-start slice))
                                      size))))
        (is (= after (slice-global slice
                                   (+ (- hidden-at (slice-start slice))
                                      3))))
        (is (= hidden-at (slice-global slice
                                       (- hidden-at (slice-start slice)))))
        (dolist (offset (list (slice-start slice) (+ (slice-start slice) 7)
                              (+ after 5) (slice-end slice)))
          (is (= offset (slice-global slice (slice-local slice offset)))))))))

(test a-change-near-a-cut-keeps-it-or-makes-the-window-again
  "A change before a cut or after it moves it, one in it makes the window
again, and so does one that starts where it ends."
  (with-limit (10)
    (with-margins (10 3)
      (let* ((buffer (cut-lines-buffer 30 '(12)))
             (slice (make-slice buffer 12))
             (hidden-at (+ (search "line 12xxxx" (buffer-string buffer 0))
                           10)))
        (slice-text slice)
        (is (eq :inside (slice-adjust slice (- hidden-at 4) 0 3)))
        (is (equal (list (cons (+ hidden-at 3) 37)) (slice-cuts slice)))
        (is (eq :inside (slice-adjust slice (+ hidden-at 3 37 2) 0 5)))
        (is (equal (list (cons (+ hidden-at 3) 37)) (slice-cuts slice)))
        (is (eq :overlap (slice-adjust slice (+ hidden-at 10) 0 1)))
        (is (eq :overlap (slice-adjust slice (+ hidden-at 3) 2 0)))))))

(test a-window-that-moves-keeps-the-cuts-it-has
  "The cuts of a window that moved are those of the lines it holds, as
the text of the new window has them."
  (with-limit (10)
    (with-margins (10 3)
      (let* ((buffer (cut-lines-buffer 400 '(100 105 130 131 300)))
             (slice (make-slice buffer 100)))
        (dolist (line '(105 112 135 95 80 300 150 2 399 100))
          (let ((text (slice-text slice))
                (plan (slice-move slice line)))
            (let ((markers (slice-markers slice))
                  (made (apply-plan text plan)))
              (is (string= (slice-text slice) made))
              (is (equal markers (slice-markers slice))))))))))


(test writing-a-new-file-tells-that-files-changed
  "A file that was not there is a change of the files, and one that was
there is not."
  (with-temp-tree (root '(("old.txt" . "x")))
    (let* ((calls 0)
           (*files-changed-functions*
             (list (lambda (view) (declare (ignore view)) (incf calls))))
           (view (make-fake-pane :location root)))
      (write-buffer-file view (make-text-buffer
                               (tree-path root "old.txt")))
      (is (= 0 calls))
      (write-buffer-file view (make-text-buffer
                               (tree-path root "locutus.txt")))
      (is (= 1 calls))
      (is (probe-file (tree-path root "locutus.txt"))))))

(test closable-buffers
  "A text can be closed from the list of buffers, a directory and the
messages cannot."
  (is (buffer-closable-p (make-text-buffer "/nonexistent/locutus.txt")))
  (is (not (buffer-closable-p (make-directory-buffer :location "/tmp"))))
  (is (not (buffer-closable-p (make-messages-buffer)))))

(defmethod show-buffer ((view fake-pane) buffer &key focus)
  (declare (ignore focus))
  (setf (pane-buffer view) buffer))

(defmethod forget-editor ((view fake-pane) buffer)
  (declare (ignore buffer)))

(defclass counted-frame (frame) ()
  (:documentation "A frame whose panes draw nothing."))

(defmethod mark-views ((frame counted-frame)) nil)

(defmacro with-two-texts ((frame view first second) &body body)
  "Run BODY with FRAME of one fake pane VIEW, and the registered text
buffers FIRST and SECOND, which are let go after."
  `(let* ((,view (make-fake-pane))
          (,frame (make-instance 'counted-frame))
          (,first (register-buffer
                   (make-text-buffer "/tmp/locutus-first.txt")))
          (,second (register-buffer
                    (make-text-buffer "/tmp/locutus-second.txt"))))
     (setf (frame-views ,frame) (list ,view)
           (frame-active ,frame) ,view)
     (unwind-protect (progn ,@body)
       (unregister-buffer ,first)
       (unregister-buffer ,second))))

(test closing-a-file-goes-back-to-the-directory-it-was-opened-from
  "A file that is closed gives back the directory it was opened in, and
not the file that was shown before, which is still open."
  (with-two-texts (frame view first second)
    (show-buffer view first)
    (show-buffer view (pane-directory view))
    (show-buffer view second)
    (close-text-buffer frame second)
    (is (equal '(:home) (fake-pane-events view)))
    (is (null (member second (yogi/workbench/pane:pane-back view))))))

(test closing-a-file-opened-from-a-file-goes-back-to-that-file
  "A file that was opened from another, not from a directory, is closed
back to that file, and when that is closed too, to the directory."
  (with-two-texts (frame view first second)
    (show-buffer view first)
    (show-buffer view second)
    (close-text-buffer frame second)
    (is (eq first (pane-buffer view)))
    (close-text-buffer frame first)
    (is (equal '(:home) (fake-pane-events view)))))

(test closing-the-last-file-rests-on-the-page-of-the-view
  "With nothing to go back to, the pane rests on the page of its view of
the rail, when it has one, and does not go to its directory."
  (with-two-texts (frame view first second)
    (let ((*rest-function* (lambda (pane)
                             (declare (ignore pane))
                             second)))
      (show-buffer view first)
      (close-text-buffer frame first)
      (is (eq second (pane-buffer view)))
      (is (null (fake-pane-events view))))))

(test closing-a-file-does-not-go-back-to-one-of-another-project
  "What a pane goes back to is not a file of another context or project
than the one that is there."
  (with-two-texts (frame view first second)
    (let* ((scope "scope-a")
           (*entry-scope-function* (lambda (frame entry)
                                     (declare (ignore frame entry))
                                     scope)))
      (setf (pane-frame view) frame)
      (show-buffer view first)
      (setf scope "scope-b")
      (show-buffer view second)
      (close-text-buffer frame second)
      (is (equal '(:home) (fake-pane-events view)))
      (setf scope "scope-a")
      (show-buffer view second)
      (close-text-buffer frame second)
      (is (eq first (pane-buffer view))))))

(test a-file-closed-in-one-pane-goes-from-the-others-too
  "A buffer is one for every pane: closing it takes it out of what each
pane goes back to."
  (with-two-texts (frame view first second)
    (let ((other (make-fake-pane)))
      (setf (frame-views frame) (list view other))
      (show-buffer view first)
      (show-buffer other first)
      (show-buffer other second)
      (show-buffer view second)
      (close-text-buffer frame first)
      (is (null (member first (yogi/workbench/pane:pane-back view))))
      (is (null (member first (yogi/workbench/pane:pane-back other)))))))

(test the-directory-key-goes-round-the-directories
  "C-x d brings back the directory of the pane, and, when it shows it
already, goes on to the directory of the next pane."
  (with-two-texts (frame view first second)
    (let ((other (make-fake-pane :location "/usr"))
          (*pane-selected-functions* '()))
      (setf (frame-views frame) (list view other))
      (show-buffer view first)
      (run-command :show-directory frame)
      (is (equal '(:home) (fake-pane-events view)))
      (setf (pane-buffer view) (pane-directory view))
      (run-command :show-directory frame)
      (is (eq other (frame-active frame))))))
