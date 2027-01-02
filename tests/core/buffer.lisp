(defpackage :yogi-tests/core/buffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/decoration
                #:add-decoration
                #:decorations-in)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/history
                #:history-current
                #:history-root
                #:jump-to
                #:node-children
                #:step-back)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:add-change-hook
                #:buffer-decorations
                #:*edit-log-size*
                #:buffer-delete
                #:buffer-edits-since
                #:buffer-version
                #:decorate-from-snapshot
                #:buffer-edits
                #:buffer-insert
                #:buffer-reload
                #:buffer-replace
                #:buffer-size
                #:buffer-string
                #:buffer-redo
                #:buffer-undo
                #:buffer-undo-history
                #:clear-mark
                #:close-editor
                #:editor-mark
                #:editor-mark-kind
                #:editor-point
                #:make-marker
                #:mark-buffer-saved
                #:marker-position
                #:open-editor
                #:remove-change-hook
                #:set-mark
                #:set-marker
                #:with-change-group
                #:delete-marker
                #:buffer-kind
                #:buffer-label
                #:make-scribe-buffer
                #:buffer-name
                #:buffer-busy-p
                #:buffer-status
                #:find-buffer
                #:find-text-buffer
                #:log-message
                #:make-messages-buffer
                #:make-scratch-buffer
                #:make-search-buffer
                #:make-special-buffer
                #:make-text-buffer
                #:buffer-display-name
                #:neighbor-buffer
                #:notify-buffers
                #:messages-lines
                #:register-buffer
                #:rename-buffer-paths
                #:run-buffer-job
                #:search-buffer-hits
                #:search-buffer-query
                #:start-search
                #:text-buffer-modified-p
                #:text-buffer-path
                #:the-messages-buffer
                #:the-scratch-buffer
                #:unregister-buffer
                #:watch-buffers
                #:watch-messages)
  (:import-from :yogi/core/process
                #:job-cancelled-p
                #:job-wait)
  (:import-from :yogi/core/files
                #:hit-name
                #:write-text-file)
  (:documentation "Tests for YOGI/CORE/BUFFER."))

(in-package :yogi-tests/core/buffer)

;;; Code:

(in-suite core-suite)

(test kinds
  "Each sort of buffer says what it is."
  (is (eq :directory (buffer-kind (make-directory-buffer :location "/"))))
  (is (eq :text (buffer-kind (make-text-buffer "/tmp/a.lisp"))))
  (is (eq :messages (buffer-kind (make-messages-buffer))))
  (is (eq :special (buffer-kind (make-special-buffer "favorites")))))

(test directory-buffers-are-called-by-their-place
  "A directory shows the last part of where it is, and the root a slash,
so that several are told apart by what they show."
  (is (string= "tmp" (buffer-display-name
                      (make-directory-buffer :location "/tmp"))))
  (is (string= "/" (buffer-display-name
                    (make-directory-buffer :location "/")))))

(test scratch-buffer-is-text-with-no-file
  "The scratch buffer is a text that is in no file, until it is saved
to one, and no search for a file finds it."
  (let ((*buffers* '()))
    (let ((scratch (the-scratch-buffer)))
      (is (eq :text (buffer-kind scratch)))
      (is (string= "*scratch*" (buffer-name scratch)))
      (is (null (text-buffer-path scratch)))
      (is (string= "Lisp Notes" (buffer-label scratch)))
      (is (eq scratch (the-scratch-buffer)))
      (is (null (find-text-buffer "/tmp/a.lisp")))
      (is (typep (make-scratch-buffer) 'yogi/core/buffer:scratch-buffer)))))

(test a-special-buffer-is-shown-without-stars
  "The name of the scratch and of the messages is shown with no stars and
a capital; the name of a text of a file is shown as it is."
  (is (string= "Scratch" (buffer-display-name (make-scratch-buffer))))
  (is (string= "Messages"
               (buffer-display-name (make-messages-buffer "*messages*" 2))))
  (is (string= "a.txt"
               (buffer-display-name (make-text-buffer "/tmp/a.txt")))))

(test neighbor-buffer-goes-round
  "The next and the previous buffer wrap at the ends, and a buffer that
is not in the list gives the first, or the last going back."
  (let ((list '(a b c)))
    (is (eq 'b (neighbor-buffer list 'a 1)))
    (is (eq 'a (neighbor-buffer list 'c 1)))
    (is (eq 'c (neighbor-buffer list 'a -1)))
    (is (eq 'a (neighbor-buffer list 'x 1)))
    (is (eq 'c (neighbor-buffer list 'x -1)))
    (is (null (neighbor-buffer '() 'a 1)))))

(test text-buffer-is-named-for-its-file
  "A text buffer is called by the last part of its path, unless named."
  (is (string= "a.lisp" (buffer-name (make-text-buffer "/tmp/a.lisp"))))
  (is (string= "x" (buffer-name (make-text-buffer "/tmp/a.lisp" "x")))))

(test registered-buffers-have-unique-names
  "A name that is taken gets a number, and buffers are found by name."
  (let ((*buffers* '()))
    (let ((one (register-buffer (make-text-buffer "/a/x.lisp")))
          (two (register-buffer (make-text-buffer "/b/x.lisp"))))
      (is (string= "x.lisp" (buffer-name one)))
      (is (string= "x.lisp<2>" (buffer-name two)))
      (is (eq two (find-buffer "x.lisp<2>")))
      (is (eq two (find-text-buffer "/b/x.lisp")))
      (is (null (find-text-buffer "/c/x.lisp")))
      (unregister-buffer one)
      (is (equal (list two) *buffers*)))))

(test messages-keep-lines-in-order
  "Lines are kept oldest first, and watchers hear each one."
  (let ((buffer (make-messages-buffer))
        (heard '()))
    (watch-messages buffer (lambda (line) (push line heard)))
    (log-message buffer "one")
    (is (equal '("two" "three") (log-message buffer
                                             (format nil "two~%three"))))
    (is (equal '("one" "two" "three") (messages-lines buffer)))
    (is (equal '("three" "two" "one") heard))))

(test messages-keep-only-the-limit
  "The oldest lines go when there are more than the limit."
  (let ((buffer (make-messages-buffer "*messages*" 2)))
    (dolist (text '("a" "b" "c"))
      (log-message buffer text))
    (is (equal '("b" "c") (messages-lines buffer)))))

(test labels-say-what-a-buffer-holds
  "A text is labelled by its path, with a * once it was changed."
  (let ((buffer (make-text-buffer "/tmp/a.lisp")))
    (is (string= "/tmp/a.lisp" (buffer-label buffer)))
    (setf (text-buffer-modified-p buffer) t)
    (is (string= "/tmp/a.lisp*" (buffer-label buffer))))
  (is (string= "Yogi messages" (buffer-label (make-messages-buffer))))
  (is (string= "Start Page" (buffer-label (make-scribe-buffer)))))

(test the-messages-buffer-is-opened-once
  "There is one messages buffer, however often it is asked for."
  (let ((*buffers* '()))
    (let ((buffer (the-messages-buffer)))
      (is (eq buffer (the-messages-buffer)))
      (is (equal (list buffer) *buffers*)))))

(test watchers-hear-of-buffers-opened-and-closed
  "A watcher is called when a buffer is registered, unregistered, or the
buffers are said to have changed."
  (let ((*buffers* '())
        (yogi/core/buffer::*buffer-watchers* '())
        (count 0))
    (watch-buffers (lambda () (incf count)))
    (let ((buffer (register-buffer (make-text-buffer "/tmp/a.lisp"))))
      (is (= 1 count))
      (notify-buffers)
      (is (= 2 count))
      (unregister-buffer buffer)
      (is (= 3 count)))))

(test a-buffer-has-no-work-at-first
  "A buffer is idle until work is started for it."
  (let ((buffer (make-text-buffer "/tmp/a.lisp")))
    (is (eq :idle (buffer-status buffer)))
    (is (not (buffer-busy-p buffer)))))

(test starting-work-cancels-the-work-before
  "A buffer has one job at a time: starting another cancels the one
that was going on, and tells the buffers when it is over."
  (let ((told 0)
        (buffer (make-text-buffer "/tmp/a.lisp"))
        (done '())
        (old yogi/core/buffer::*buffer-watchers*))
    (unwind-protect
         (progn
           (setf yogi/core/buffer::*buffer-watchers*
                 (list (lambda () (incf told))))
           (let ((first (run-buffer-job
                         buffer
                         (lambda (job)
                           (loop :until (job-cancelled-p job)
                                 :do (sleep 0.001))
                           :first)
                         :on-done (lambda (value) (push value done)))))
             (is (buffer-busy-p buffer))
             (let ((second (run-buffer-job
                            buffer
                            (lambda (job) (declare (ignore job)) :second)
                            :on-done (lambda (value)
                                       (push value done)))))
               (job-wait first)
               (job-wait second)
               (is (job-cancelled-p first))
               (is (equal '(:second) done))
               (is (eq :done (buffer-status buffer)))
               (is (= 1 told)))))
      (setf yogi/core/buffer::*buffer-watchers* old))))

(test search-buffer-collects-hits
  "A search fills the buffer with what it found, the best first."
  (with-temp-tree (root '("alpha.txt" "beta.txt" ("sub" . ("alpha2.txt"))))
    (let ((buffer (make-search-buffer root)))
      (job-wait (start-search buffer "alpha"))
      (is (equal '("alpha.txt" "sub/alpha2.txt")
                 (mapcar #'hit-name (search-buffer-hits buffer))))
      (is (string= "alpha" (search-buffer-query buffer)))
      (is (eq :done (buffer-status buffer))))))

(test a-new-search-drops-the-old-hits
  "Starting a search again begins from nothing."
  (with-temp-tree (root '("alpha.txt" "beta.txt"))
    (let ((buffer (make-search-buffer root)))
      (job-wait (start-search buffer "alpha"))
      (job-wait (start-search buffer "beta"))
      (is (equal '("beta.txt")
                 (mapcar #'hit-name (search-buffer-hits buffer)))))))

(test search-buffer-label-names-root-and-query
  "The label of a search says where, and for what."
  (let ((buffer (make-search-buffer "/tmp")))
    (is (eq :search (buffer-kind buffer)))
    (is (string= "/tmp" (buffer-label buffer)))))


;;; Text

(defun scratch (text)
  "Return a text buffer, in no file, that holds TEXT."
  (let ((buffer (make-text-buffer "/nonexistent/locutus.txt")))
    (buffer-reload buffer text)))

(test text-is-read-and-changed-through-the-buffer
  "A text starts empty when its file is not there, and holds what is put
in, up to the ends."
  (let ((buffer (make-text-buffer "/nonexistent/locutus.txt")))
    (is (= 0 (buffer-size buffer)))
    (buffer-insert buffer 0 "hello world")
    (buffer-delete buffer 5 11)
    (buffer-replace buffer 0 1 "J")
    (is (string= "Jello" (buffer-string buffer)))
    (is (string= "ell" (buffer-string buffer 1 4)))
    (signals error (buffer-replace buffer 3 9 "x"))
    (signals error (buffer-replace buffer 4 2 "x"))))

(test the-scratch-buffer-starts-with-its-text
  "The scratch buffer holds the text for notes, and a file its own."
  (is (string= yogi/core/buffer:*scratch-text*
               (buffer-string (make-scratch-buffer))))
  (with-temp-tree (root '("a.txt"))
    (let ((path (tree-path root "a.txt")))
      (write-text-file path "from a file")
      (is (string= "from a file"
                   (buffer-string (make-text-buffer path)))))))

(test markers-follow-the-text
  "A marker stays by the same words as text is put in and taken out
before it, and one inside what is taken out comes to its start."
  (let* ((buffer (scratch "0123456789"))
         (before (make-marker buffer 2))
         (after (make-marker buffer 8))
         (inside (make-marker buffer 5)))
    (buffer-insert buffer 0 "ab")
    (is (= 4 (marker-position before)))
    (is (= 10 (marker-position after)))
    (buffer-delete buffer 4 9)
    (is (= 4 (marker-position before)))
    (is (= 4 (marker-position inside)))
    (is (= 5 (marker-position after)))))

(test gravity-says-which-way-a-marker-goes-at-an-insert
  "Text put in at a marker goes after a marker of gravity :LEFT, and
before one of gravity :RIGHT."
  (let* ((buffer (scratch "abcd"))
         (left (make-marker buffer 2 :gravity :left))
         (right (make-marker buffer 2 :gravity :right)))
    (buffer-insert buffer 2 "XY")
    (is (= 2 (marker-position left)))
    (is (= 4 (marker-position right)))
    (buffer-replace buffer 2 4 "Z")
    (is (= 2 (marker-position left)))
    (is (= 3 (marker-position right)))))

(test a-marker-can-be-moved-and-let-go
  "A marker is put where it is told, within the text, and when it is let
go the text no longer moves it."
  (let* ((buffer (scratch "abcd"))
         (marker (make-marker buffer 1)))
    (is (= 4 (set-marker marker 99)))
    (is (= 0 (set-marker marker -3)))
    (delete-marker marker)
    (buffer-insert buffer 0 "xx")
    (is (= 0 (marker-position marker)))))

(test edits-are-done-as-one-change-from-the-last
  "Edits are given in the offsets of the text before them, the ones at one
offset keep their order, and undo takes them all back together."
  (let ((buffer (scratch "abcdef")))
    (buffer-edits buffer '((0 0 "1") (0 0 "2") (2 2 "X") (6 0 "!")))
    (is (string= "12abXef!" (buffer-string buffer)))
    (is (text-buffer-modified-p buffer))
    (is (= 6 (buffer-undo buffer)))
    (is (string= "abcdef" (buffer-string buffer)))
    (is (not (text-buffer-modified-p buffer)))
    (is (null (buffer-undo buffer)))))

(test undo-takes-back-a-group-and-a-run-of-typing
  "Changes in a group are one for undo, and characters typed one after
another are, up to the end of a line."
  (let ((buffer (scratch "")))
    (loop :for char :across "abc"
          :do (buffer-insert buffer (buffer-size buffer) (string char)))
    (buffer-insert buffer 3 (string #\Newline))
    (buffer-insert buffer 4 "d")
    (with-change-group (buffer)
      (buffer-insert buffer 0 "1")
      (buffer-insert buffer 0 "2"))
    (is (string= "21abc
d" (buffer-string buffer)))
    (buffer-undo buffer)
    (is (string= "abc
d" (buffer-string buffer)))
    (buffer-undo buffer)
    (is (string= "abc
" (buffer-string buffer)))
    (buffer-undo buffer)
    (is (string= "" (buffer-string buffer)))))

(test deleting-backwards-is-one-run-for-undo
  "Characters deleted one after another, backwards or forwards, come back
together."
  (let ((buffer (scratch "abcdef")))
    (buffer-delete buffer 5 6)
    (buffer-delete buffer 4 5)
    (buffer-delete buffer 3 4)
    (buffer-undo buffer)
    (is (string= "abcdef" (buffer-string buffer)))
    (buffer-delete buffer 0 1)
    (buffer-delete buffer 0 1)
    (buffer-undo buffer)
    (is (string= "abcdef" (buffer-string buffer)))))

(test modified-is-true-until-the-text-is-as-it-was-saved
  "A text is modified when it changed, not when it is back as it was saved,
and a save is where undo returns to."
  (let ((buffer (scratch "one")))
    (is (not (text-buffer-modified-p buffer)))
    (buffer-insert buffer 3 "!")
    (is (text-buffer-modified-p buffer))
    (mark-buffer-saved buffer)
    (is (not (text-buffer-modified-p buffer)))
    (buffer-insert buffer 0 "x")
    (is (text-buffer-modified-p buffer))
    (buffer-undo buffer)
    (is (not (text-buffer-modified-p buffer)))
    (buffer-undo buffer)
    (is (text-buffer-modified-p buffer))))

(test hooks-hear-each-change-and-its-origin
  "A hook is told the start, the text deleted, the text put in, and where
the change came from, for typing, undo and the rest."
  (let ((buffer (scratch "abc"))
        (heard '()))
    (let ((hook (add-change-hook
                 buffer (lambda (buffer start deleted inserted origin)
                          (declare (ignore buffer))
                          (push (list start deleted inserted origin)
                                heard)))))
      (buffer-replace buffer 1 2 "XY" :origin :typed)
      (buffer-undo buffer)
      (is (equal '((1 "XY" "b" :undo) (1 "b" "XY" :typed)) heard))
      (remove-change-hook buffer hook)
      (buffer-insert buffer 0 "z")
      (is (= 2 (length heard))))))

(test reload-changes-only-what-differs
  "A text read again changes the middle of it alone, so a marker before
and one after stay by their words, and nothing is left to undo."
  (let* ((buffer (scratch "head OLD tail"))
         (before (make-marker buffer 2))
         (after (make-marker buffer 11)))
    (buffer-insert buffer 0 "x")
    (buffer-reload buffer "xhead A NEWER tail")
    (is (string= "xhead A NEWER tail" (buffer-string buffer)))
    (is (= 3 (marker-position before)))
    (is (= 16 (marker-position after)))
    (is (not (text-buffer-modified-p buffer)))
    (is (null (buffer-undo buffer)))
    (buffer-reload buffer "")
    (is (= 0 (buffer-size buffer)))))

(test an-editor-has-a-cursor-and-a-mark-of-its-own
  "Two editors of one text each keep their place as it is changed, the
cursor goes after text put in at it, and the mark does not."
  (let* ((buffer (scratch "hello world"))
         (one (open-editor buffer))
         (two (open-editor buffer)))
    (setf (editor-point one) 5)
    (setf (editor-point two) 11)
    (set-mark one :position 5)
    (is (eq :region (editor-mark-kind one)))
    (buffer-insert buffer 5 ",")
    (is (= 6 (editor-point one)))
    (is (= 5 (editor-mark one)))
    (is (= 12 (editor-point two)))
    (buffer-delete buffer 0 3)
    (is (= 3 (editor-point one)))
    (is (= 2 (editor-mark one)))
    (clear-mark one)
    (is (null (editor-mark one)))
    (is (null (editor-mark-kind one)))
    (set-mark one :kind :rectangle)
    (is (eq :rectangle (editor-mark-kind one)))
    (close-editor one)
    (close-editor two)
    (is (null (yogi/core/buffer::buffer-markers buffer)))))

(test an-editor-calls-what-it-was-to-do-when-closed
  "What an editor is to do when it is closed is done once."
  (let* ((buffer (scratch "x"))
         (editor (open-editor buffer))
         (count 0))
    (yogi/core/buffer:editor-on-close editor (lambda () (incf count)))
    (close-editor editor)
    (close-editor editor)
    (is (= 1 count))))

(test the-messages-are-a-text-with-the-last-line-first
  "The text of the messages is the lines, the last said first, and the
oldest are taken from the end when there are too many."
  (let ((buffer (make-messages-buffer "*m*" 3)))
    (log-message buffer "one")
    (log-message buffer (format nil "two~%three"))
    (is (string= (format nil "three~%two~%one") (buffer-string buffer)))
    (log-message buffer "four")
    (is (string= (format nil "four~%three~%two") (buffer-string buffer)))
    (is (equal '("two" "three" "four") (messages-lines buffer)))))

(test redo-makes-again-what-undo-took-back
  "Redo does again, in the order they were made, the changes that undo
took back, and the text is modified or not as it was at each place."
  (let ((buffer (scratch "abc")))
    (with-change-group (buffer)
      (buffer-insert buffer 0 "1")
      (buffer-insert buffer 1 "2"))
    (buffer-insert buffer 5 "!")
    (is (string= "12abc!" (buffer-string buffer)))
    (buffer-undo buffer)
    (buffer-undo buffer)
    (is (string= "abc" (buffer-string buffer)))
    (is (not (text-buffer-modified-p buffer)))
    (is (= 2 (buffer-redo buffer)))
    (is (string= "12abc" (buffer-string buffer)))
    (is (text-buffer-modified-p buffer))
    (is (= 6 (buffer-redo buffer)))
    (is (string= "12abc!" (buffer-string buffer)))
    (is (null (buffer-redo buffer)))))

(test a-change-after-undo-adds-a-branch
  "Undo, then a new change, keeps what was taken back as another branch:
redo follows the newest, and the tree holds both."
  (let ((buffer (scratch "abc")))
    (buffer-insert buffer 3 "X")
    (buffer-undo buffer)
    (buffer-insert buffer 3 "Y")
    (is (string= "abcY" (buffer-string buffer)))
    (let ((root (history-root (buffer-undo-history buffer))))
      (is (= 2 (length (node-children root)))))
    (buffer-undo buffer)
    (is (string= "abc" (buffer-string buffer)))
    (buffer-redo buffer)
    (is (string= "abcY" (buffer-string buffer)))
    (is (null (buffer-redo buffer)))))

(test an-older-branch-can-be-gone-back-to
  "With the history of the undo, the branch that was left can be made the
way forward again."
  (let ((buffer (scratch "abc")))
    (buffer-insert buffer 3 "X")
    (buffer-undo buffer)
    (buffer-insert buffer 3 "Y")
    (buffer-undo buffer)
    (let* ((history (buffer-undo-history buffer))
           (older (first (node-children (history-root history)))))
      (jump-to history older)
      (step-back history)
      (is (string= "abc" (buffer-string buffer)))
      (buffer-redo buffer)
      (is (string= "abcX" (buffer-string buffer))))))

(test typing-is-not-merged-into-a-place-that-was-saved
  "Typing on after a save is a change of its own, so the saved place is
still what undo goes back to, and the text is modified in between."
  (let ((buffer (scratch "")))
    (buffer-insert buffer 0 "a")
    (mark-buffer-saved buffer)
    (buffer-insert buffer 1 "b")
    (is (text-buffer-modified-p buffer))
    (is (string= "ab" (buffer-string buffer)))
    (buffer-undo buffer)
    (is (string= "a" (buffer-string buffer)))
    (is (not (text-buffer-modified-p buffer)))))

(test typing-is-not-merged-into-a-place-with-others-after-it
  "A place that has another after it is never added to, as typing on
there would change what redo does for the branch that is there."
  (let ((buffer (scratch "")))
    (buffer-insert buffer 0 "a")
    (buffer-insert buffer 0 "x")
    (buffer-undo buffer)
    (buffer-insert buffer 1 "b")
    (is (string= "ab" (buffer-string buffer)))
    (buffer-undo buffer)
    (let* ((history (buffer-undo-history buffer))
           (place (history-current history))
           (older (first (node-children place))))
      (is (= 2 (length (node-children place))))
      (jump-to history older)
      (step-back history)
      (buffer-redo buffer)
      (is (string= "xa" (buffer-string buffer))))))

(test redo-reaches-the-saved-place-and-the-text-is-not-modified
  "Redo to where the text was saved says it is not modified."
  (let ((buffer (scratch "one")))
    (buffer-insert buffer 3 "!")
    (mark-buffer-saved buffer)
    (buffer-undo buffer)
    (is (text-buffer-modified-p buffer))
    (buffer-redo buffer)
    (is (not (text-buffer-modified-p buffer)))))

(test reload-leaves-nothing-to-redo
  "A text read again has no undo tree to go back or forward in."
  (let ((buffer (scratch "one")))
    (buffer-insert buffer 3 "!")
    (buffer-undo buffer)
    (buffer-reload buffer "two")
    (is (null (buffer-redo buffer)))
    (is (null (buffer-undo buffer)))))

(defun buffer-with (text)
  "Return a scratch buffer that holds TEXT."
  (let ((buffer (make-scratch-buffer)))
    (buffer-replace buffer 0 (buffer-size buffer) text)
    buffer))

(test decorations-follow-the-text-of-a-buffer
  "Decorations move with every change, whether it is made, undone or a
reload."
  (let ((buffer (buffer-with "hello world")))
    (add-decoration (buffer-decorations buffer) 6 11 :hit)
    (buffer-insert buffer 0 ">> ")
    (is (equal '((9 14 :hit nil))
               (decorations-in (buffer-decorations buffer) 0 100)))
    (buffer-undo buffer)
    (is (equal '((6 11 :hit nil))
               (decorations-in (buffer-decorations buffer) 0 100)))
    (buffer-reload buffer "hello brave world")
    (is (equal '((12 17 :hit nil))
               (decorations-in (buffer-decorations buffer) 0 100)))
    (buffer-delete buffer 0 17)
    (is (null (decorations-in (buffer-decorations buffer) 0 100)))))

(test the-version-and-the-log-tell-what-changed-since
  "A snapshot's ranges are moved through the changes made after it, and
are refused when the log no longer goes back so far."
  (let* ((buffer (buffer-with "abcdefghij"))
         (version (buffer-version buffer)))
    (is (equal '() (buffer-edits-since buffer version)))
    (buffer-insert buffer 0 "XX")
    (buffer-delete buffer 5 7)
    (is (= (+ version 2) (buffer-version buffer)))
    (is (equal '((0 0 2) (5 2 0)) (buffer-edits-since buffer version)))
    (is (= 2 (decorate-from-snapshot
              buffer version '((6 8 :hit) (0 1 :other)))))
    (is (equal '((2 3 :other nil) (6 8 :hit nil))
               (remove-if-not (lambda (d) (member (third d) '(:hit :other)))
                              (decorations-in (buffer-decorations buffer)
                                              0 100)))))
  (let* ((buffer (buffer-with "abc"))
         (*edit-log-size* 3))
    (dotimes (i 20)
      (buffer-insert buffer 0 "x"))
    (is (eq :unknown (buffer-edits-since buffer 0)))
    (is (eq :unknown (decorate-from-snapshot buffer 0 '((0 1 :hit)))))
    (is (= 3 (length (buffer-edits-since
                      buffer (- (buffer-version buffer) 3)))))))

(test renaming-a-file-moves-its-buffer
  "A buffer of a renamed file is on the new path and called by the new
name, and so are the buffers of the files in a renamed directory. Others
are left alone."
  (let ((*buffers* '()))
    (let ((file (register-buffer (make-text-buffer "/w/a/x.lisp")))
          (inside (register-buffer (make-text-buffer "/w/a/b/y.lisp")))
          (other (register-buffer (make-text-buffer "/w/ab/z.lisp")))
          (given (register-buffer (make-text-buffer "/w/a/q.lisp" "notes"))))
      (is (equal (list file) (rename-buffer-paths "/w/a/x.lisp"
                                                  "/w/a/w.lisp")))
      (is (string= "/w/a/w.lisp" (text-buffer-path file)))
      (is (string= "w.lisp" (buffer-name file)))
      (is (= 3 (length (rename-buffer-paths "/w/a" "/v/c"))))
      (is (string= "/v/c/w.lisp" (text-buffer-path file)))
      (is (string= "/v/c/b/y.lisp" (text-buffer-path inside)))
      (is (string= "y.lisp" (buffer-name inside)))
      (is (string= "/w/ab/z.lisp" (text-buffer-path other)))
      (is (string= "notes" (buffer-name given)))
      (is (string= "/v/c/q.lisp" (text-buffer-path given))))))

(test a-renamed-buffer-name-stays-unique
  "A buffer that has a number after its name is called by the new name, and
one that moves to where another of the name is gets a name of its own."
  (let ((*buffers* '()))
    (let ((one (register-buffer (make-text-buffer "/w/x.lisp")))
          (two (register-buffer (make-text-buffer "/v/x.lisp"))))
      (is (string= "x.lisp<2>" (buffer-name two)))
      (rename-buffer-paths "/v/x.lisp" "/v/y.lisp")
      (is (string= "y.lisp" (buffer-name two)))
      (rename-buffer-paths "/v/y.lisp" "/u/x.lisp")
      (is (string= "x.lisp<2>" (buffer-name two)))
      (is (string= "x.lisp" (buffer-name one))))))
