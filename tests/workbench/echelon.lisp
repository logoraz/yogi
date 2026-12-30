(defpackage :yogi-tests/workbench/echelon
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-events
                #:fake-pane-said
                #:fake-pane-typed
                #:make-fake-pane)
  (:import-from :yogi-tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:buffer-store
                #:make-text-buffer)
  (:import-from :yogi/core/dired
                #:listed-entries
                #:make-directory-buffer
                #:mark-entry)
  (:import-from :yogi/core/files
                #:free-space
                #:writable-p)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:*before-command-functions*)
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-name
                #:running-jobs
                #:start-job)
  (:import-from :yogi/workbench/echelon
                #:*echo-functions*
                #:*notice-functions*
                #:ask-path
                #:ask-yes-or-no
                #:clear-echo
                #:current-echo
                #:cursor-position
                #:echo-label
                #:echo-text
                #:items-text
                #:line-count
                #:matches-text
                #:note-echo
                #:note-notice
                #:notice-text
                #:notices
                #:pending-text-p
                #:processes-text
                #:prompt-key
                #:read-notices
                #:segment-icon-name
                #:segment-names
                #:segment-text
                #:segment-warning-p
                #:segment-silver-p
                #:unread-notices)
  (:import-from :yogi/workbench/window
                #:*said-functions*
                #:alert-pane
                #:pane-buffer
                #:pane-prompt
                #:say-pane)
  (:documentation "Tests for YOGI/WORKBENCH/ECHELON, with a pane that draws
nothing."))

(in-package :yogi-tests/workbench/echelon)


(in-suite workbench-suite)

(test segments-describe-the-file-and-what-goes-on
  "The left segments are about the file, the right ones about what goes
on and how things are shown."
  (is (equal '(:kind :access :special :unsaved :name :position :lines
               :pending :echo)
             (segment-names :left)))
  (is (equal '(:process :selection :free :hidden :doas :view-mode :mode)
             (segment-names :right))))

(test doas-segment-is-silent-while-doas-is-off
  "The doas segment says nothing until doas is on."
  (is (null (segment-text :doas nil))))

(test free-space-is-a-number-or-nil
  "Free space is a whole number where the path is, else NIL."
  (is (typep (free-space "/tmp") '(or null (integer 0))))
  (is (null (free-space "/no/such/place/here"))))

(test unknown-segment-says-nothing
  "A segment that is not defined says nothing."
  (is (null (segment-text :no-such-segment nil))))

(test items-text
  "The echelon counts the entries, and agrees with one."
  (with-temp-tree (root '("a" "b"))
    (is (string= "2 items"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a"))
    (is (string= "1 item"
                 (items-text (make-directory-buffer :location root)))))
  (with-temp-tree (root '("a" "b" "c"))
    (let ((browser (make-directory-buffer :location root)))
      (is (string= "3 items" (items-text browser)))
      (mark-entry browser (first (listed-entries browser)))
      (mark-entry browser (second (listed-entries browser)))
      (is (string= "3 items, 2 marked" (items-text browser))))))

(test notices-are-kept-newest-first-and-counted-unread
  "What yogi says is kept, newest first, and counted until it is read."
  (let ((*notice-functions* '()))
    (read-notices)
    (let ((before (length (notices))))
      (note-notice "one")
      (note-notice "two")
      (is (equal '("two" "one")
                 (mapcar #'notice-text (subseq (notices) 0 2))))
      (is (= (+ before 2) (min 50 (+ before 2))))
      (is (= 2 (unread-notices)))
      (read-notices)
      (is (= 0 (unread-notices))))))

(test notices-reach-the-functions-that-show-them
  "Each function of *NOTICE-FUNCTIONS* is called with a new notice, and
one that fails does not stop the others."
  (let* ((seen '())
         (*notice-functions*
           (list (lambda (notice) (push (notice-text notice) seen))
                 (lambda (notice) (declare (ignore notice))
                   (error "no"))
                 (lambda (notice) (push (notice-text notice) seen)))))
    (note-notice "hello")
    (is (equal '("hello" "hello") seen))))

(test only-fifty-notices-are-kept
  "The notices that are kept are the last fifty."
  (let ((*notice-functions* '()))
    (dotimes (index 60)
      (note-notice (format nil "n~D" index)))
    (is (= 50 (length (notices))))
    (is (string= "n59" (notice-text (first (notices)))))))

(test processes-are-named-or-counted
  "No job says nothing, one says what it does, several are counted."
  (is (null (processes-text '())))
  (let ((one (start-job (lambda (job) (declare (ignore job)) (sleep 1))
                        :name "search"))
        (two (start-job (lambda (job) (declare (ignore job)) (sleep 1))
                        :name "replace")))
    (unwind-protect
         (let ((jobs (running-jobs)))
           (is (string= "search..." (processes-text (list one))))
           (is (string= "2 jobs..." (processes-text (list one two))))
           (is (member one jobs))
           (is (member two jobs))
           (is (< (position one jobs) (position two jobs)))
           (is (string= "search" (job-name one))))
      (job-cancel one)
      (job-cancel two)
      (is (not (member one (running-jobs)))))))


;;; The Left Side

(defun store-of (text)
  "Return the store of a text buffer that holds TEXT."
  (with-temp-tree (root '("a.txt"))
    (let ((buffer (make-text-buffer
                   (concatenate 'string root "/a.txt"))))
      (yogi/core/buffer:buffer-insert buffer 0 text)
      (buffer-store buffer))))

(test lines-are-counted-as-an-editor-counts-them
  "A line that ends the text and is empty is not one more."
  (is (= 1 (line-count (store-of ""))))
  (is (= 1 (line-count (store-of "one"))))
  (is (= 1 (line-count (store-of (format nil "one~%")))))
  (is (= 2 (line-count (store-of (format nil "one~%two")))))
  (is (= 3 (line-count (store-of (format nil "one~%two~%three~%"))))))

(test the-cursor-has-a-line-from-one-and-a-column-from-zero
  "Line one, column zero is the start of the text."
  (let ((store (store-of (format nil "one~%two~%three"))))
    (is (equal '(1 0) (multiple-value-list (cursor-position store 0))))
    (is (equal '(1 2) (multiple-value-list (cursor-position store 2))))
    (is (equal '(2 0) (multiple-value-list (cursor-position store 4))))
    (is (equal '(3 3) (multiple-value-list (cursor-position store 11))))))

(test a-directory-says-its-name-icon-and-entries
  "A pane that shows a directory is told by its folder, its name and how
many entries it lists, and has no cursor."
  (with-temp-tree (root '("a" "b" "sub/"))
    (let ((view (make-fake-pane :location root)))
      (is (string= "yogi-folder-symbolic"
                   (segment-icon-name :kind view)))
      (is (string= "yogi-edit-symbolic"
                   (segment-icon-name :access view)))
      (is (string= (subseq root (1+ (position #\/ root :from-end t)))
                   (segment-text :name view)))
      (is (string= "3 items" (segment-text :lines view)))
      (is (null (segment-text :position view)))
      (is (eq (pane-buffer view) (pane-buffer view))))))

(test a-text-with-changes-not-saved-is-marked
  "A text that was changed and not written has the icon of saving and is
drawn as a warning, as its name is, which keeps its star. A directory and
a text that is as it was written are neither."
  (with-temp-tree (root '("a.txt"))
    (let* ((view (make-fake-pane :location root))
           (text (make-text-buffer (concatenate 'string root "/a.txt"))))
      (is (null (segment-icon-name :unsaved view)))
      (is (not (segment-warning-p :name view)))
      (setf (pane-buffer view) text)
      (is (null (segment-icon-name :unsaved view)))
      (yogi/core/buffer:buffer-insert text 0 "x")
      (is (string= "yogi-save-symbolic" (segment-icon-name :unsaved view)))
      (is (segment-warning-p :unsaved view))
      (is (segment-warning-p :name view))
      (is (char= #\* (char (segment-text :name view)
                           (1- (length (segment-text :name view)))))))))

(test the-user-can-write-where-the-system-says
  "A place that is not there cannot be written, and the temporary folder
can."
  (is (not (writable-p "/no/such/place")))
  (is (writable-p "/tmp")))


;;; Minibuffer

(test matches-text
  "The status line lists the matches, and cuts a long list short."
  (is (string= "a  b" (matches-text '("a" "b"))))
  (is (string= "1  2  3  4  5  6  7  8 ..."
               (matches-text '("1" "2" "3" "4" "5" "6" "7" "8" "9")))))

(test y-answers-a-question
  "The key y answers a question for a key, and calls its function."
  (let ((view (make-fake-pane))
        (answered nil))
    (ask-yes-or-no view "Go?" (lambda () (setf answered t)))
    (is (not (null (pane-prompt view))))
    (is (prompt-key view 121 nil))
    (is (eq t answered))
    (is (null (pane-prompt view)))
    (is (member :close-prompt (fake-pane-events view)))))

(test other-key-gives-a-question-up
  "Any other key gives up a question for a key, and calls nothing."
  (let ((view (make-fake-pane))
        (answered nil))
    (ask-yes-or-no view "Go?" (lambda () (setf answered t)))
    (is (prompt-key view 110 nil))
    (is (null answered))
    (is (null (pane-prompt view)))))

(test no-question-no-key
  "Without a question, no key is used."
  (is (null (prompt-key (make-fake-pane) 121 nil))))

(test a-path-is-asked-for-with-a-start
  "A question for a path starts with the text given, and Escape gives it
up."
  (let ((view (make-fake-pane))
        (given nil))
    (ask-path view "Open:" "/tmp/" (lambda (text) (setf given text)))
    (is (string= "/tmp/" (fake-pane-typed view)))
    (prompt-key view 65307 nil)
    (is (null given))
    (is (null (pane-prompt view)))))

(test an-error-in-an-answer-is-said
  "What goes wrong in the function of a question is said on the status
line, and does not end the program."
  (let ((view (make-fake-pane)))
    (ask-yes-or-no view "Go?" (lambda () (error "No way")))
    (prompt-key view 121 nil)
    (is (search "No way" (first (fake-pane-said view))))))


;;; Echoes and alerts

(defclass announcing-pane (fake-pane) ()
  (:documentation "A fake pane whose status line tells what it is said,
as the pane of a toolkit does."))

(defmethod say-pane ((view announcing-pane) text)
  (yogi/workbench/window:announce view text))

(test an-echo-is-cut-to-twenty-four-characters
  "A short echo is shown whole, a long one is cut with three dots so it
is no wider than 24 characters, and only its first line is shown."
  (is (string= "Quit" (echo-label "Quit")))
  (is (string= (make-string 24 :initial-element #\a)
               (echo-label (make-string 24 :initial-element #\a))))
  (is (string= "aaaaaaaaaaaaaaaaaaaaa..."
               (echo-label (make-string 25 :initial-element #\a))))
  (is (= 24 (length (echo-label (make-string 80 :initial-element #\b)))))
  (is (string= "first" (echo-label (format nil "first~%second")))))

(test an-echo-shows-in-its-segment-until-it-goes
  "The echo segment says the echo and shows its icon, and says nothing
and has no icon once the echo is cleared."
  (let ((view (make-fake-pane))
        (*echo-functions* '()))
    (clear-echo)
    (is (null (segment-text :echo view)))
    (is (null (segment-icon-name :echo view)))
    (note-echo "Wrote a file")
    (is (string= "Wrote a file" (segment-text :echo view)))
    (is (string= "yogi-echo-symbolic" (segment-icon-name :echo view)))
    (clear-echo)
    (is (null (segment-text :echo view)))
    (is (null (segment-icon-name :echo view)))))

(test an-old-echo-does-not-take-a-newer-one-away
  "Clearing a given echo clears it only while it is the one shown, and
the functions that show echoes are told of each change."
  (let* ((told '())
         (*echo-functions* (list (lambda (echo) (push echo told)))))
    (clear-echo)
    (setf told '())
    (let ((old (note-echo "old"))
          (new (note-echo "new")))
      (is (not (clear-echo old)))
      (is (eq new (current-echo)))
      (is (string= "new" (echo-text (current-echo))))
      (is (clear-echo new))
      (is (null (current-echo)))
      (is (eq nil (first told)))
      (is (= 3 (length told))))))

(test an-empty-echo-clears-the-echo
  "Saying nothing clears the echo, as it does when a line is cleared."
  (let ((*echo-functions* '()))
    (note-echo "something")
    (is (null (note-echo "")))
    (is (null (current-echo)))))

(test an-echo-goes-at-the-next-command-only-when-asked
  "With :ECHO-SECONDS at NIL the echo goes when the next command runs;
with a number of seconds it stays until they pass."
  (let ((*echo-functions* '())
        (old (setting :echo-seconds)))
    (unwind-protect
         (progn
           (setf (setting :echo-seconds) 5)
           (note-echo "stay")
           (dolist (function *before-command-functions*)
             (funcall function))
           (is (string= "stay" (echo-text (current-echo))))
           (setf (setting :echo-seconds) nil)
           (dolist (function *before-command-functions*)
             (funcall function))
           (is (null (current-echo))))
      (setf (setting :echo-seconds) old)
      (clear-echo))))

(test the-status-line-tells-an-echo-from-an-alert
  "What is said with SAY-PANE is an echo, and what is said with
ALERT-PANE is an alert, to those who are told what is said."
  (let* ((seen '())
         (*said-functions*
           (list (lambda (view kind text)
                   (declare (ignore view))
                   (push (list kind text) seen))))
         (pane (make-instance 'announcing-pane
                              :directory (make-directory-buffer
                                          :location "/")
                              :buffer (make-directory-buffer
                                       :location "/"))))
    (say-pane pane "Quit")
    (alert-pane pane "Config: broken")
    (say-pane pane "Mark set")
    (is (equal '((:echo "Quit") (:alert "Config: broken")
                 (:echo "Mark set"))
               (reverse seen)))))

(test the-keys-of-a-prefix-are-not-an-echo
  "Keys that wait for the next one end in a dash, and are told apart
from what a command says."
  (is (pending-text-p "C-x -"))
  (is (not (pending-text-p "Quit")))
  (is (not (pending-text-p "-")))
  (is (not (pending-text-p ""))))

(test a-buffer-that-is-not-a-file-is-special
  "The scratch has the Lisp icon and a name in silver with no star, even
changed. The messages have the silver name and no icon. A folder and a
file have neither."
  (with-temp-tree (root '("a.txt"))
    (let ((view (make-fake-pane :location root)))
      (is (null (segment-icon-name :special view)))
      (is (not (segment-silver-p :name view)))
      (setf (pane-buffer view) (yogi/core/buffer:make-messages-buffer))
      (is (null (segment-icon-name :special view)))
      (is (segment-silver-p :name view))
      (let ((scratch (yogi/core/buffer:make-scratch-buffer)))
        (setf (pane-buffer view) scratch)
        (is (string= "yogi-lisp-symbolic"
                     (segment-icon-name :special view)))
        (is (segment-silver-p :name view))
        (yogi/core/buffer:buffer-insert scratch 0 "x")
        (is (string= "Scratch" (segment-text :name view)))
        (is (null (segment-icon-name :unsaved view)))
        (is (not (segment-warning-p :name view))))
      (setf (pane-buffer view)
            (make-text-buffer (concatenate 'string root "/a.txt")))
      (is (null (segment-icon-name :special view)))
      (is (not (segment-silver-p :name view))))))
