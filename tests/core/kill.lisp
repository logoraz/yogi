(defpackage :yogi/tests/core/kill
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:buffer-insert
                #:buffer-reload
                #:buffer-string
                #:buffer-undo
                #:make-scratch-buffer)
  (:import-from :yogi/core/kill
                #:*kill-ring*
                #:*kill-ring-max*
                #:*kill-send-function*
                #:copy-region-as-kill
                #:current-kill
                #:kill-new
                #:kill-receive
                #:kill-region
                #:line-kill-end
                #:note-yank
                #:reset-kills
                #:yank
                #:yank-pop)
  (:documentation "Tests for YOGI/CORE/KILL."))

(in-package :yogi/tests/core/kill)

;;; Code:

(in-suite core-suite)

(defun scratch (text)
  "Return a scratch buffer that holds TEXT, with nothing to undo."
  (let ((buffer (make-scratch-buffer)))
    (buffer-reload buffer text)
    buffer))

(defmacro with-clean-ring (&body body)
  "Do BODY with an empty kill ring, and nothing sent to a clipboard."
  `(let ((*kill-ring* '())
         (*kill-send-function* nil)
         (yogi/core/kill::*yank-pointer* '())
         (yogi/core/kill::*chain* nil)
         (yogi/core/kill::*last-yank* nil))
     ,@body))

(test a-kill-takes-the-text-out-and-puts-it-on-the-ring
  "Killing a range removes it from the text and makes it the newest entry,
which a yank puts back."
  (with-clean-ring
    (let ((buffer (scratch "hello world")))
      (is (string= "world" (kill-region buffer 6 11)))
      (is (string= "hello " (buffer-string buffer)))
      (is (equal '("world") *kill-ring*))
      (is (= 11 (yank buffer 6)))
      (is (string= "hello world" (buffer-string buffer))))))

(test copying-leaves-the-text-and-makes-an-entry
  "A copy puts the text on the ring and changes nothing."
  (with-clean-ring
    (let ((buffer (scratch "hello world")))
      (is (string= "hello" (copy-region-as-kill buffer 0 5)))
      (is (string= "hello world" (buffer-string buffer)))
      (is (equal '("hello") *kill-ring*))
      (is (null (copy-region-as-kill buffer 3 3)))
      (is (equal '("hello") *kill-ring*)))))

(test a-kill-is-sent-to-the-clipboard
  "What is put on the ring is handed to the function that copies it to
the clipboard, and what comes from the clipboard is not sent back."
  (with-clean-ring
    (let ((sent '()))
      (let ((*kill-send-function* (lambda (string) (push string sent)))
            (buffer (scratch "abc def")))
        (kill-region buffer 0 3)
        (kill-receive "from elsewhere")
        (is (equal '("abc") sent))
        (is (equal '("from elsewhere" "abc") *kill-ring*))))))

(test kills-in-a-row-make-one-entry
  "Kills at one place join: forward ones after the entry, backward ones
before it, and any typing or moving in between starts a new entry."
  (with-clean-ring
    (let ((buffer (scratch "one two three four")))
      (kill-region buffer 4 8)
      (kill-region buffer 4 10)
      (is (equal '("two three ") *kill-ring*))
      (is (string= "one four" (buffer-string buffer)))
      (kill-region buffer 3 4 :backward t)
      (is (equal '(" two three ") *kill-ring*))
      (is (string= "onefour" (buffer-string buffer)))
      (buffer-insert buffer 0 "x")
      (kill-region buffer 1 3)
      (is (= 2 (length *kill-ring*)))
      (kill-region buffer 4 5)
      (is (= 3 (length *kill-ring*))))))

(test killed-text-joins-in-the-order-of-the-kills
  "Backward kills put each new piece before what was already killed."
  (with-clean-ring
    (let ((buffer (scratch "abcdef")))
      (kill-region buffer 5 6 :backward t)
      (kill-region buffer 4 5 :backward t)
      (kill-region buffer 3 4 :backward t)
      (is (equal '("def") *kill-ring*))
      (is (string= "abc" (buffer-string buffer))))))

(test the-yank-pointer-goes-round-the-ring
  "The entries come in turn, newest first, and round to the newest."
  (with-clean-ring
    (kill-new "a")
    (kill-new "b")
    (kill-new "c")
    (is (string= "c" (current-kill 0)))
    (is (string= "b" (current-kill 1)))
    (is (string= "a" (current-kill 1)))
    (is (string= "c" (current-kill 1)))
    (is (string= "a" (current-kill -1)))
    (is (null (let ((*kill-ring* '())) (current-kill 0))))))

(test the-ring-keeps-no-more-than-its-limit
  "The oldest entries go when there are too many."
  (with-clean-ring
    (let ((*kill-ring-max* 3))
      (dolist (text '("a" "b" "c" "d"))
        (kill-new text))
      (is (equal '("d" "c" "b") *kill-ring*)))))

(test a-received-text-joins-the-ring-once
  "Text from the clipboard is a new entry unless it is the newest, and
nothing is made of an empty one."
  (with-clean-ring
    (is (kill-receive "x"))
    (is (not (kill-receive "x")))
    (is (not (kill-receive "")))
    (is (equal '("x") *kill-ring*))))

(test yank-pop-replaces-what-was-yanked
  "After a yank, the next entry takes the place of the text, one entry
further back each time, round to the first."
  (with-clean-ring
    (kill-new "one")
    (kill-new "two")
    (kill-new "three")
    (let ((buffer (scratch "[]")))
      (is (= 6 (yank buffer 1)))
      (is (string= "[three]" (buffer-string buffer)))
      (is (= 4 (yank-pop buffer 6)))
      (is (string= "[two]" (buffer-string buffer)))
      (is (= 4 (yank-pop buffer 4)))
      (is (string= "[one]" (buffer-string buffer)))
      (is (= 6 (yank-pop buffer 4)))
      (is (string= "[three]" (buffer-string buffer))))))

(test yank-pop-wants-a-yank-just-before
  "A pop is refused when nothing was yanked, when the cursor moved, or
when the text was changed since, and says why."
  (with-clean-ring
    (let ((buffer (scratch "text")))
      (is (equal '(nil :empty) (multiple-value-list (yank-pop buffer 0))))
      (kill-new "a")
      (kill-new "b")
      (is (equal '(nil :no-yank)
                 (multiple-value-list (yank-pop buffer 4))))
      (yank buffer 4)
      (is (equal '(nil :no-yank)
                 (multiple-value-list (yank-pop buffer 3))))
      (buffer-insert buffer 4 "!")
      (is (equal '(nil :no-yank)
                 (multiple-value-list (yank-pop buffer 5)))))))

(test a-text-put-in-by-the-window-can-be-popped
  "When the window puts in what another program had, and says so, a pop
replaces it with the entry before."
  (with-clean-ring
    (kill-new "old")
    (let ((buffer (scratch "ab")))
      (buffer-insert buffer 1 "new")
      (kill-receive "new")
      (note-yank buffer 1 4)
      (is (= 4 (yank-pop buffer 4)))
      (is (string= "aoldb" (buffer-string buffer))))))

(test a-yank-is-one-change-for-undo
  "A yank, and a pop, are taken back each as one change."
  (with-clean-ring
    (kill-new "xyz")
    (let ((buffer (scratch "ab")))
      (yank buffer 1)
      (is (string= "axyzb" (buffer-string buffer)))
      (buffer-undo buffer)
      (is (string= "ab" (buffer-string buffer))))))

(test a-kill-to-the-end-of-the-line
  "The kill goes to the end of the line, and when it is there already, it
takes the line break, and at the end of the text it takes nothing."
  (with-clean-ring
    (let ((buffer (scratch (format nil "one two~%~%last"))))
      (is (= 7 (line-kill-end buffer 4)))
      (is (= 8 (line-kill-end buffer 7)))
      (is (= 9 (line-kill-end buffer 8)))
      (is (= 13 (line-kill-end buffer 9)))
      (is (= 13 (line-kill-end buffer 13))))))

(test killing-lines-in-a-row-makes-one-entry
  "C-k twice at one place takes the rest of the line and then its break,
as one entry of the ring."
  (with-clean-ring
    (let ((buffer (scratch (format nil "abc def~%ghi"))))
      (kill-region buffer 4 (line-kill-end buffer 4))
      (kill-region buffer 4 (line-kill-end buffer 4))
      (is (equal (list (format nil "def~%")) *kill-ring*))
      (is (string= "abc ghi" (buffer-string buffer))))))
