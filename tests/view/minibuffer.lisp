(defpackage :yogi/tests/view/minibuffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane-events
                #:fake-pane-said
                #:fake-pane-typed
                #:make-fake-pane)
  (:import-from :yogi/view/pane
                #:pane-prompt)
  (:import-from :yogi/view/minibuffer
                #:ask-path
                #:ask-yes-or-no
                #:matches-text
                #:prompt-key)
  (:documentation "Tests for YOGI/VIEW/MINIBUFFER, with a pane that draws
nothing."))

(in-package :yogi/tests/view/minibuffer)

(in-suite view-suite)


;;; Code:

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
