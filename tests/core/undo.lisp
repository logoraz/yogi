(defpackage :yogi-tests/core/undo
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting-names)
  (:import-from :yogi/core/highlight
                #:define-lexer
                #:find-lexer)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:command-names
                #:define-command
                #:define-keymap
                #:keymap-names
                #:lookup-key
                #:parse-keys
                #:unbind-key)
  (:import-from :yogi/core/mode
                #:add-mode-hook
                #:define-mode
                #:find-mode
                #:mode-label)
  (:import-from :yogi/core/undo
                #:add-hook
                #:call-with-undo-log
                #:make-undo-log
                #:record-undo
                #:remove-hook
                #:undo-log-run
                #:undo-log-size)
  (:documentation "Tests for YOGI/CORE/UNDO, and for what the parts of
yogi that register things say they would undo."))

(in-package :yogi-tests/core/undo)

;;; Code:

(in-suite core-suite)

(defvar *hook* '()
  "A list of hooks for the tests.")

(defmacro recording ((log) &body body)
  "Run BODY with an undo log kept in LOG, a new variable."
  `(let ((,log (make-undo-log)))
     (call-with-undo-log ,log (lambda () ,@body))
     ,log))

(test record-outside-a-log
  "Nothing is kept when no undo log is being kept."
  (let ((log (make-undo-log)))
    (record-undo (lambda () nil))
    (is (= 0 (undo-log-size log)))))

(test undo-runs-last-first
  "What was recorded is taken back, the last first, and only once."
  (let* ((order '())
         (log (recording (log)
                (record-undo (lambda () (push 1 order)))
                (record-undo (lambda () (push 2 order))))))
    (is (= 2 (undo-log-size log)))
    (is (null (undo-log-run log)))
    (is (equal '(1 2) order))
    (is (= 0 (undo-log-size log)))
    (undo-log-run log)
    (is (equal '(1 2) order))))

(test undo-goes-on-after-a-failure
  "A function that fails does not keep the others from running, and its
reason is returned."
  (let* ((ran nil)
         (log (recording (log)
                (record-undo (lambda () (setf ran t)))
                (record-undo (lambda () (error "no"))))))
    (is (equal '("no") (undo-log-run log)))
    (is (eq t ran))))

(test hooks-are-undone
  "ADD-HOOK puts a function on a list, once, and the log takes it off."
  (setf *hook* '())
  (flet ((one () 1))
    (let ((log (recording (log)
                 (add-hook *hook* #'one)
                 (add-hook *hook* #'one))))
      (is (equal (list #'one) *hook*))
      (is (= 1 (undo-log-size log)))
      (undo-log-run log)
      (is (null *hook*))
      (add-hook *hook* #'one)
      (is (equal (list #'one) *hook*))
      (remove-hook *hook* #'one)
      (is (null *hook*)))))

(test commands-are-undone
  "A command that was defined goes, and one that was replaced comes
back."
  (define-command :undo-test (view) "First." 1)
  (let ((log (recording (log)
               (define-command :undo-test (view) "Second." 2)
               (define-command :undo-test-new (view) "New." 3))))
    (is (member :undo-test-new (command-names)))
    (undo-log-run log))
  (is (not (member :undo-test-new (command-names))))
  (is (member :undo-test (command-names)))
  (is (string= "First." (yogi/core/keymap:command-documentation
                         :undo-test))))

(test keys-are-undone
  "A key that was bound is free again, one that was rebound has its old
binding, and one that was unbound is bound again."
  (define-keymap :undo-keys "For the tests.")
  (bind-key :undo-keys "C-c a" :first)
  (let ((log (recording (log)
               (bind-key :undo-keys "C-c a" :second)
               (bind-key :undo-keys "C-c b" :third)
               (unbind-key :undo-keys "C-c a"))))
    (is (null (lookup-key :undo-keys (parse-keys "C-c a"))))
    (undo-log-run log))
  (is (eq :first (lookup-key :undo-keys (parse-keys "C-c a"))))
  (is (null (lookup-key :undo-keys (parse-keys "C-c b")))))

(test keymaps-are-undone
  "A keymap that was made goes."
  (let ((log (recording (log)
               (define-keymap :undo-new "For the tests."))))
    (is (member :undo-new (keymap-names)))
    (undo-log-run log)
    (is (not (member :undo-new (keymap-names))))))

(test modes-are-undone
  "A mode that was defined goes, one that was changed is as it was, and a
hook that was added is taken off."
  (define-mode :undo-mode :label "First")
  (let ((log (recording (log)
               (define-mode :undo-mode :label "Second")
               (define-mode :undo-mode-new :label "New" :parent :text)
               (add-mode-hook :undo-mode #'identity))))
    (is (string= "Second" (mode-label (find-mode :undo-mode))))
    (is (find-mode :undo-mode-new))
    (undo-log-run log))
  (is (string= "First" (mode-label (find-mode :undo-mode))))
  (is (null (find-mode :undo-mode-new)))
  (is (null (yogi/core/mode::mode-hooks (find-mode :undo-mode)))))

(test lexers-are-undone
  "A lexer that was defined goes."
  (let ((log (recording (log)
               (define-lexer :undo-lexer #'identity #'identity))))
    (is (find-lexer :undo-lexer))
    (undo-log-run log)
    (is (null (find-lexer :undo-lexer)))))

(test settings-are-undone
  "A setting that was defined goes."
  (let ((log (recording (log)
               (define-setting :undo-setting 1 :type 'integer))))
    (is (member :undo-setting (setting-names)))
    (undo-log-run log)
    (is (not (member :undo-setting (setting-names))))))
