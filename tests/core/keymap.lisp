(defpackage :yogi-tests/core/keymap
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:chord-string
                #:command-context
                #:command-documentation
                #:command-keys
                #:command-keymaps
                #:command-names
                #:define-command
                #:*recent-commands*
                #:command-count
                #:command-usage
                #:define-key
                #:define-keymap
                #:dispatch-key
                #:keymap-bindings
                #:keymap-error
                #:keymap-names
                #:lookup-key
                #:note-command-run
                #:restore-command-usage
                #:parse-keys
                #:run-key
                #:unbind-key)
  (:documentation "Tests for YOGI/CORE/KEYMAP."))

(in-package :yogi-tests/core/keymap)

;;; Code:

(in-suite core-suite)


;;; Code:

(define-keymap :test-keys "Keys for the tests.")

(defvar *seen* '()
  "What the commands of the tests were called with, last one first.")

(define-command :test-note (context)
  "Note the context."
  (push context *seen*))

(define-command :test-pass (context)
  "Pass, as a command does that has nothing to do."
  (declare (ignore context))
  :pass)

(defun clear-test-keys ()
  "Take the bindings of the tests away, and what was seen."
  (dolist (binding (keymap-bindings :test-keys))
    (unbind-key :test-keys (car binding)))
  (setf *seen* '()))

(test chord-string-of-presses
  "A key press is written as Emacs writes it."
  (is (equal "C-x" (chord-string 120 4)))
  (is (equal "C-x" (chord-string 88 4)))
  (is (equal "C-n" (chord-string 110 '(:control-mask))))
  (is (equal "M-x" (chord-string 120 8)))
  (is (equal "s-x" (chord-string 120 64)))
  (is (equal "m" (chord-string 109 0)))
  (is (equal "m" (chord-string 109 (logior 2 16))))
  (is (equal "U" (chord-string 85 1)))
  (is (equal "(" (chord-string 40 1)))
  (is (equal "Tab" (chord-string 65289 0)))
  (is (equal "Delete" (chord-string 65439 0)))
  (is (equal "S-Delete" (chord-string 65535 1)))
  (is (equal "C-S-Delete" (chord-string 65535 5)))
  (is (equal "F9" (chord-string 65478 0)))
  (is (null (chord-string 65505 0))))

(test parse-keys-written
  "Keys are written as Emacs writes them, and come out the same way a
press does."
  (is (equal '("C-x" "3") (parse-keys "C-x 3")))
  (is (equal '("C-x") (parse-keys "  C-X ")))
  (is (equal '("C-M-x") (parse-keys "M-C-x")))
  (is (equal '("S-Delete") (parse-keys "S-Delete")))
  (is (equal '("C--") (parse-keys "C--")))
  (is (equal '("U") (parse-keys "U")))
  (is (equal (chord-string 65535 1) (first (parse-keys "S-Delete"))))
  (signals keymap-error (parse-keys ""))
  (signals keymap-error (parse-keys "C-"))
  (signals keymap-error (parse-keys "S-a"))
  (signals keymap-error (parse-keys "C-x Nothing")))

(test bind-and-look-up
  "A key is bound to a command, and a prefix has a keymap of its own."
  (clear-test-keys)
  (bind-key :test-keys "q" :test-note)
  (bind-key :test-keys "C-x 3" :test-note)
  (bind-key :test-keys "C-x 4 f" :test-pass)
  (is (equal '(:test-note :command)
             (multiple-value-list (lookup-key :test-keys '("q")))))
  (is (eq :prefix (nth-value 1 (lookup-key :test-keys '("C-x")))))
  (is (eq :command (nth-value 1 (lookup-key :test-keys '("C-x" "3")))))
  (is (eq :prefix (nth-value 1 (lookup-key :test-keys '("C-x" "4")))))
  (is (eq :test-pass (lookup-key :test-keys '("C-x" "4" "f"))))
  (is (null (lookup-key :test-keys '("C-x" "5"))))
  (is (null (lookup-key :test-keys '("q" "x"))))
  (is (equal '(("C-x 3" . :test-note) ("C-x 4 f" . :test-pass)
               ("q" . :test-note))
             (keymap-bindings :test-keys)))
  (bind-key :test-keys "q" :test-pass)
  (is (eq :test-pass (lookup-key :test-keys '("q"))))
  (signals keymap-error (bind-key :test-keys "q x" :test-note))
  (signals keymap-error (bind-key :no-such-keymap "q" :test-note))
  (clear-test-keys))

(test unbind
  "Unbinding takes a key out, and says whether there was one."
  (clear-test-keys)
  (bind-key :test-keys "C-x 3" :test-note)
  (is (unbind-key :test-keys "C-x 3"))
  (is (null (unbind-key :test-keys "C-x 3")))
  (is (null (unbind-key :test-keys "z 3")))
  (is (null (lookup-key :test-keys '("C-x" "3"))))
  (clear-test-keys))

(test run-key-for-context
  "A key runs its command with the context, unless it passes."
  (clear-test-keys)
  (bind-key :test-keys "q" :test-note)
  (bind-key :test-keys "w" :test-pass)
  (bind-key :test-keys "e" (lambda (context) (push (list context) *seen*)))
  (bind-key :test-keys "C-x 3" :test-note)
  (is (run-key :test-keys 113 0 :here))
  (is (equal '(:here) *seen*))
  (is (null (run-key :test-keys 119 0 :here)))
  (is (run-key :test-keys 101 0 :there))
  (is (equal '((:there) :here) *seen*))
  (is (null (run-key :test-keys 122 0 :here)))
  (is (null (run-key :test-keys 120 4 :here)))
  (is (null (run-key :test-keys 65505 0 :here)))
  (bind-key :test-keys "r" :test-no-such-command)
  (signals keymap-error (run-key :test-keys 114 0 :here))
  (clear-test-keys))

(test dispatch-prefix
  "A prefix waits for the key that goes with it."
  (clear-test-keys)
  (bind-key :test-keys "C-x 3" :test-note)
  (bind-key :test-keys "q" :test-note)
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '() 120 4 :ctx)
    (is (equal '("C-x") pending))
    (is (eq t used))
    (is (null undefined)))
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '("C-x") 65505 0 :ctx)
    (is (equal '("C-x") pending))
    (is (null used))
    (is (null undefined)))
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '("C-x") 51 0 :ctx)
    (is (null pending))
    (is (eq t used))
    (is (null undefined)))
  (is (equal '(:ctx) *seen*))
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '("C-x") 122 0 :ctx)
    (is (null pending))
    (is (eq t used))
    (is (equal '("C-x" "z") undefined)))
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '() 122 0 :ctx)
    (is (null pending))
    (is (null used))
    (is (null undefined)))
  (multiple-value-bind (pending used undefined)
      (dispatch-key :test-keys '() 113 0 :ctx)
    (is (null pending))
    (is (eq t used))
    (is (null undefined)))
  (is (equal '(:ctx :ctx) *seen*))
  (clear-test-keys))

(test commands-are-documented
  "A command is there by its name, with what it does."
  (is (member :test-note (command-names)))
  (is (equal "Note the context." (command-documentation :test-note)))
  (is (null (command-documentation :test-no-such-command))))

(test default-bindings-have-commands
  "Every key that yogi binds by default is bound to a command that is
defined."
  (dolist (name (keymap-names))
    (dolist (binding (keymap-bindings name))
      (when (keywordp (cdr binding))
        (is (member (cdr binding) (command-names))
            "~A in ~S is bound to ~S, which is no command."
            (car binding) name (cdr binding))))))

(test command-context-is-what-it-is-for
  "A command is for what its argument is called."
  (is (eq :context (command-context :test-note)))
  (is (eq :frame (command-context :split-pane)))
  (is (eq :view (command-context :toggle-view-mode)))
  (is (null (command-context :test-no-such-command))))

(test command-keys-and-keymaps
  "The keys a command is bound to, and the keymaps they are in."
  (is (equal "C-x 3" (command-keys :split-pane)))
  (is (member :frame (command-keymaps :split-pane)))
  (is (null (command-keys :test-no-such-command)))
  (is (null (command-keymaps :test-no-such-command))))

(test note-command-run-moves-to-front
  "Running a command again makes it the last one, without a copy, and
counts it."
  (let ((*recent-commands* '(:a :b)))
    (is (zerop (command-count :test-never-run)))
    (note-command-run :b)
    (is (equal '(:b :a) *recent-commands*))
    (note-command-run :c)
    (is (equal '(:c :b :a) *recent-commands*))))

(test command-usage-round-trips
  "What was run can be put back, in the same order, with the counts."
  (let ((before (command-usage)))
    (unwind-protect
         (progn
           (restore-command-usage '())
           (note-command-run :split-pane)
           (note-command-run :test-note)
           (note-command-run :split-pane)
           (let ((usage (command-usage)))
             (is (equal '((:split-pane 2) (:test-note 1)) usage))
             (restore-command-usage '())
             (is (null (command-usage)))
             (restore-command-usage usage)
             (is (equal usage (command-usage)))
             (is (= 2 (command-count :split-pane)))))
      (restore-command-usage before))))

(test restoring-command-usage-drops-what-does-not-fit
  "A bad list, a command that is gone, or a repeat does no harm."
  (let ((before (command-usage)))
    (unwind-protect
         (progn
           (restore-command-usage
            '((:test-no-such-command 5) (:split-pane 0) "x" (:split-pane)
              (:test-note 3) (:test-note 9)))
           (is (equal '((:test-note 3)) (command-usage)))
           (is (zerop (command-count :split-pane))))
      (restore-command-usage before))))

(test define-key-binds-keys-and-commands
  "A list of keys and bindings binds each, and a group binds its keys
after the prefix."
  (clear-test-keys)
  (define-key :test-keys "a" :test-note "b" :test-pass
    "C-c" ("m" :test-note "d" :test-pass))
  (is (eq :test-note (lookup-key :test-keys (parse-keys "a"))))
  (is (eq :test-pass (lookup-key :test-keys (parse-keys "b"))))
  (is (eq :test-note (lookup-key :test-keys (parse-keys "C-c m"))))
  (is (eq :test-pass (lookup-key :test-keys (parse-keys "C-c d"))))
  (clear-test-keys))

(test define-key-binds-functions-and-takes-keys-away
  "A function is a binding, and NIL takes the binding away."
  (clear-test-keys)
  (define-key :test-keys "l" (lambda (context) (push context *seen*)))
  (is (functionp (lookup-key :test-keys (parse-keys "l"))))
  (define-key :test-keys "l" nil)
  (is (null (lookup-key :test-keys (parse-keys "l"))))
  (clear-test-keys))

(test define-key-refuses-what-is-not-a-command
  "A mistyped name of a command is found when it is bound."
  (clear-test-keys)
  (signals keymap-error (define-key :test-keys "z" :test-no-such-command))
  (signals error (macroexpand-1 '(define-key :test-keys "a")))
  (signals error (macroexpand-1 '(define-key :test-keys :a :test-note)))
  (clear-test-keys))

(test define-key-global-goes-where-the-command-is-for
  "Keys with no keymap go in the keymap of the context of the command,
and a command that no keymap of everywhere has the context for is
refused."
  (unwind-protect
       (progn
         (define-key "s-j" :split-pane "s-k" :toggle-view-mode)
         (is (eq :split-pane (lookup-key :frame (parse-keys "s-j"))))
         (is (eq :toggle-view-mode
                 (lookup-key :pane (parse-keys "s-k"))))
         (signals keymap-error (define-key "s-m" (lambda (c) c)))
         (signals keymap-error (define-key "s-m" :test-note)))
    (define-key :global "s-j" nil "s-k" nil))
  (is (null (lookup-key :frame (parse-keys "s-j"))))
  (is (null (lookup-key :pane (parse-keys "s-k")))))

(define-keymap :test-parent "Keys that a test keymap inherits.")
(define-keymap :test-child "A keymap with a parent." :test-parent)

(test keymap-falls-back-to-its-parent
  "A key the keymap binds none of is looked up in its parent, and what
the keymap binds itself wins."
  (bind-key :test-parent "C-j" :test-note)
  (bind-key :test-parent "C-k" :test-note)
  (bind-key :test-child "C-k" :test-other)
  (is (eq :test-note (lookup-key :test-child (parse-keys "C-j"))))
  (is (eq :test-other (lookup-key :test-child (parse-keys "C-k"))))
  (is (eq :test-note (lookup-key :test-parent (parse-keys "C-k")))))

(test keymap-bindings-list-the-keys-of-the-parents
  "The bindings of a keymap are its own, and those of its parents that it
does not bind itself."
  (bind-key :test-parent "C-j" :test-note)
  (bind-key :test-child "C-j" :test-other)
  (bind-key :test-parent "C-l" :test-note)
  (is (equal '(("C-j" . :test-other) ("C-l" . :test-note))
             (remove-if-not (lambda (binding)
                              (member (car binding) '("C-j" "C-l")
                                      :test #'string=))
                            (keymap-bindings :test-child)))))

(test keymap-can-not-be-its-own-parent
  "A keymap that is made its own parent is refused."
  (signals keymap-error (define-keymap :test-child "" :test-child)))
