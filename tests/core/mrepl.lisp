(defpackage :yogi-tests/core/mrepl
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/lisp
                #:input-complete-p)
  (:import-from :yogi/core/mrepl
                #:*gui-runner*
                #:completion-start
                #:gui
                #:gui-error
                #:gui-error-text
                #:history-add
                #:history-step
                #:implementation-label
                #:make-gui-runner
                #:make-mrepl
                #:mrepl-choose-restart
                #:mrepl-complete
                #:mrepl-eval
                #:mrepl-history
                #:mrepl-interrupt
                #:mrepl-level
                #:mrepl-package
                #:mrepl-prompt
                #:mrepl-wait)
  (:documentation "Tests for YOGI/CORE/MREPL."))

(in-package :yogi-tests/core/mrepl)

;;; Code:

(defpackage :yogi-tests/core/mrepl-world
  (:use :cl)
  (:documentation "A package for the forms that the tests evaluate."))

(defun yogi-tests/core/mrepl-world::fail ()
  "Signal an error, from a function that the backtrace shows."
  (error "boom"))

(in-suite core-suite)

(defun recorder ()
  "Return a function of an event that keeps the events, and a function
with no arguments that returns those kept so far, the first first."
  (let ((events '())
        (lock (bt2:make-lock)))
    (values (lambda (event)
              (bt2:with-lock-held (lock) (push event events)))
            (lambda ()
              (bt2:with-lock-held (lock) (reverse events))))))

(defun events-of (kind events)
  "Return the events of EVENTS of the kind KIND."
  (remove kind events :key #'first :test-not #'eq))

(defun wait-for (kind events-function)
  "Wait until an event of KIND has been told, and return it, or NIL."
  (loop :repeat 500
        :do (let ((found (first (events-of kind
                                           (funcall events-function)))))
              (when found
                (return found)))
            (sleep 0.01)))

(defun evaluate (text &optional (package :yogi-tests/core/mrepl-world))
  "Evaluate TEXT in a new REPL that reads in PACKAGE, wait for it, and
return the events, the first first, and the REPL."
  (multiple-value-bind (listener events) (recorder)
    (let ((mrepl (make-mrepl :package (find-package package)
                             :listener listener)))
      (mrepl-eval mrepl text)
      (mrepl-wait mrepl)
      (values (funcall events) mrepl))))

(test a-form-gives-its-value
  "A form is evaluated, and its value told as it is printed, before the
evaluation is said to be over, with the prompt that comes next."
  (let ((events (evaluate "(+ 1 2)")))
    (is (equal '(:value "3") (first events)))
    (is (equal '(:done "YOGI-TESTS/CORE/MREPL-WORLD> ")
               (first (last events))))))

(test forms-are-in-order
  "Forms are evaluated one after the other, each with its values, and
what they write comes as output, a line at a time."
  (let ((events (evaluate "(princ \"hi\") (terpri) (values 1 :two)")))
    (is (equal '((:value "\"hi\"") (:output "hi
") (:value "NIL") (:value "1") (:value ":TWO"))
               (butlast events)))))

(test no-value
  "A form that gives no value says so."
  (is (equal '(:no-value) (first (evaluate "(values)")))))

(test the-text-cannot-be-read
  "A form that cannot be read is told, and nothing after it is
evaluated."
  (let ((events (evaluate "(+ 1 2) (+ 3")))
    (is (equal '(:value "3") (first events)))
    (is (eq :error (first (second events))))
    (is (null (events-of :debug events)))))

(test in-package-is-kept
  "A form that changes the package changes what the next is read in, and
the prompt."
  (multiple-value-bind (events mrepl)
      (evaluate "(in-package :cl-user)")
    (declare (ignore events))
    (is (eq (find-package :cl-user) (mrepl-package mrepl)))
    (is (string= "CL-USER> " (mrepl-prompt mrepl)))))

(test an-error-stops-in-the-debugger
  "An error is told with what can be done and where it was, and waits;
the first restart gives up the evaluation."
  (multiple-value-bind (listener events) (recorder)
    (let ((mrepl (make-mrepl :package (find-package
                                       :yogi-tests/core/mrepl-world)
                             :listener listener)))
      (is (mrepl-eval mrepl "(yogi-tests/core/mrepl-world::fail)"))
      (let ((debug (wait-for :debug events)))
        (is (not (null debug)))
        (destructuring-bind (level text restarts frames) (rest debug)
          (is (= 1 level))
          (is (string= "boom" text))
          (is (search "ABORT" (first restarts)))
          (is (search "FAIL" (first frames)))
          (is (eql 0 (search "0: " (first frames)))))
        (is (= 1 (mrepl-level mrepl)))
        (is (string= "DEBUG 1> " (mrepl-prompt mrepl)))
        (is (null (mrepl-eval mrepl "1")))
        (is (null (mrepl-choose-restart mrepl 99)))
        (is (mrepl-choose-restart mrepl 0))
        (is (mrepl-wait mrepl))
        (let ((all (funcall events)))
          (is (equal '(:debug-return 1) (first (events-of :debug-return all))))
          (is (equal '(:aborted) (first (events-of :aborted all)))))
        (is (zerop (mrepl-level mrepl)))))))

(test a-restart-goes-on
  "A restart that goes on from the error lets the form give its value."
  (multiple-value-bind (listener events) (recorder)
    (let ((mrepl (make-mrepl :listener listener)))
      (mrepl-eval mrepl "(progn (cerror \"Go on\" \"oops\") 42)")
      (let ((debug (wait-for :debug events)))
        (is (search "CONTINUE" (first (fourth debug)))))
      (is (mrepl-choose-restart mrepl 0))
      (is (mrepl-wait mrepl))
      (is (equal '(:value "42")
                 (first (events-of :value (funcall events))))))))

(test an-evaluation-is-interrupted
  "What runs for long is stopped into the debugger, and given up."
  (multiple-value-bind (listener events) (recorder)
    (let ((mrepl (make-mrepl :listener listener)))
      (mrepl-eval mrepl "(loop (sleep 0.01))")
      (sleep 0.1)
      (is (mrepl-interrupt mrepl))
      (let ((debug (wait-for :debug events)))
        (is (search "Interrupted" (third debug))))
      (is (null (mrepl-interrupt mrepl)))
      (is (mrepl-choose-restart mrepl 0))
      (is (mrepl-wait mrepl)))))

(test nothing-to-interrupt
  "A REPL that is idle has nothing to interrupt."
  (is (null (mrepl-interrupt (make-mrepl)))))

(test completion
  "Names are completed in the package of the REPL, with what they all begin
with."
  (let ((mrepl (make-mrepl :package (find-package :cl-user))))
    (multiple-value-bind (names prefix) (mrepl-complete mrepl "string-upca")
      (is (equal '("string-upcase") names))
      (is (string= "string-upcase" prefix)))
    (is (member "defun" (mrepl-complete mrepl "defu") :test #'string=))
    (is (member "cl:string-upcase"
                (mrepl-complete mrepl "cl:string-upca") :test #'string=))
    (is (member ":test" (mrepl-complete mrepl ":tes") :test #'string=))))

(test where-the-symbol-begins
  "The symbol before the cursor begins after the last character that ends
one."
  (is (= 10 (completion-start "(foo (bar baz" 13)))
  (is (= 1 (completion-start "'sym" 4)))
  (is (= 2 (completion-start "#'fn" 4)))
  (is (= 0 (completion-start "abc" 3)))
  (is (= 3 (completion-start "(f x" 4))))

(test input-is-complete
  "Input is complete when no list or string is open."
  (is (input-complete-p "(+ 1 2)"))
  (is (input-complete-p "foo"))
  (is (input-complete-p "(a) (b)"))
  (is (not (input-complete-p "(+ 1")))
  (is (not (input-complete-p "(princ \"abc")))
  (is (input-complete-p "(princ \"a(bc\")")))

(test history-is-kept
  "Lines are kept, the last first, and a blank line or a repeat is not."
  (let ((mrepl (make-mrepl)))
    (history-add mrepl "(a)")
    (history-add mrepl "   ")
    (history-add mrepl "(b)")
    (history-add mrepl "(b)")
    (is (equal '("(b)" "(a)") (mrepl-history mrepl)))))

(test history-is-stepped-through
  "Going back and forth gives the lines that begin with what was typed,
and the typed text again at the end."
  (let ((mrepl (make-mrepl)))
    (dolist (line '("(foo 1)" "(bar 2)" "(foo 3)"))
      (history-add mrepl line))
    (is (string= "(foo 3)" (history-step mrepl :previous "(f")))
    (is (string= "(foo 1)" (history-step mrepl :previous "(foo 3)")))
    (is (null (history-step mrepl :previous "(foo 1)")))
    (is (string= "(foo 3)" (history-step mrepl :next "(foo 1)")))
    (is (string= "(f" (history-step mrepl :next "(foo 3)")))
    (is (null (history-step mrepl :next "(f")))
    (is (string= "(foo 3)" (history-step mrepl :previous "")))
    (is (string= "(bar 2)" (history-step mrepl :previous "(foo 3)")))))

(test history-has-a-limit
  "The history keeps the last lines up to its limit."
  (let ((mrepl (make-mrepl))
        (yogi/core/mrepl:*history-limit* 3))
    (dotimes (i 5)
      (history-add mrepl (format nil "(~D)" i)))
    (is (equal '("(4)" "(3)" "(2)") (mrepl-history mrepl)))))

(test history-is-in-a-file
  "The history is written to its file, and a new REPL reads it."
  (with-temp-tree (root '())
    (let ((file (tree-path root "state/history.sexp")))
      (let ((first (make-mrepl :history-file file)))
        (history-add first "(a)")
        (history-add first "(b \"c\")"))
      (is (equal '("(b \"c\")" "(a)")
                 (mrepl-history (make-mrepl :history-file file)))))))

(test gui-runs-where-it-is-told
  "With no window the body of GUI runs where it is; with one it runs on its
thread, and what it gives comes back."
  (is (= 3 (gui (+ 1 2))))
  (let* ((caller (bt2:current-thread))
         (where nil)
         (*gui-runner* (make-gui-runner
                        (lambda (function) (bt2:make-thread function))
                        nil)))
    (is (equal '(1 2)
               (multiple-value-list
                (gui (setf where (bt2:current-thread)) (values 1 2)))))
    (is (not (eq caller where)))))

(test gui-says-what-failed
  "An error in the body of GUI is signalled in the caller, with what it
was."
  (let ((*gui-runner* (make-gui-runner
                       (lambda (function) (bt2:make-thread function))
                       nil)))
    (handler-case (gui (error "bad thing"))
      (gui-error (condition)
        (is (search "bad thing" (gui-error-text condition)))))))

(test a-lisp-is-named-in-short
  "The Lisps that are known have their short names, and another is named
as it says, in capitals."
  (is (string= "SBCL" (implementation-label "SBCL")))
  (is (string= "CCL" (implementation-label "Clozure Common Lisp")))
  (is (string= "CLASP" (implementation-label "Clasp")))
  (is (string= "EGCL" (implementation-label "Evergreen Common Lisp")))
  (is (string= "ECL" (implementation-label "ECL"))))
