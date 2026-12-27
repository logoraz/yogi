(defpackage :yogi-tests/core/mrepl-remote
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:agent :yogi-agent))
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
  (:import-from :yogi/core/mrepl
                #:make-mrepl
                #:mrepl-busy-p
                #:mrepl-choose-restart
                #:mrepl-complete
                #:mrepl-eval
                #:mrepl-interrupt
                #:mrepl-level
                #:mrepl-package
                #:mrepl-prompt
                #:mrepl-wait)
  (:import-from :yogi/core/mrepl-remote
                #:close-backend
                #:connect-backend
                #:kill-agent
                #:remote-backend-open-p
                #:remote-backend-process
                #:spawn-agent
                #:spawn-backend)
  (:documentation "Tests for YOGI/CORE/MREPL-REMOTE and the agent."))

(in-package :yogi-tests/core/mrepl-remote)

;;; Code:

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
  (loop :repeat 1000
        :do (let ((found (first (events-of kind
                                           (funcall events-function)))))
              (when found
                (return found)))
            (sleep 0.01)))

(defmacro with-agent ((mrepl events) &body body)
  "Run BODY with MREPL a REPL of a backend that is connected to an agent
in this image, and EVENTS a function that returns what it was told."
  (let ((agent (gensym "AGENT"))
        (backend (gensym "BACKEND"))
        (listener (gensym "LISTENER")))
    `(let* ((,agent (agent:serve :background t :token "locutus"
                                 :announce nil))
            (,backend (connect-backend "127.0.0.1" (agent:agent-port ,agent)
                                       "locutus")))
       (unwind-protect
            (multiple-value-bind (,listener ,events) (recorder)
              (declare (ignorable ,events))
              (let ((,mrepl (make-mrepl :backend ,backend
                                        :package "COMMON-LISP-USER"
                                        :listener ,listener)))
                ,@body))
         (close-backend ,backend)
         (agent:stop-agent ,agent)))))

(defun evaluate (mrepl text)
  "Send TEXT to MREPL, and wait until it has been evaluated."
  (mrepl-eval mrepl text)
  (mrepl-wait mrepl))

(test a-message-goes-over-the-wire-and-comes-back
  "Strings with quotes, line ends and other scripts, numbers, keywords,
NIL, T and nested lists are what is read as they were written."
  (with-temp-tree (root '())
    (let ((file (tree-path root "wire"))
          (message (list :event :output
                         (format nil "a \"quoted\" \\ line~%and \u03bb")
                         -42 nil t '(1 (2 ()) "x"))))
      (with-open-file (out file :direction :output
                                :element-type '(unsigned-byte 8))
        (agent:write-message out message)
        (agent:write-message out '(:quit)))
      (with-open-file (in file :element-type '(unsigned-byte 8))
        (is (equal message (agent:read-message in)))
        (is (equal '(:quit) (agent:read-message in)))
        (is (eq :eof (agent:read-message in)))))))

(test bad-messages-are-refused
  "Text that is not a message, and one that ends too soon, are errors."
  (with-temp-tree (root '())
    (flet ((try (octets)
             (let ((file (tree-path root "bad")))
               (with-open-file (out file :direction :output
                                         :if-exists :supersede
                                         :element-type '(unsigned-byte 8))
                 (write-sequence (map 'vector #'char-code octets) out))
               (with-open-file (in file :element-type '(unsigned-byte 8))
                 (agent:read-message in)))))
      (signals agent:wire-error (try "zzzzzzzz"))
      (signals agent:wire-error (try "00000003(a "))
      (signals agent:wire-error (try "00000003foo"))
      (signals agent:wire-error (try "00000009(:a)(:b)"))
      (signals agent:wire-error (try "00000008(:a)(:b)")))))

(test a-form-gives-its-value-over-the-socket
  "The value and what the form writes come back as events, the prompt
is the package of the other Lisp, and the evaluation ends."
  (with-agent (mrepl events)
    (evaluate mrepl "(+ 1 2) (princ \"hi\") (values)")
    (let ((got (funcall events)))
      (is (equal '(:value "3") (first got)))
      (is (equal '(:value "\"hi\"") (second got)))
      (is (member '(:output "hi") got :test #'equal))
      (is (member '(:no-value) got :test #'equal))
      (is (eq :done (first (first (last got))))))
    (is (not (mrepl-busy-p mrepl)))
    (is (string= "CL-USER> " (mrepl-prompt mrepl)))))

(test the-package-follows-the-forms
  "A form that changes the package changes the prompt."
  (with-agent (mrepl events)
    (evaluate mrepl "(defpackage :locutus-world (:use :cl))")
    (evaluate mrepl "(in-package :locutus-world)")
    (is (string= "LOCUTUS-WORLD> " (mrepl-prompt mrepl)))
    (evaluate mrepl "(package-name *package*)")
    (is (member '(:value "\"LOCUTUS-WORLD\"") (funcall events)
                :test #'equal))))

(test an-error-goes-to-the-debugger-and-a-restart-leaves-it
  "An error stops the evaluation and says what can be done; choosing the
restart that gives up ends it."
  (with-agent (mrepl events)
    (mrepl-eval mrepl "(car 5)")
    (let ((debug (wait-for :debug events)))
      (is (eq :debug (first debug)))
      (is (= 1 (second debug)))
      (is (search "is not of type" (third debug)))
      (is (consp (fourth debug)))
      (is (consp (fifth debug))))
    (is (= 1 (mrepl-level mrepl)))
    (is (mrepl-busy-p mrepl))
    (is (mrepl-choose-restart mrepl 0))
    (is (mrepl-wait mrepl))
    (is (= 0 (mrepl-level mrepl)))
    (is (wait-for :aborted events))
    (is (wait-for :debug-return events))))

(test a-restart-that-is-not-there-is-said
  "A number that is no restart does not leave the debugger."
  (with-agent (mrepl events)
    (mrepl-eval mrepl "(error \"boom\")")
    (wait-for :debug events)
    (mrepl-choose-restart mrepl 99)
    (is (wait-for :error events))
    (is (= 1 (mrepl-level mrepl)))
    (mrepl-choose-restart mrepl 0)
    (is (mrepl-wait mrepl))))

(test an-evaluation-can-be-interrupted
  "A form that never ends is stopped into the debugger."
  (with-agent (mrepl events)
    (mrepl-eval mrepl "(loop)")
    (sleep 0.2)
    (is (mrepl-interrupt mrepl))
    (let ((debug (wait-for :debug events)))
      (is (search "Interrupted" (third debug))))
    (mrepl-choose-restart mrepl 0)
    (is (mrepl-wait mrepl))))

(test names-are-completed-by-the-other-lisp
  "The names that a prefix may be made into come from the other Lisp."
  (with-agent (mrepl events)
    (multiple-value-bind (names prefix) (mrepl-complete mrepl "make-str")
      (is (member "make-string" names :test #'string=))
      (is (string= "make-string" prefix)))
    (is (null (mrepl-complete mrepl "no-such-thing-")))))

(test the-token-has-to-be-right
  "An agent does not take a client that has the wrong token."
  (let ((agent (agent:serve :background t :token "locutus"
                            :announce nil)))
    (unwind-protect
         (signals error
           (connect-backend "127.0.0.1" (agent:agent-port agent) "wrong"))
      (agent:stop-agent agent))))

(test a-lisp-that-yogi-starts-evaluates
  "A Lisp that is started loads the agent, tells its port, evaluates
forms, and is gone when the backend is closed."
  (let* ((backend (spawn-backend))
         (process (remote-backend-process backend)))
    (unwind-protect
         (multiple-value-bind (listener events) (recorder)
           (let ((mrepl (make-mrepl :backend backend
                                    :package "COMMON-LISP-USER"
                                    :listener listener)))
             (evaluate mrepl "(+ 40 2)")
             (is (equal '(:value "42") (first (funcall events))))
             (evaluate mrepl "(sb-unix:unix-getpid)")
             (is (not (equal (format nil "~D" (sb-posix:getpid))
                             (second (first (events-of
                                             :value (funcall events))))))
                 "it is a Lisp of its own")))
      (close-backend backend))
    (is (not (sb-ext:process-alive-p process)))))

(test a-lisp-that-goes-away-ends-the-evaluation
  "When the other Lisp ends in the middle of a form, the REPL is told
and is idle."
  (let ((backend (spawn-backend)))
    (unwind-protect
         (multiple-value-bind (listener events) (recorder)
           (let ((mrepl (make-mrepl :backend backend
                                    :package "COMMON-LISP-USER"
                                    :listener listener)))
             (mrepl-eval mrepl "(sb-ext:exit :abort t)")
             (is (mrepl-wait mrepl))
             (is (wait-for :error events))
             (is (not (remote-backend-open-p backend)))))
      (close-backend backend))))

(test sessions-share-the-lisp-that-was-started
  "Two sessions connected to a Lisp that was started are in the same Lisp,
and it is gone when it is killed."
  (multiple-value-bind (port token process) (spawn-agent)
    (let ((one (connect-backend "127.0.0.1" port token))
          (two (connect-backend "127.0.0.1" port token)))
      (unwind-protect
           (flet ((pid (backend)
                    (multiple-value-bind (listener events) (recorder)
                      (let ((mrepl (make-mrepl :backend backend
                                               :package "COMMON-LISP-USER"
                                               :listener listener)))
                        (evaluate mrepl "(sb-unix:unix-getpid)")
                        (second (first (events-of
                                        :value (funcall events))))))))
             (is (string= (pid one) (pid two))))
        (close-backend one)
        (close-backend two)
        (kill-agent process)))
    (is (not (sb-ext:process-alive-p process)))))

(test closing-a-backend-ends-the-thread-that-reads-from-it
  "The thread that reads from the agent is gone when its backend is
closed, though the agent is still there."
  (let* ((agent (agent:serve :background t :token "locutus"
                             :announce nil))
         (backend (connect-backend "127.0.0.1" (agent:agent-port agent)
                                   "locutus"))
         (reader (yogi/core/mrepl-remote::backend-reader backend)))
    (unwind-protect
         (progn
           (close-backend backend)
           (is (not (bt2:thread-alive-p reader))))
      (agent:stop-agent agent))))
