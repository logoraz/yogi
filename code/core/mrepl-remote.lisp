(defpackage :yogi/core/mrepl-remote
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:agent :yogi-agent))
  (:import-from :yogi/core/mrepl
                #:backend
                #:backend-choose-restart
                #:backend-complete
                #:backend-eval
                #:backend-interrupt
                #:mrepl-debugs
                #:mrepl-finish
                #:mrepl-lock
                #:mrepl-notify
                #:mrepl-package)
  (:export #:remote-backend
           #:remote-backend-name
           #:remote-backend-implementation
           #:remote-backend-process
           #:remote-backend-open-p
           #:connect-backend
           #:spawn-agent
           #:kill-agent
           #:spawn-backend
           #:close-backend
           #:agent-file
           #:*agent-program*
           #:*start-timeout*)
  (:documentation "A backend of the MREPL that evaluates in another Lisp.

The other Lisp runs the agent, which is the file code/agent/agent.lisp:
one that yogi starts, with SPAWN-BACKEND, or one that you started and
loaded the agent in, which CONNECT-BACKEND is told the port of. What the
agent says is told to the REPL as the events of yogi/core/mrepl."))

(in-package :yogi/core/mrepl-remote)

;;; Code:

(defparameter *agent-program* "sbcl"
  "The program that SPAWN-BACKEND starts, a Lisp that has SBCL's
command line.")

(defparameter *start-timeout* 30
  "How many seconds SPAWN-BACKEND waits for the agent to say it listens.")

(defclass remote-backend (backend)
  ((name :initarg :name :initform "SBCL" :accessor remote-backend-name
         :documentation "What the REPL is called in a list.")
   (implementation :initarg :implementation :initform nil
                   :reader remote-backend-implementation
                   :documentation "What the agent says its Lisp is, as
\"SBCL\", or NIL when it did not say.")
   (stream :initarg :stream :reader backend-stream)
   (socket :initarg :socket :reader backend-socket)
   (process :initarg :process :initform nil :reader remote-backend-process
            :documentation "The process that yogi started, or NIL for one
that was connected to.")
   (write-lock :initform (bt2:make-lock :name "remote write")
               :reader backend-write-lock)
   (reader :initform nil :accessor backend-reader)
   (mrepl :initform nil :accessor backend-mrepl
          :documentation "The REPL that is told what the agent does.")
   (open :initform t :accessor remote-backend-open-p)
   (lock :initform (bt2:make-lock :name "remote") :reader backend-lock)
   (wake :initform (bt2:make-condition-variable :name "remote")
         :reader backend-wake)
   (answers :initform '() :accessor backend-answers
            :documentation "The completions that came, as pairs of an id
and the names.")
   (next-id :initform 0 :accessor backend-next-id))
  (:documentation "A Lisp elsewhere, that evaluates for a REPL."))

(defmethod print-object ((backend remote-backend) stream)
  (print-unreadable-object (backend stream :type t)
    (format stream "~A~:[ closed~;~]" (remote-backend-name backend)
            (remote-backend-open-p backend))))


;;; Sending

(defun send (backend message)
  "Send MESSAGE to the agent of BACKEND."
  (bt2:with-lock-held ((backend-write-lock backend))
    (agent:write-message (backend-stream backend) message)))

(defun next-id (backend)
  "Return a number that has not been used for a request of BACKEND."
  (bt2:with-lock-held ((backend-lock backend))
    (incf (backend-next-id backend))))

(defmethod backend-eval ((backend remote-backend) mrepl string)
  (setf (backend-mrepl backend) mrepl)
  (handler-case (send backend (list :eval (next-id backend) string))
    (error (condition)
      (mrepl-notify mrepl :error (format nil "Cannot send: ~A" condition))
      (mrepl-finish mrepl))))

(defmethod backend-interrupt ((backend remote-backend) mrepl)
  (declare (ignore mrepl))
  (ignore-errors (send backend (list :interrupt))))

(defmethod backend-choose-restart ((backend remote-backend) mrepl number)
  (when (and (integerp number) (mrepl-debugs mrepl))
    (handler-case (progn (send backend (list :choose number)) t)
      (error () nil))))

(defmethod backend-complete ((backend remote-backend) mrepl prefix)
  (setf (backend-mrepl backend) mrepl)
  (let ((id (next-id backend))
        (deadline (+ (get-internal-real-time)
                     (* 3 internal-time-units-per-second))))
    (handler-case (send backend (list :complete id prefix))
      (error () (return-from backend-complete '())))
    (bt2:with-lock-held ((backend-lock backend))
      (loop
        (let ((answer (assoc id (backend-answers backend))))
          (when answer
            (setf (backend-answers backend)
                  (remove answer (backend-answers backend)))
            (return (cdr answer)))
          (let ((left (/ (- deadline (get-internal-real-time))
                         internal-time-units-per-second)))
            (when (or (<= left 0) (not (remote-backend-open-p backend)))
              (return '()))
            (bt2:condition-wait (backend-wake backend)
                                (backend-lock backend)
                                :timeout left)))))))


;;; Receiving

(defun handle-event (backend event)
  "Tell the REPL of BACKEND EVENT, a kind and what goes with it, as the
agent said it, and keep what the REPL knows of the debugger."
  (let ((mrepl (backend-mrepl backend)))
    (when mrepl
      (destructuring-bind (kind &rest arguments) event
        (case kind
          (:done (mrepl-finish mrepl))
          (:debug
           (bt2:with-lock-held ((mrepl-lock mrepl))
             (push :remote (mrepl-debugs mrepl)))
           (apply #'mrepl-notify mrepl event))
          (:debug-return
           (bt2:with-lock-held ((mrepl-lock mrepl))
             (pop (mrepl-debugs mrepl)))
           (apply #'mrepl-notify mrepl event))
          (t (apply #'mrepl-notify mrepl kind arguments)))))))

(defun handle-message (backend message)
  "Do what the agent says in MESSAGE."
  (when (consp message)
    (case (first message)
      (:event (handle-event backend (rest message)))
      (:package
       (let ((mrepl (backend-mrepl backend)))
         (when (and mrepl (stringp (second message)))
           (setf (mrepl-package mrepl) (second message)))))
      (:completions
       (bt2:with-lock-held ((backend-lock backend))
         (push (cons (second message) (third message))
               (backend-answers backend))
         (bt2:condition-broadcast (backend-wake backend)))))))

(defun lost (backend reason)
  "BACKEND has gone: say so to its REPL, which an evaluation that was
going on is ended for, and wake whoever waits for a completion."
  (let ((mrepl (backend-mrepl backend)))
    (when (remote-backend-open-p backend)
      (setf (remote-backend-open-p backend) nil)
      (bt2:with-lock-held ((backend-lock backend))
        (bt2:condition-broadcast (backend-wake backend)))
      (when mrepl
        (mrepl-notify mrepl :error reason)
        (mrepl-finish mrepl)))))

(defun read-loop (backend)
  "Read what the agent says until it ends, and handle it."
  (let ((reason "The connection was closed."))
    (handler-case
        (loop
          (let ((message (agent:read-message (backend-stream backend))))
            (when (eq message :eof)
              (return))
            (handle-message backend message)))
      (error (condition)
        (setf reason (format nil "The connection failed: ~A" condition))))
    (lost backend reason)))


;;; Connecting

(defun connect-backend (host port token &key (name "SBCL") process)
  "Connect to the agent that listens on HOST and PORT, and give it TOKEN.
Return a backend, called NAME, which PROCESS, one that yogi started, is
kept with. Signal an error when the agent does not take the token."
  (multiple-value-bind (stream socket) (agent:connect-stream host port)
    (handler-case
        (progn
          (agent:write-message stream (list :hello token))
          (let ((ready (agent:read-message stream)))
            (unless (and (consp ready) (eq (first ready) :ready))
              (error "The agent did not take the token."))
            (let ((backend (make-instance
                            'remote-backend
                            :name name :stream stream
                            :socket socket :process process
                            :implementation (let ((kind (fourth ready)))
                                              (and (stringp kind) kind)))))
              (setf (backend-reader backend)
                    (bt2:make-thread (lambda () (read-loop backend))
                                     :name "mrepl remote"))
              backend)))
      (error (condition)
        (ignore-errors (close stream))
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error condition)))))

(defun agent-file ()
  "Return the name of the file of the agent, that a Lisp is started with."
  (namestring
   (merge-pathnames
    "code/agent/agent.lisp"
    (asdf:system-source-directory (asdf:find-system "yogi")))))

(defun read-agent-line (process deadline)
  "Read lines that PROCESS writes until the one that says where the agent
listens, and return the words of it. Signal an error with what was
written when the process ends or DEADLINE, in internal real time, comes."
  (let ((stream (sb-ext:process-output process))
        (seen '()))
    (loop
      (cond
        ((listen stream)
         (let ((line (read-line stream nil nil)))
           (cond ((null line)
                  (error "The Lisp ended: ~{~A~^ ~}" (reverse seen)))
                 ((eql 0 (search "YOGI-AGENT " line))
                  (return (rest (split-words line))))
                 (t (push line seen)))))
        ((not (sb-ext:process-alive-p process))
         (error "The Lisp ended: ~{~A~^ ~}" (reverse seen)))
        ((> (get-internal-real-time) deadline)
         (error "The Lisp did not start the agent: ~{~A~^ ~}"
                (reverse seen)))
        (t (sleep 0.02))))))

(defun split-words (line)
  "Return the words of LINE, which are apart by spaces."
  (loop :with start := 0
        :for end := (position #\Space line :start start)
        :for word := (subseq line start end)
        :when (plusp (length word)) :collect word
        :while end
        :do (setf start (1+ end))))

(defun drain (process)
  "Read and drop what PROCESS writes from now on, so that it is never
held up by a pipe that nobody empties."
  (bt2:make-thread
   (lambda ()
     (ignore-errors
      (let ((stream (sb-ext:process-output process)))
        (loop :while (read-line stream nil nil)))))
   :name "mrepl remote output"))

(defun spawn-agent (&key (program *agent-program*) directory)
  "Start a Lisp, PROGRAM, in DIRECTORY, that loads the agent and serves
it. Return the port it listens on, the token it wants and the process.
The Lisp loads its own init files, as it does when you start it. Any
number of sessions can be connected to it, with CONNECT-BACKEND."
  (let* ((token (agent:random-token))
         (process
           (sb-ext:run-program
            program
            (list "--noinform"
                  "--load" (agent-file)
                  "--eval" "(yogi-agent:serve)")
            :search t :wait nil :input nil :output :stream
            :error :output
            :directory directory
            :environment (cons (format nil "YOGI_AGENT_TOKEN=~A" token)
                               (sb-ext:posix-environ)))))
    (handler-case
        (let* ((deadline (+ (get-internal-real-time)
                            (* *start-timeout*
                               internal-time-units-per-second)))
               (words (read-agent-line process deadline)))
          (drain process)
          (values (parse-integer (first words)) token process))
      (error (condition)
        (kill-agent process)
        (error condition)))))

(defun kill-agent (process)
  "End PROCESS, a Lisp that SPAWN-AGENT started."
  (when process
    (ignore-errors (sb-ext:process-kill process 15))
    (loop :repeat 50
          :while (sb-ext:process-alive-p process)
          :do (sleep 0.02))
    (when (sb-ext:process-alive-p process)
      (ignore-errors (sb-ext:process-kill process 9)))
    (ignore-errors (sb-ext:process-wait process))))

(defun spawn-backend (&key (program *agent-program*) directory
                           (name "SBCL"))
  "Start a Lisp, PROGRAM, in DIRECTORY, that loads the agent and serves
it, and return a backend that is connected to it, called NAME. Closing
the backend ends the Lisp."
  (multiple-value-bind (port token process)
      (spawn-agent :program program :directory directory)
    (handler-case
        (connect-backend "127.0.0.1" port token :name name
                                                :process process)
      (error (condition)
        (kill-agent process)
        (error condition)))))

(defun close-backend (backend)
  "End the session of BACKEND, and the Lisp that yogi started for it. The
thread that reads from the agent is ended first: a socket that is closed
under a thread that waits on it leaves that thread behind, and it can
spin."
  (when (remote-backend-open-p backend)
    (ignore-errors (send backend (list :quit))))
  (setf (remote-backend-open-p backend) nil)
  (ignore-errors (sb-bsd-sockets:socket-shutdown (backend-socket backend)
                                                 :direction :io))
  (let ((reader (backend-reader backend)))
    (when (and reader (not (eq reader (bt2:current-thread))))
      (loop :repeat 5
            :while (bt2:thread-alive-p reader)
            :do (sleep 0.02))
      (when (bt2:thread-alive-p reader)
        (ignore-errors (bt2:destroy-thread reader)))))
  (ignore-errors (close (backend-stream backend)))
  (ignore-errors (sb-bsd-sockets:socket-close (backend-socket backend)))
  (kill-agent (remote-backend-process backend))
  nil)
