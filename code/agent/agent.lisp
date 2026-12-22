;;; The agent, the half of the MREPL that runs where it evaluates.
;;;
;; This file stands alone: it needs SBCL and nothing else, so that a Lisp
;; that yogi has started, or one that you started yourself, can load it
;; with no systems of yogi, and serve its REPL to yogi:
;;
;;   (load "agent.lisp")
;;   (yogi-agent:serve)
;;
;; It prints one line, YOGI-AGENT followed by the port, and listens on the
;; loopback address only. A client has to say the token first; the token
;; is the environment variable YOGI_AGENT_TOKEN, or it is made up and
;; printed after the port.
;;
;; Yogi loads this file too, for the wire that its client speaks.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-bsd-sockets))

(defpackage :yogi-agent
  (:use :cl)
  (:export #:*version*
           #:serve
           #:stop-agent
           #:agent-port
           #:agent-token
           #:agent-thread
           #:read-message
           #:write-message
           #:wire-error
           #:connect-stream
           #:complete-names
           #:random-token)
  (:documentation "The agent of the MREPL: the wire, and a server that
evaluates forms for a client and tells it what comes of them.

A message is a list of keywords, strings, integers, NIL, T and lists. On
the wire it is the number of octets of its text, 8 hexadecimal digits,
then the text in UTF-8.

From the client:

  (:hello TOKEN)              the first message
  (:eval ID TEXT)             evaluate the forms in TEXT
  (:choose NUMBER)            go on from the debugger by a restart
  (:interrupt)                stop what is being evaluated
  (:complete ID PREFIX)       ask for the names PREFIX may be made into
  (:quit)                     end the session

From the agent:

  (:ready VERSION PACKAGE IMPLEMENTATION)
  (:event KIND ARGUMENT...)   what the forms did: the events of
                              yogi/core/mrepl, apart from :done, which
                              is (:done)
  (:package NAME)             the package forms are read in
  (:completions ID NAMES)     the answer to :complete"))

(in-package :yogi-agent)

(defparameter *version* 1
  "The version of the protocol.")


;;; The wire

(define-condition wire-error (error)
  ((message :initarg :message :reader wire-error-message))
  (:report (lambda (condition stream)
             (format stream "Bad message: ~A"
                     (wire-error-message condition))))
  (:documentation "A message that cannot be read or written."))

(defun wire-fail (control &rest arguments)
  "Signal a WIRE-ERROR, with a message made from CONTROL and ARGUMENTS."
  (error 'wire-error :message (apply #'format nil control arguments)))

(defun write-datum (datum out)
  "Write DATUM, a keyword, string, integer, NIL, T or a list of them, to
the stream OUT, in the form that READ-DATUM reads."
  (cond ((null datum) (write-string "nil" out))
        ((eq datum t) (write-string "t" out))
        ((keywordp datum)
         (write-char #\: out)
         (write-string (string-downcase (symbol-name datum)) out))
        ((integerp datum) (format out "~D" datum))
        ((stringp datum)
         (write-char #\" out)
         (loop :for char :across datum
               :do (when (member char '(#\" #\\))
                     (write-char #\\ out))
                   (write-char char out))
         (write-char #\" out))
        ((listp datum)
         (write-char #\( out)
         (loop :for rest :on datum
               :for first := t :then nil
               :do (unless first
                     (write-char #\Space out))
                   (write-datum (car rest) out)
                   (unless (listp (cdr rest))
                     (wire-fail "a dotted list")))
         (write-char #\) out))
        (t (wire-fail "cannot write ~S" datum))))

(defun datum-text (datum)
  "Return DATUM as text."
  (with-output-to-string (out)
    (write-datum datum out)))

(defun delimiter-p (char)
  "True when CHAR, or the end of the text, ends a token."
  (or (null char)
      (member char '(#\Space #\Tab #\Newline #\Return #\( #\) #\"))))

(defun read-datum (text start)
  "Read one datum from TEXT at START. Return it and where it ended."
  (let ((length (length text))
        (index start))
    (flet ((peek () (and (< index length) (char text index)))
           (skip ()
             (loop :while (and (< index length)
                               (member (char text index)
                                       '(#\Space #\Tab #\Newline #\Return)))
                   :do (incf index))))
      (skip)
      (let ((char (peek)))
        (cond
          ((null char) (wire-fail "the text ends too soon"))
          ((char= char #\()
           (incf index)
           (let ((items '()))
             (loop
               (skip)
               (cond ((null (peek)) (wire-fail "a list is not closed"))
                     ((char= (peek) #\)) (incf index) (return))
                     (t (multiple-value-bind (item end)
                            (read-datum text index)
                          (push item items)
                          (setf index end)))))
             (values (nreverse items) index)))
          ((char= char #\)) (wire-fail "a stray parenthesis"))
          ((char= char #\")
           (incf index)
           (let ((out (make-string-output-stream)))
             (loop
               (let ((next (peek)))
                 (incf index)
                 (case next
                   ((nil) (wire-fail "a string is not closed"))
                   (#\" (return))
                   (#\\ (let ((escaped (peek)))
                          (unless escaped
                            (wire-fail "a string is not closed"))
                          (incf index)
                          (write-char escaped out)))
                   (t (write-char next out)))))
             (values (get-output-stream-string out) index)))
          (t
           (let ((end (or (position-if #'delimiter-p text :start index)
                          length)))
             (let ((token (subseq text index end)))
               (values
                (cond ((string= token "nil") nil)
                      ((string= token "t") t)
                      ((and (> (length token) 1) (char= (char token 0) #\:))
                       (intern (string-upcase (subseq token 1)) :keyword))
                      ((and (every (lambda (c)
                                     (or (digit-char-p c) (char= c #\-)))
                                   token)
                            (some #'digit-char-p token))
                       (parse-integer token))
                      (t (wire-fail "cannot read ~S" token)))
                end)))))))))

(defun read-octets (stream count)
  "Read COUNT octets from STREAM. Return :EOF if it ends before the
first, and signal a WIRE-ERROR if it ends after."
  (let* ((buffer (make-array count :element-type '(unsigned-byte 8)))
         (got (read-sequence buffer stream)))
    (cond ((= got count) buffer)
          ((zerop got) :eof)
          (t (wire-fail "the stream ended in a message")))))

(defun read-message (stream)
  "Read one message from the binary STREAM, or return :EOF when it has
ended."
  (let ((header (read-octets stream 8)))
    (if (eq header :eof)
        :eof
        (let* ((text (map 'string #'code-char header))
               (size (and (every (lambda (c) (digit-char-p c 16)) text)
                          (parse-integer text :radix 16)))
               (body (and size (read-octets stream size))))
          (cond ((null size) (wire-fail "a bad header ~S" text))
                ((eq body :eof) (wire-fail "the stream ended in a message"))
                (t (let ((string (sb-ext:octets-to-string
                                  body :external-format :utf-8)))
                     (multiple-value-bind (datum end) (read-datum string 0)
                       (unless (every (lambda (c)
                                        (member c '(#\Space #\Newline)))
                                      (subseq string end))
                         (wire-fail "text after the message"))
                       datum))))))))

(defun write-message (stream message)
  "Write MESSAGE to the binary STREAM and send it."
  (let* ((body (sb-ext:string-to-octets (datum-text message)
                                        :external-format :utf-8))
         (header (map '(vector (unsigned-byte 8)) #'char-code
                      (format nil "~8,'0X" (length body)))))
    (when (> (length body) #xffffffff)
      (wire-fail "a message that is too long"))
    (write-sequence header stream)
    (write-sequence body stream)
    (finish-output stream)))

(defun connect-stream (host port)
  "Connect to HOST, a string, and PORT. Return the binary stream and the
socket."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream :protocol :tcp))
        (address (sb-bsd-sockets:make-inet-address host)))
    (handler-case
        (progn
          (sb-bsd-sockets:socket-connect socket address port)
          (values (sb-bsd-sockets:socket-make-stream
                   socket :input t :output t :buffering :full
                          :element-type '(unsigned-byte 8))
                  socket))
      (error (condition)
        (ignore-errors (sb-bsd-sockets:socket-close socket))
        (error condition)))))


;;; Names

(defun accessible-names (package)
  "Return the names of the symbols that can be read in PACKAGE."
  (let ((names '()))
    (do-symbols (symbol package)
      (push (symbol-name symbol) names))
    names))

(defun external-names (package)
  "Return the names of the symbols that PACKAGE exports."
  (let ((names '()))
    (do-external-symbols (symbol package)
      (push (symbol-name symbol) names))
    names))

(defun complete-names (prefix package-name)
  "Return the names that PREFIX, text a symbol begins with, may be made
into, sorted and in lower case: those of the package named PACKAGE-NAME,
the keywords after a colon alone, those of a package after a colon, and
the packages themselves."
  (let* ((colon (position #\: prefix))
         (down (string-downcase prefix))
         (package (or (find-package package-name)
                      (find-package :cl-user))))
    (flet ((starts (names head)
             (loop :for name :in names
                   :for low := (concatenate 'string head
                                            (string-downcase name))
                   :when (eql 0 (search down low))
                     :collect low)))
      (remove-duplicates
       (sort
        (cond
          ((null colon)
           (append (starts (accessible-names package) "")
                   (loop :for each :in (list-all-packages)
                         :for low := (concatenate
                                      'string
                                      (string-downcase (package-name each))
                                      ":")
                         :when (eql 0 (search down low))
                           :collect low)))
          ((zerop colon)
           (starts (accessible-names :keyword) ":"))
          (t
           (let* ((double (and (< (1+ colon) (length prefix))
                               (char= (char prefix (1+ colon)) #\:)))
                  (named (find-package (string-upcase
                                        (subseq prefix 0 colon))))
                  (head (subseq down 0 (+ colon (if double 2 1)))))
             (when named
               (starts (if double
                           (accessible-names named)
                           (external-names named))
                       head)))))
        #'string<)
       :test #'string=))))


;;; Backtraces

(defparameter *internal-frames*
  '("(SB-KERNEL::%SIGNAL" "(ERROR " "(CERROR " "(SIGNAL " "(WARN "
    "(BREAK " "(SB-INT:%BREAK" "(INVOKE-DEBUGGER" "(SB-DEBUG::RUN-HOOK"
    "(SB-KERNEL:INTERNAL-ERROR" "(SB-KERNEL::INTERNAL-ERROR"
    "(SB-KERNEL::ERROR-ERROR" "(SB-KERNEL:%MAKE-RESTART")
  "How the lines of the frames of what signals a condition begin, which
a backtrace leaves out at its top.")

(defun split-lines (text)
  "Return the lines of TEXT."
  (loop :with start := 0
        :for end := (position #\Newline text :start start)
        :collect (subseq text start end)
        :while end
        :do (setf start (1+ end))))

(defun frame-text (line)
  "Return what LINE of a printed backtrace says about the frame, without
its number, or NIL when LINE is not a frame."
  (let ((colon (position #\: line)))
    (and colon
         (plusp colon)
         (every #'digit-char-p (subseq line 0 colon))
         (string-left-trim " " (subseq line (1+ colon))))))

(defun internal-frame-p (text)
  "True when TEXT, the text of a frame, is of the code that signals a
condition or of this file."
  (or (search "YOGI-AGENT::" text)
      (some (lambda (start) (eql 0 (search start text)))
            *internal-frames*)))

(defun backtrace-lines (&optional (count 40))
  "Return the frames of the thread as lines, the innermost first, up to
COUNT of them: those of the code that signalled a condition are left out
at the top, and those of the agent at the bottom."
  (let* ((text (with-output-to-string (stream)
                 (ignore-errors
                  (sb-debug:print-backtrace :stream stream
                                            :count (+ count 20)))))
         (frames (loop :for line :in (split-lines text)
                       :for frame := (frame-text line)
                       :when frame :collect frame))
         (top (or (position-if-not #'internal-frame-p frames) 0))
         (frames (nthcdr top frames))
         (end (position-if (lambda (frame)
                             (search "YOGI-AGENT::EVAL-FORMS" frame))
                           frames)))
    (loop :for frame :in (subseq frames 0 end)
          :for number :from 0 :below count
          :collect (format nil "~D: ~A" number
                           (subseq frame 0 (min 300 (length frame)))))))


;;; What the forms write

(defclass sink (sb-gray:fundamental-character-output-stream)
  ((function :initarg :function :reader sink-function
             :documentation "The function of a text that is given what is
written.")
   (buffer :initform (make-array 256 :element-type 'character
                                     :adjustable t :fill-pointer 0)
           :reader sink-buffer)
   (column :initform 0 :accessor sink-column))
  (:documentation "An output stream that hands what is written to a
function, a line at a time, and what is left when it is forced."))

(defun flush-sink (sink)
  "Give what SINK holds to its function."
  (let ((buffer (sink-buffer sink)))
    (when (plusp (length buffer))
      (let ((text (coerce buffer 'simple-string)))
        (setf (fill-pointer buffer) 0)
        (funcall (sink-function sink) text)))))

(defmethod sb-gray:stream-write-char ((sink sink) char)
  (vector-push-extend char (sink-buffer sink))
  (cond ((char= char #\Newline)
         (setf (sink-column sink) 0)
         (flush-sink sink))
        (t
         (incf (sink-column sink))
         (when (> (length (sink-buffer sink)) 4096)
           (flush-sink sink))))
  char)

(defmethod sb-gray:stream-line-column ((sink sink))
  (sink-column sink))

(defmethod sb-gray:stream-force-output ((sink sink))
  (flush-sink sink)
  nil)

(defmethod sb-gray:stream-finish-output ((sink sink))
  (flush-sink sink)
  nil)


;;; A session: one client, and what it is evaluating

(defstruct (session (:copier nil))
  "A client that is connected: its STREAM, a lock for writing to it, the
name of the PACKAGE that its forms are read in, the WORKER thread that
evaluates, and the STOPS of the evaluation in the debugger, the
innermost first, with the LOCK that guards them."
  stream
  (write-lock (sb-thread:make-mutex :name "agent write"))
  (package "COMMON-LISP-USER")
  (worker nil)
  (stops '())
  (lock (sb-thread:make-mutex :name "agent session")))

(defstruct (stop (:copier nil))
  "A stop of the evaluation in the debugger: the restarts it can go on
by, and the one that was chosen, when one was."
  restarts
  (chosen nil)
  (wake (sb-thread:make-waitqueue)))

(defun send (session message)
  "Send MESSAGE to the client of SESSION, one writer at a time. A
connection that is gone is not the concern of the evaluation."
  (ignore-errors
   (sb-thread:with-mutex ((session-write-lock session))
     (write-message (session-stream session) message))))

(defun tell (session kind &rest arguments)
  "Tell the client of SESSION the event KIND, with ARGUMENTS."
  (send session (list* :event kind arguments)))

(defun package-label (package)
  "Return the shortest name of PACKAGE."
  (first (sort (copy-list (cons (package-name package)
                                (package-nicknames package)))
               #'< :key #'length)))

(defun condition-text (condition)
  "Return what CONDITION says, in one string."
  (handler-case (princ-to-string condition)
    (error () (format nil "#<~S>" (type-of condition)))))

(defun restart-line (number restart)
  "Return the line that says what RESTART, the one that has NUMBER, does."
  (format nil "~D: [~A] ~A" number
          (or (restart-name restart) "")
          (remove #\Newline (princ-to-string restart))))

(defun debug-condition (session condition)
  "Stop the evaluation, which is on this thread, at CONDITION: tell the
client what happened and what can be done, wait until it chooses a
restart, and go on by it."
  (let* ((restarts (compute-restarts condition))
         (stop (make-stop :restarts restarts))
         (level 0))
    (sb-thread:with-mutex ((session-lock session))
      (push stop (session-stops session))
      (setf level (length (session-stops session))))
    (tell session :debug level (condition-text condition)
          (loop :for restart :in restarts
                :for number :from 0
                :collect (restart-line number restart))
          (backtrace-lines))
    (sb-thread:with-mutex ((session-lock session))
      (loop :until (stop-chosen stop)
            :do (sb-thread:condition-wait (stop-wake stop)
                                          (session-lock session))))
    (sb-thread:with-mutex ((session-lock session))
      (setf (session-stops session)
            (remove stop (session-stops session))))
    (tell session :debug-return level)
    (invoke-restart-interactively (stop-chosen stop))))

(defun choose-restart (session number)
  "Go on from the innermost stop of SESSION by the restart that has
NUMBER in the list that was told."
  (sb-thread:with-mutex ((session-lock session))
    (let* ((stop (first (session-stops session)))
           (restart (and stop (integerp number) (>= number 0)
                         (nth number (stop-restarts stop)))))
      (cond (restart
             (setf (stop-chosen stop) restart)
             (sb-thread:condition-broadcast (stop-wake stop)))
            (stop (tell session :error "There is no such restart."))))))


;;; Evaluating

(defun print-value (value)
  "Return VALUE as the REPL shows it."
  (handler-case
      (let ((*print-length* 100)
            (*print-level* 10)
            (*print-circle* t)
            (*print-readably* nil))
        (prin1-to-string value))
    (error () (format nil "#<unprintable ~S>" (type-of value)))))

(defun note-values (form values)
  "Keep FORM and VALUES where * ** *** / // /// + ++ +++ have them, as a
REPL does."
  (setf +++ ++ ++ + + form
        /// // // / / values
        *** ** ** * * (first values)))

(defun eval-forms (session string)
  "Read the forms in STRING, in the package of SESSION, and evaluate them
one by one, telling the client what each gives. A form that cannot be
read ends it, with what was wrong."
  (with-input-from-string (in string)
    (loop
      (let ((form (handler-case (read in nil in)
                    (reader-error (condition)
                      (tell session :error
                            (format nil "Reader error: ~A"
                                    (remove #\Newline
                                            (condition-text condition))))
                      (return))
                    (end-of-file ()
                      (tell session :error "The text ends inside a form.")
                      (return)))))
        (when (eq form in)
          (return))
        (let ((values (multiple-value-list (eval form))))
          (note-values form values)
          (if values
              (dolist (value values)
                (tell session :value (print-value value)))
              (tell session :no-value)))))))

(defun run-eval (session string)
  "Evaluate STRING for SESSION, on this thread, with what the forms write
sent to the client, nothing to read, and the debugger of the agent."
  (let* ((sink (make-instance
                'sink :function (lambda (text)
                                  (tell session :output text))))
         (empty (make-concatenated-stream))
         (io (make-two-way-stream empty sink))
         (*package* (or (find-package (session-package session))
                        (find-package :cl-user)))
         (*standard-output* sink)
         (*error-output* sink)
         (*trace-output* sink)
         (*standard-input* empty)
         (*query-io* io)
         (*debug-io* io)
         (*terminal-io* io)
         (*read-eval* t)
         (*debugger-hook* (lambda (condition hook)
                            (declare (ignore hook))
                            (debug-condition session condition))))
    (unwind-protect
         (restart-case
             (handler-bind ((serious-condition
                              (lambda (condition)
                                (debug-condition session condition))))
               (eval-forms session string))
           (abort ()
             :report "Return to the top level of the MREPL."
             (tell session :aborted)))
      (ignore-errors (finish-output sink))
      (setf (session-package session) (package-label *package*))
      (send session (list :package (session-package session)))
      (send session (list :event :done)))))

(defun start-eval (session string)
  "Evaluate STRING for SESSION on a thread of its own, unless one is
still evaluating."
  (let ((worker (session-worker session)))
    (if (and worker (sb-thread:thread-alive-p worker))
        (progn (tell session :error "Something is still being evaluated.")
               (send session (list :event :done)))
        (setf (session-worker session)
              (sb-thread:make-thread
               (lambda () (run-eval session string))
               :name "agent eval")))))

(defun interrupt-eval (session)
  "Stop what SESSION is evaluating, into the debugger."
  (let ((worker (session-worker session)))
    (when (and worker (sb-thread:thread-alive-p worker))
      (sb-thread:interrupt-thread
       worker (lambda () (error "Interrupted by the user"))))))


;;; The server

(defstruct (agent (:copier nil))
  "A server: the SOCKET it listens on, its PORT, the TOKEN a client has
to give, and the THREAD that accepts clients."
  socket port token thread)

(defun random-token ()
  "Return a token made up of random hexadecimal digits."
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8)
                                     :if-does-not-exist nil)
    (format nil "~{~2,'0x~}"
            (loop :repeat 16
                  :collect (if in
                               (read-byte in)
                               (random 256 (make-random-state t)))))))

(defun serve-session (agent socket)
  "Talk to one client, on SOCKET, until it quits or goes away."
  (let* ((stream (sb-bsd-sockets:socket-make-stream
                  socket :input t :output t :buffering :full
                         :element-type '(unsigned-byte 8)))
         (session (make-session :stream stream)))
    (unwind-protect
         (handler-case
             (let ((hello (read-message stream)))
               (unless (and (consp hello)
                            (eq (first hello) :hello)
                            (equal (second hello) (agent-token agent)))
                 (return-from serve-session nil))
               (send session (list :ready *version*
                                   (session-package session)
                                   (lisp-implementation-type)))
               (loop
                 (let ((message (read-message stream)))
                   (when (or (eq message :eof) (not (consp message)))
                     (return))
                   (case (first message)
                     (:eval (let ((text (third message)))
                              (when (stringp text)
                                (start-eval session text))))
                     (:choose (choose-restart session (second message)))
                     (:interrupt (interrupt-eval session))
                     (:complete
                      (send session
                            (list :completions (second message)
                                  (ignore-errors
                                   (complete-names
                                    (third message)
                                    (session-package session))))))
                     (:quit (return))))))
           (error () nil))
      (let ((worker (session-worker session)))
        (when (and worker (sb-thread:thread-alive-p worker))
          (ignore-errors (sb-thread:terminate-thread worker))))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun accept-loop (agent)
  "Accept clients on the socket of AGENT, each on a thread of its own."
  (loop
    (let ((client (handler-case
                      (sb-bsd-sockets:socket-accept (agent-socket agent))
                    (error () (return)))))
      (sb-thread:make-thread (lambda () (serve-session agent client))
                             :name "agent session"))))

(defun serve (&key (port 0) token background (announce t))
  "Listen on the loopback address, on PORT, 0 for any, and serve clients.
The token is TOKEN, the environment variable YOGI_AGENT_TOKEN, or made up.
With ANNOUNCE, print the line YOGI-AGENT, the port and, if it was made up,
the token. Wait for ever, unless BACKGROUND is true: the agent is then
returned, with the accepting going on in a thread."
  (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket
                                :type :stream :protocol :tcp))
         (given (or token (environment-variable "YOGI_AGENT_TOKEN")))
         (token (or given (random-token))))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket
                                (sb-bsd-sockets:make-inet-address
                                 "127.0.0.1")
                                port)
    (sb-bsd-sockets:socket-listen socket 5)
    (let ((agent (make-agent
                  :socket socket
                  :port (nth-value 1 (sb-bsd-sockets:socket-name socket))
                  :token token)))
      (when announce
        (if given
            (format t "~&YOGI-AGENT ~D~%" (agent-port agent))
            (format t "~&YOGI-AGENT ~D ~A~%" (agent-port agent) token))
        (finish-output))
      (setf (agent-thread agent)
            (sb-thread:make-thread (lambda () (accept-loop agent))
                                   :name "agent accept"))
      (if background
          agent
          (progn (sb-thread:join-thread (agent-thread agent)
                                        :default nil)
                 agent)))))

(defun environment-variable (name)
  "Return the value of the environment variable NAME, or NIL."
  (sb-ext:posix-getenv name))

(defun stop-agent (agent)
  "Stop listening. The clients that are connected go on until they quit."
  (ignore-errors (sb-bsd-sockets:socket-close (agent-socket agent)))
  (let ((thread (agent-thread agent)))
    (when (and thread (sb-thread:thread-alive-p thread)
               (not (eq thread sb-thread:*current-thread*)))
      (ignore-errors (sb-thread:terminate-thread thread))))
  nil)
