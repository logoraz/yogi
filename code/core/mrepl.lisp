(defpackage :yogi/core/mrepl
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2))
  (:import-from :yogi/core/files
                #:state-directory)
  (:import-from :yogi/core/lisp
                #:*eval-package*
                #:common-prefix
                #:complete-symbol)
  (:export #:backend
           #:local-backend
           #:make-local-backend
           #:mrepl
           #:make-mrepl
           #:mrepl-backend
           #:mrepl-package
           #:mrepl-listener
           #:mrepl-history
           #:mrepl-busy-p
           #:mrepl-level
           #:mrepl-prompt
           #:package-label
           #:implementation-label
           #:mrepl-eval
           #:mrepl-choose-restart
           #:backend-eval
           #:backend-interrupt
           #:backend-choose-restart
           #:backend-complete
           #:mrepl-debugs
           #:mrepl-lock
           #:mrepl-interrupt
           #:mrepl-wait
           #:mrepl-notify
           #:mrepl-finish
           #:mrepl-complete
           #:completion-start
           #:history-add
           #:history-step
           #:history-reset
           #:history-file-name
           #:load-history
           #:save-history
           #:*history-limit*
           #:gui
           #:gui-error
           #:gui-error-text
           #:*gui-runner*
           #:make-gui-runner)
  (:documentation "The REPL of yogi, whatever draws it: forms are
evaluated by a backend, on a thread of its own, and what comes of them is
told to a listener as events, so that a window is never held up.

A listener is a function of a list, the kind of event and what goes with
it:

  (:output TEXT)           what the forms wrote
  (:value TEXT)            a value, printed
  (:no-value)              the form gave none
  (:error TEXT)            a form that cannot be read
  (:debug LEVEL TEXT RESTARTS FRAMES)
                           the evaluation stopped on an error, and waits
                           for MREPL-CHOOSE-RESTART; RESTARTS and FRAMES
                           are lists of lines
  (:debug-return LEVEL)    the debugger was left
  (:aborted)               a restart gave up the evaluation
  (:done PROMPT)           the evaluation is over; PROMPT is the next

The events are told from the thread of the evaluation, so a window hands
them over to its own thread. The backend of the image yogi runs in is
LOCAL-BACKEND; another, that speaks to a Lisp elsewhere, is a class of
its own with the same generic functions.

The forms may call GUI, which runs its body on the thread of the window,
where the toolkit may be used."))

(in-package :yogi/core/mrepl)

;;; Code:

;;; The thread of the window

(defvar *gui-runner* nil
  "A function of a function with no arguments that runs it on the thread
of the window, and gives what it gives, or NIL when there is no window,
and the function is then called where it is.")

(define-condition gui-error (error)
  ((text :initarg :text :reader gui-error-text
         :documentation "What went wrong on the thread of the window, and
where."))
  (:report (lambda (condition stream)
             (format stream "On the thread of the window: ~A"
                     (gui-error-text condition))))
  (:documentation "What GUI signals when its body failed on the thread of
the window, where nothing can be done about it but to say what it was."))

(defun call-in-gui (function)
  "Call FUNCTION on the thread of the window, if there is one."
  (if *gui-runner*
      (funcall *gui-runner* function)
      (funcall function)))

(defmacro gui (&body body)
  "Run BODY on the thread of the window, where GTK may be used, and wait
for what it gives. An error there signals GUI-ERROR here, with what the
error was and the frames it was in."
  `(call-in-gui (lambda () ,@body)))


;;; Backtraces

(defparameter *internal-frames*
  '("(SB-KERNEL::%SIGNAL" "(ERROR " "(CERROR " "(SIGNAL " "(WARN "
    "(BREAK " "(SB-INT:%BREAK" "(INVOKE-DEBUGGER" "(SB-DEBUG::RUN-HOOK"
    "(SB-KERNEL:INTERNAL-ERROR" "(SB-KERNEL::INTERNAL-ERROR"
    "(SB-KERNEL::ERROR-ERROR" "(SB-KERNEL:%MAKE-RESTART")
  "How the lines of the frames of what signals a condition begin, which
a backtrace leaves out at its top.")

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
condition or that is of this file."
  (or (search "YOGI/CORE/MREPL" text)
      (some (lambda (start)
              (eql 0 (search start text)))
            *internal-frames*)))

(defun backtrace-lines (&optional (count 40))
  "Return the frames of the thread as lines, the innermost first, up to
COUNT of them: those of the code that signalled a condition are left out
at the top, and those of the REPL itself at the bottom."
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
                             (search "YOGI/CORE/MREPL::EVAL-FORMS" frame))
                           frames)))
    (loop :for frame :in (subseq frames 0 end)
          :for number :from 0 :below count
          :collect (format nil "~D: ~A" number
                           (subseq frame 0 (min 300 (length frame)))))))

(defun split-lines (text)
  "Return the lines of TEXT."
  (loop :with start := 0
        :for end := (position #\Newline text :start start)
        :collect (subseq text start end)
        :while end
        :do (setf start (1+ end))))


;;; The stream of what the forms write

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


;;; Backends

(defclass backend ()
  ()
  (:documentation "Where the forms of a REPL are evaluated."))

(defclass local-backend (backend)
  ((thread :initform nil :accessor backend-thread
           :documentation "The thread that evaluates, while there is one."))
  (:documentation "The image that yogi is running in."))

(defun make-local-backend ()
  "Return a backend for the image that yogi runs in."
  (make-instance 'local-backend))

(defgeneric backend-eval (backend mrepl string)
  (:documentation "Start the evaluation of the forms in STRING for MREPL,
and return at once; what comes of it is told to the listener of MREPL,
and MREPL-FINISH is called when it is over."))

(defgeneric backend-interrupt (backend mrepl)
  (:documentation "Stop what BACKEND is evaluating for MREPL, into the
debugger."))

(defgeneric backend-choose-restart (backend mrepl number)
  (:documentation "Go on from the innermost stop of MREPL by the restart
that has NUMBER in the list that was told. Return true, or NIL when there
is no stop or no such restart."))

(defgeneric backend-complete (backend mrepl prefix)
  (:documentation "Return the names that PREFIX may be made into, in the
package of MREPL, sorted."))


;;; The REPL

(defparameter *history-limit* 500
  "How many lines of input the history keeps.")

(defclass mrepl ()
  ((backend :initarg :backend :accessor mrepl-backend
            :documentation "Where forms are evaluated.")
   (listener :initarg :listener :initform nil :accessor mrepl-listener
             :documentation "A function of an event, which is told what
comes of the forms.")
   (package :initarg :package :accessor mrepl-package
            :documentation "The package that forms are read in, which an
IN-PACKAGE form changes.")
   (history-file :initarg :history-file :initform nil
                 :accessor mrepl-history-file
                 :documentation "The file that the history is kept in, or
NIL to keep it in memory only.")
   (history :initform '() :accessor mrepl-history
            :documentation "The lines of input that were sent, the last
first.")
   (position :initform -1 :accessor history-position
             :documentation "Where in the history the user is, as the
number of lines back, or -1 when not looking through it.")
   (pattern :initform "" :accessor history-pattern
            :documentation "What the input was when the user began to
look through the history: the lines that begin with it are the ones
that are stopped at, and it is what the input is when the user comes
back to the end.")
   (lock :initform (bt2:make-lock :name "mrepl") :reader mrepl-lock)
   (busy :initform nil :accessor mrepl-busy-p
         :documentation "True from the moment a form is sent until its
evaluation is over, the debugger included.")
   (debugs :initform '() :accessor mrepl-debugs
           :documentation "The stops of the evaluation, in the debugger,
the innermost first."))
  (:documentation "A REPL: its backend, its package, its history, and the
listener that is told what the backend does."))

(defun make-mrepl (&key (backend (make-local-backend))
                        (package (find-package :cl-user))
                        listener history-file)
  "Return a REPL that evaluates in BACKEND, reading in PACKAGE, and tells
LISTENER, a function of an event, what comes of the forms. HISTORY-FILE
is where the lines of input are kept, if they are kept."
  (let ((mrepl (make-instance 'mrepl :backend backend :package package
                                     :listener listener
                                     :history-file history-file)))
    (when history-file
      (load-history mrepl))
    mrepl))

(defun mrepl-notify (mrepl &rest event)
  "Tell the listener of MREPL EVENT. An error in the listener is not the
concern of what is being evaluated."
  (let ((listener (mrepl-listener mrepl)))
    (when listener
      (ignore-errors (funcall listener event)))))

(defun mrepl-level (mrepl)
  "Return how many stops there are in the debugger, which is 0 when
there are none."
  (length (mrepl-debugs mrepl)))

(defun package-label (package)
  "Return the shortest name of PACKAGE, or PACKAGE itself when it is a
name, as that of a package in another Lisp is."
  (if (stringp package)
      package
      (let ((names (cons (package-name package)
                         (package-nicknames package))))
        (first (sort (copy-list names) #'< :key #'length)))))

(defparameter *implementation-labels*
  '(("clozure" . "CCL")
    ("ccl" . "CCL")
    ("clasp" . "CLASP")
    ("evergreen" . "EGCL")
    ("egcl" . "EGCL"))
  "The short names of the Lisps that are known, by a part of the name that
LISP-IMPLEMENTATION-TYPE gives, which is looked for without regard to the
case.")

(defun implementation-label (name)
  "Return the short name of the Lisp that NAME, what
LISP-IMPLEMENTATION-TYPE says, is: \"CCL\" for Clozure Common Lisp, and
the like. Another is named in capitals as it says, as \"SBCL\" is."
  (let ((entry (find-if (lambda (entry)
                          (search (car entry) name :test #'char-equal))
                        *implementation-labels*)))
    (if entry
        (cdr entry)
        (string-upcase name))))

(defun mrepl-prompt (mrepl)
  "Return the prompt to show: the package, or the level of the debugger."
  (if (plusp (mrepl-level mrepl))
      (format nil "DEBUG ~D> " (mrepl-level mrepl))
      (format nil "~A> " (package-label (mrepl-package mrepl)))))

(defun mrepl-eval (mrepl string)
  "Send STRING, forms, to be evaluated by the backend of MREPL, and keep it
in the history. Return true, or NIL when an evaluation is still going on,
which STRING is then not sent to."
  (bt2:with-lock-held ((mrepl-lock mrepl))
    (when (mrepl-busy-p mrepl)
      (return-from mrepl-eval nil))
    (setf (mrepl-busy-p mrepl) t))
  (history-add mrepl string)
  (handler-case (backend-eval (mrepl-backend mrepl) mrepl string)
    (error (condition)
      (mrepl-notify mrepl :error (princ-to-string condition))
      (mrepl-finish mrepl)))
  t)

(defun mrepl-finish (mrepl)
  "Note that the evaluation of MREPL is over, and say so."
  (bt2:with-lock-held ((mrepl-lock mrepl))
    (setf (mrepl-busy-p mrepl) nil
          (mrepl-debugs mrepl) '()))
  (mrepl-notify mrepl :done (mrepl-prompt mrepl)))

(defun mrepl-interrupt (mrepl)
  "Stop the evaluation of MREPL into the debugger. Return true when there
was one to stop."
  (when (and (mrepl-busy-p mrepl) (zerop (mrepl-level mrepl)))
    (backend-interrupt (mrepl-backend mrepl) mrepl)
    t))

(defun mrepl-complete (mrepl prefix)
  "Return the names that PREFIX may be made into, and the longest text
that they all begin with, as the second value."
  (let ((names (backend-complete (mrepl-backend mrepl) mrepl prefix)))
    (values names (common-prefix names))))

(defun mrepl-wait (mrepl &optional (seconds 10))
  "Wait until MREPL has nothing being evaluated, for at most SECONDS.
Return true when it is idle."
  (loop :repeat (* seconds 100)
        :until (not (mrepl-busy-p mrepl))
        :do (sleep 0.01))
  (not (mrepl-busy-p mrepl)))

(defparameter *separators* '(#\Space #\Tab #\Newline #\( #\) #\' #\`
                             #\, #\" #\;)
  "The characters that end a symbol in text that is typed.")

(defun completion-start (text point)
  "Return where the symbol that ends at POINT in TEXT begins."
  (let ((start point))
    (loop :while (and (> start 0)
                      (not (member (char text (1- start)) *separators*)))
          :do (decf start))
    start))


;;; History

(defun history-file-name ()
  "Return the name of the file that the history of the REPL is kept in."
  (concatenate 'string (state-directory) "/mrepl-history.sexp"))

(defun history-reset (mrepl)
  "Stop looking through the history of MREPL."
  (setf (history-position mrepl) -1
        (history-pattern mrepl) ""))

(defun history-add (mrepl string)
  "Put STRING, a line of input, first in the history of MREPL, unless it is
blank or the last line is the same, and keep the history in its file."
  (let ((line (string-trim '(#\Space #\Tab #\Newline) string)))
    (history-reset mrepl)
    (when (and (plusp (length line))
               (not (equal line (first (mrepl-history mrepl)))))
      (push line (mrepl-history mrepl))
      (when (> (length (mrepl-history mrepl)) *history-limit*)
        (setf (mrepl-history mrepl)
              (subseq (mrepl-history mrepl) 0 *history-limit*)))
      (save-history mrepl))
    line))

(defun history-step (mrepl direction input)
  "Return the line of the history of MREPL that is next in DIRECTION,
:PREVIOUS or :NEXT, or NIL when there is none. When the user begins to
look through it, INPUT, what is typed, is what the lines have to begin
with; going :NEXT past the last line gives INPUT back."
  (let ((history (mrepl-history mrepl)))
    (when (minusp (history-position mrepl))
      (setf (history-pattern mrepl) input))
    (let ((pattern (history-pattern mrepl))
          (step (if (eq direction :previous) 1 -1)))
      (loop :for index := (+ (history-position mrepl) step)
              :then (+ index step)
            :do (cond ((minusp index)
                       (let ((was (history-position mrepl)))
                         (history-reset mrepl)
                         (return (and (>= was 0) pattern))))
                      ((>= index (length history)) (return nil))
                      ((eql 0 (search pattern (nth index history)))
                       (setf (history-position mrepl) index)
                       (return (nth index history))))))))

(defun load-history (mrepl)
  "Read the history of MREPL from its file, if there is one."
  (let ((file (mrepl-history-file mrepl)))
    (when (and file (probe-file file))
      (ignore-errors
       (with-open-file (in file :external-format :utf-8)
         (let* ((*read-eval* nil)
                (form (read in nil nil)))
           (when (and (consp form) (eq (first form) :yogi-mrepl-history))
             (setf (mrepl-history mrepl)
                   (remove-if-not #'stringp
                                  (getf (rest form) :entries))))))))))

(defun save-history (mrepl)
  "Write the history of MREPL to its file, whole or not at all."
  (let ((file (mrepl-history-file mrepl)))
    (when file
      (ignore-errors
       (let ((part (concatenate 'string file ".part")))
         (ensure-directories-exist file)
         (with-open-file (out part :direction :output
                                   :if-exists :supersede
                                   :external-format :utf-8)
           (let ((*print-readably* nil))
             (prin1 (list :yogi-mrepl-history :version 1
                          :entries (mrepl-history mrepl))
                    out)
             (terpri out)))
         (rename-file part file))))))


;;; The debugger

(defstruct (stop (:copier nil))
  "A stop of the evaluation in the debugger: the condition, the restarts
it can go on by, and the one that was chosen, when one was."
  condition
  restarts
  (chosen nil)
  (lock (bt2:make-lock :name "stop"))
  (wake (bt2:make-condition-variable :name "stop")))

(defun restart-line (number restart)
  "Return the line that says what RESTART, the one that has NUMBER, does."
  (format nil "~D: [~A] ~A" number
          (or (restart-name restart) "")
          (remove #\Newline (princ-to-string restart))))

(defun condition-text (condition)
  "Return what CONDITION says, in one string."
  (handler-case (princ-to-string condition)
    (error () (format nil "#<~S>" (type-of condition)))))

(defun debug-condition (mrepl condition)
  "Stop the evaluation, which is on this thread, at CONDITION: tell the
listener what happened and what can be done, wait until a restart is
chosen with MREPL-CHOOSE-RESTART, and go on by it."
  (let* ((restarts (compute-restarts condition))
         (stop (make-stop :condition condition :restarts restarts))
         (level 0))
    (bt2:with-lock-held ((mrepl-lock mrepl))
      (push stop (mrepl-debugs mrepl))
      (setf level (length (mrepl-debugs mrepl))))
    (mrepl-notify mrepl :debug level (condition-text condition)
            (loop :for restart :in restarts
                  :for number :from 0
                  :collect (restart-line number restart))
            (backtrace-lines))
    (bt2:with-lock-held ((stop-lock stop))
      (loop :until (stop-chosen stop)
            :do (bt2:condition-wait (stop-wake stop) (stop-lock stop))))
    (bt2:with-lock-held ((mrepl-lock mrepl))
      (setf (mrepl-debugs mrepl) (remove stop (mrepl-debugs mrepl))))
    (mrepl-notify mrepl :debug-return level)
    (invoke-restart-interactively (stop-chosen stop))))

(defun mrepl-choose-restart (mrepl number)
  "Go on from the innermost stop of MREPL by the restart that has NUMBER
in the list that was told. Return true, or NIL when there is no stop or
no such restart."
  (backend-choose-restart (mrepl-backend mrepl) mrepl number))

(defmethod backend-choose-restart ((backend local-backend) mrepl number)
  (let ((stop (first (mrepl-debugs mrepl))))
    (when stop
      (let ((restart (nth number (stop-restarts stop))))
        (when (and restart (integerp number) (>= number 0))
          (bt2:with-lock-held ((stop-lock stop))
            (setf (stop-chosen stop) restart)
            (bt2:condition-notify (stop-wake stop)))
          t)))))


;;; Evaluating here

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

(defun eval-forms (mrepl string)
  "Read the forms in STRING, in the package of MREPL, and evaluate them
one by one, telling the listener what each gives. A form that cannot be
read ends it, with what was wrong."
  (with-input-from-string (in string)
    (loop
      (let ((form (handler-case (read in nil in)
                    (reader-error (condition)
                      (mrepl-notify mrepl :error
                              (format nil "Reader error: ~A"
                                      (remove #\Newline
                                              (condition-text condition))))
                      (return))
                    (end-of-file ()
                      (mrepl-notify mrepl :error
                                    "The text ends inside a form.")
                      (return)))))
        (when (eq form in)
          (return))
        (let ((values (multiple-value-list (eval form))))
          (note-values form values)
          (if values
              (dolist (value values)
                (mrepl-notify mrepl :value (print-value value)))
              (mrepl-notify mrepl :no-value)))))))

(defun run-local (mrepl string)
  "Evaluate STRING for MREPL, on this thread, with what the forms write
sent to the listener, nothing to read, and the debugger of the REPL."
  (let* ((sink (make-instance
                'sink :function (lambda (text)
                                  (mrepl-notify mrepl :output text))))
         (empty (make-concatenated-stream))
         (io (make-two-way-stream empty sink))
         (*package* (mrepl-package mrepl))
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
                            (debug-condition mrepl condition))))
    (unwind-protect
         (restart-case
             (handler-bind ((serious-condition
                              (lambda (condition)
                                (debug-condition mrepl condition))))
               (eval-forms mrepl string))
           (abort ()
             :report "Return to the top level of the MREPL."
             (mrepl-notify mrepl :aborted)))
      (ignore-errors (finish-output sink))
      (setf (mrepl-package mrepl) *package*)
      (mrepl-finish mrepl))))

(defmethod backend-eval ((backend local-backend) mrepl string)
  (setf (backend-thread backend)
        (bt2:make-thread (lambda () (run-local mrepl string))
                         :name "mrepl")))

(defmethod backend-interrupt ((backend local-backend) mrepl)
  (declare (ignore mrepl))
  (let ((thread (backend-thread backend)))
    (when (and thread (bt2:thread-alive-p thread))
      (bt2:interrupt-thread thread
                            (lambda () (error "Interrupted by the user"))))))

(defmethod backend-complete ((backend local-backend) mrepl prefix)
  (let ((*eval-package* (mrepl-package mrepl)))
    (complete-symbol prefix)))


;;; The window's thread

(defun make-gui-runner (post main-thread)
  "Return a function for *GUI-RUNNER*. POST is a function of a function
that has the thread MAIN-THREAD call it soon. A function that is run
from that thread is just called. From another it is posted, and the
caller waits for what it gives; if it failed there, GUI-ERROR is signalled
with what it was and the frames it was in."
  (lambda (function)
    (if (eq (bt2:current-thread) main-thread)
        (funcall function)
        (let ((lock (bt2:make-lock :name "gui"))
              (wake (bt2:make-condition-variable :name "gui"))
              (done nil)
              (results '())
              (failure nil))
          (funcall post
                   (lambda ()
                     (let ((values '()) (problem nil))
                       (block run
                         (handler-bind
                             ((serious-condition
                                (lambda (condition)
                                  (setf problem
                                        (format nil "~A~{~%  ~A~}"
                                                (condition-text condition)
                                                (backtrace-lines 12)))
                                  (return-from run))))
                           (setf values
                                 (multiple-value-list (funcall function)))))
                       (bt2:with-lock-held (lock)
                         (setf results values
                               failure problem
                               done t)
                         (bt2:condition-notify wake)))))
          (bt2:with-lock-held (lock)
            (loop :until done
                  :do (bt2:condition-wait wake lock)))
          (if failure
              (error 'gui-error :text failure)
              (values-list results))))))
