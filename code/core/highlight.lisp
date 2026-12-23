(defpackage :yogi/core/highlight
  (:use :cl)
  (:import-from :yogi/core/undo
                #:record-undo)
  (:import-from :yogi/core/buffer
                #:buffer-edits-since
                #:buffer-store
                #:buffer-version)
  (:import-from :yogi/core/lisp-lexer
                #:lex-lisp-line
                #:lisp-initial-state)
  (:import-from :yogi/core/markdown-lexer
                #:lex-markdown-line
                #:markdown-initial-state)
  (:import-from :yogi/core/text
                #:store-length
                #:store-line-count
                #:store-line-start
                #:store-offset-line
                #:store-string)
  (:export #:lexer
           #:make-lexer
           #:lexer-name
           #:define-lexer
           #:find-lexer
           #:highlighter
           #:make-highlighter
           #:highlighter-buffer
           #:highlighter-valid
           #:highlight-window
           #:highlight-advance
           #:highlight-complete-p
           #:*max-tokenized-line*
           #:*sync-lines*
           #:*chunk-lines*)
  (:documentation "Coloring a text a window at a time.

A lexer reads one line from the state the line before left, and gives the
tokens of the line and the state after it. A highlighter keeps the states
at the start of the lines of a buffer, so that the lines of a window are
colored by reading only those, once the state at the first of them is
known. The states are worked out from the start, as far as is wanted, and
an edit only throws away those after the line it is in, which are worked
out again when they are wanted. This costs about the lines of the window
when the state before it is known, and about the lines before it when it
is not, which is done in steps, so that the window is colored at once
for a text that is not large, and later for one that is.

A line longer than *MAX-TOKENIZED-LINE* is not read, and is left plain,
so that a text of one huge line does not take the time that a text of many
lines does. What it leaves open stays open."))

(in-package :yogi/core/highlight)

;;; Code:

(defvar *max-tokenized-line* 10000
  "The longest line, in characters, that is read for tokens.")

(defvar *sync-lines* 20000
  "How many lines HIGHLIGHT-WINDOW reads to get at the state of a window.
When it is farther than that, the window is left plain until
HIGHLIGHT-ADVANCE has got there.")

(defvar *chunk-lines* 200
  "How many lines are taken from the text at once.")

(defvar *lookahead* 4096
  "How many characters after the last line of a chunk are taken with it,
for a lexer that has to look ahead of the end of a line.")

(defstruct (lexer (:constructor make-lexer (name initial-state lex-line)))
  "How to read a kind of text: its NAME, the function that returns the
state of the first line, and LEX-LINE, which takes the text, the start and
the end of a line in it, the place of the start of the text in the buffer,
and the state, and returns the tokens of the line and the next state."
  name initial-state lex-line)

(defvar *lexers* (make-hash-table :test 'eq)
  "The lexers there are, by name.")

(defun define-lexer (name initial-state lex-line)
  "Make a lexer called NAME, a keyword, and return it."
  (let ((old (gethash name *lexers*)))
    (record-undo (lambda ()
                   (if old
                       (setf (gethash name *lexers*) old)
                       (remhash name *lexers*)))))
  (setf (gethash name *lexers*) (make-lexer name initial-state lex-line)))

(defun find-lexer (name)
  "Return the lexer called NAME, or NIL."
  (gethash name *lexers*))

(defstruct (highlighter (:constructor %make-highlighter))
  "The states of the lines of a buffer, read by a lexer. STATES holds the
state at the start of the lines up to the one before VALID, which are right
for the text as it was at VERSION."
  buffer lexer
  (states (make-array 64 :adjustable t :fill-pointer 0))
  (version 0))

(defun make-highlighter (buffer lexer)
  "Return a highlighter that colors the text of BUFFER as LEXER reads it."
  (let ((highlighter (%make-highlighter :buffer buffer :lexer lexer
                                        :version (buffer-version buffer))))
    (vector-push-extend (funcall (lexer-initial-state lexer))
                        (highlighter-states highlighter))
    highlighter))

(defun highlighter-valid (highlighter)
  "Return how many lines have a state that is known, counted from the
first."
  (length (highlighter-states highlighter)))

(defun forget-from (highlighter line)
  "Forget the states of the lines after LINE."
  (let ((states (highlighter-states highlighter)))
    (when (> (length states) (1+ line))
      (setf (fill-pointer states) (1+ line)))))

(defun sync (highlighter)
  "Forget what the changes of the text since the last time make wrong."
  (let* ((buffer (highlighter-buffer highlighter))
         (edits (buffer-edits-since buffer (highlighter-version highlighter)))
         (store (buffer-store buffer)))
    (cond ((eq edits :unknown) (forget-from highlighter 0))
          (edits
           ;; The text before the first place any edit began is as it was.
           (let ((first (reduce #'min edits :key #'first)))
             (forget-from highlighter
                          (store-offset-line
                           store (min first (store-length store)))))))
    (setf (highlighter-version highlighter) (buffer-version buffer))))

(defun lines-end (store line)
  "Return the end of LINE, before its line break."
  (let ((next (store-line-start store (1+ line))))
    (if next (1- next) (store-length store))))

(defun advance-chunk (highlighter limit)
  "Read the lines from the last that has a state, as far as a chunk, to
get the states of the lines up to the one before LIMIT, and keep them.
Return the tokens of the lines read."
  (let* ((store (buffer-store (highlighter-buffer highlighter)))
         (lexer (highlighter-lexer highlighter))
         (states (highlighter-states highlighter))
         (first (1- (length states)))
         (last (min (- limit 2) (+ first *chunk-lines* -1)
                    (- (store-line-count store) 2)))
         (base (store-line-start store first))
         (stop (min (store-length store)
                    (+ (lines-end store last) *lookahead*)))
         (text (store-string store base stop))
         (state (aref states first))
         (function (lexer-lex-line lexer))
         (tokens '()))
    (loop :for line :from first :to last
          :do (let* ((start (- (store-line-start store line) base))
                     (end (- (lines-end store line) base)))
                (unless (> (- end start) *max-tokenized-line*)
                  (multiple-value-bind (line-tokens next)
                      (funcall function text start end base state)
                    (setf tokens (nconc tokens line-tokens)
                          state next)))
                (vector-push-extend state states)))
    tokens))

(defun highlight-advance (highlighter lines)
  "Work out the states of up to LINES more lines, from the first that has
none, and return true when there are more lines after them."
  (sync highlighter)
  (let* ((store (buffer-store (highlighter-buffer highlighter)))
         (count (store-line-count store))
         (goal (min count (+ (highlighter-valid highlighter) lines))))
    (loop :while (< (highlighter-valid highlighter) goal)
          :do (advance-chunk highlighter goal))
    (< (highlighter-valid highlighter) count)))

(defun highlight-complete-p (highlighter)
  "True when the state of every line is known."
  (sync highlighter)
  (>= (highlighter-valid highlighter)
      (store-line-count (buffer-store (highlighter-buffer highlighter)))))

(defun highlight-window (highlighter first last)
  "Return the tokens of the lines FIRST up to LAST, as (START END KIND)
places of the text, in order, and true when they can be told. When the
state at FIRST is farther than *SYNC-LINES* from what is known, they are
not told yet, and the first value is NIL and the second too."
  (sync highlighter)
  (let* ((store (buffer-store (highlighter-buffer highlighter)))
         (count (store-line-count store))
         (first (max 0 (min first (1- count))))
         (last (max first (min last (1- count)))))
    (when (> (- first (highlighter-valid highlighter)) *sync-lines*)
      (return-from highlight-window (values nil nil)))
    (loop :while (<= (highlighter-valid highlighter) first)
          :do (advance-chunk highlighter (1+ first)))
    (let* ((lexer (highlighter-lexer highlighter))
           (states (highlighter-states highlighter))
           (base (store-line-start store first))
           (stop (min (store-length store)
                      (+ (lines-end store last) *lookahead*)))
           (text (store-string store base stop))
           (function (lexer-lex-line lexer))
           (state (aref states first))
           (tokens '()))
      (loop :for line :from first :to last
            :do (let* ((start (- (store-line-start store line) base))
                       (end (- (lines-end store line) base)))
                  (unless (> (- end start) *max-tokenized-line*)
                    (multiple-value-bind (line-tokens next)
                        (funcall function text start end base state)
                      (setf tokens (nconc tokens line-tokens)
                            state next)))
                  (when (and (= (1+ line) (length states))
                             (< (1+ line) count))
                    (vector-push-extend state states))))
      (values tokens t))))

(define-lexer :lisp #'lisp-initial-state #'lex-lisp-line)
(define-lexer :elisp #'lisp-initial-state
  (lambda (text start end base state)
    (lex-lisp-line text start end base state :elisp)))
(define-lexer :scheme #'lisp-initial-state
  (lambda (text start end base state)
    (lex-lisp-line text start end base state :scheme)))
(define-lexer :markdown #'markdown-initial-state #'lex-markdown-line)
