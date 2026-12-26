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
           #:lex-text
           #:define-token-kind
           #:token-kind-p
           #:token-kind-parent
           #:token-kind-documentation
           #:token-kind-chain
           #:token-kinds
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

The kinds of token that lexers give are named by DEFINE-TOKEN-KIND, each
with the kind it is a kind of, as :LIFETIME of a language may be one of
:KEYWORD. A theme colors the kinds it knows, and one that does not know
a kind has it colored as the kind it is a kind of, so that a lexer of an
extension needs no colors of its own.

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

(defun lex-text (lexer text)
  "Return the tokens of the whole of TEXT as LEXER reads it, as (START END
KIND) of places of TEXT, for a text that is not in a buffer."
  (let ((state (funcall (lexer-initial-state lexer)))
        (function (lexer-lex-line lexer))
        (tokens '())
        (start 0))
    (loop
      (let ((end (or (position #\Newline text :start start)
                     (length text))))
        (unless (> (- end start) *max-tokenized-line*)
          (multiple-value-bind (found next)
              (funcall function text start end 0 state)
            (setf tokens (nconc tokens found)
                  state next)))
        (when (>= end (length text))
          (return tokens))
        (setf start (1+ end))))))

;;; Kinds of token

(defvar *token-kinds* (make-hash-table :test 'eq)
  "The kinds of token there are, by name, each a list of the kind it is a
kind of, or NIL, what it is, and the number it was made as.")

(defvar *token-kind-count* 0
  "How many kinds of token were made, to give each its number.")

(defun define-token-kind (kind &key parent (documentation ""))
  "Make KIND, a keyword, a kind of token, that is a kind of PARENT, a kind
of token that was made, or NIL for a kind that is of no other. Say what it
is in DOCUMENTATION. A kind that is made again keeps its place in the
order. What it did is undone when an extension that made it is switched
off. Return KIND."
  (check-type kind keyword)
  (when (and parent (not (token-kind-p parent)))
    (error "There is no kind of token ~S to be the parent of ~S."
           parent kind))
  (when (eq kind parent)
    (error "The kind of token ~S cannot be a kind of itself." kind))
  (when (and parent (member kind (token-kind-chain parent)))
    (error "~S cannot be a kind of ~S, which is a kind of it." kind parent))
  (let ((old (gethash kind *token-kinds*)))
    (record-undo (lambda ()
                   (if old
                       (setf (gethash kind *token-kinds*) old)
                       (remhash kind *token-kinds*))))
    (setf (gethash kind *token-kinds*)
          (list parent documentation
                (if old (third old) (incf *token-kind-count*)))))
  kind)

(defun token-kind-p (kind)
  "True when KIND is a kind of token that was made."
  (and (gethash kind *token-kinds*) t))

(defun token-kind-parent (kind)
  "Return the kind of token that KIND is a kind of, or NIL."
  (first (gethash kind *token-kinds*)))

(defun token-kind-documentation (kind)
  "Return what the kind of token KIND is, as text, or NIL when there is
no such kind."
  (second (gethash kind *token-kinds*)))

(defun token-kind-chain (kind)
  "Return KIND and the kinds it is a kind of, KIND first and the most
general last. A kind that was not made has only itself."
  (loop :for each := kind :then (token-kind-parent each)
        :while each
        :collect each
        :until (null (gethash each *token-kinds*))))

(defun token-kinds ()
  "Return the kinds of token there are, in the order they were made."
  (let ((kinds '()))
    (maphash (lambda (kind entry) (push (cons kind (third entry)) kinds))
             *token-kinds*)
    (mapcar #'car (sort kinds #'< :key #'cdr))))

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


;;; The kinds that the lexers of yogi give

(define-token-kind :comment :documentation "A comment.")
(define-token-kind :string :documentation "A text in quotes.")
(define-token-kind :number :documentation "A number.")
(define-token-kind :constant :documentation "A name of a value that is
fixed.")
(define-token-kind :keyword :documentation "A word of the language, or a
keyword of Lisp.")
(define-token-kind :function :documentation "A name that is called or
defined as a function.")
(define-token-kind :type :documentation "A name of a type or a class.")
(define-token-kind :operator :documentation "A sign that works on values.")
(define-token-kind :punctuation :documentation "A sign that sets the text
apart, such as a bracket or a quote.")
(define-token-kind :preprocessor :documentation "A line or a sign that
is read before the language.")
(define-token-kind :namespace :parent :type :documentation "A name of a
package or a module.")

(define-token-kind :character :parent :string
  :documentation "A character written out, as #\\a of Lisp.")
(define-token-kind :quote :parent :punctuation
  :documentation "A sign of Lisp that quotes: ' ` , and ,@.")
(define-token-kind :reader :parent :punctuation
  :documentation "A sign of Lisp that the reader takes: #' and the like.")
(define-token-kind :uninterned :parent :keyword
  :documentation "A symbol of Lisp that has no package, as #:name.")
(define-token-kind :lambda-keyword :parent :keyword
  :documentation "A word of a lambda list, as &optional.")
(define-token-kind :special :parent :keyword
  :documentation "A form of Lisp that is no function or macro.")
(define-token-kind :definer :parent :keyword
  :documentation "The word that starts a definition, as defun.")
(define-token-kind :defined :parent :function
  :documentation "The name that a definition makes.")
(define-token-kind :package-keyword :parent :namespace
  :documentation "A package, as in package:name.")
(define-token-kind :feature-test :parent :preprocessor
  :documentation "A sign of Lisp that reads by a feature, as #+ and #-.")

(define-token-kind :heading :documentation "A heading of a text of
Markdown.")
(define-token-kind :strong :documentation "Text that is strong.")
(define-token-kind :emphasis :documentation "Text that is emphasized.")
(define-token-kind :code :documentation "Code in a text of Markdown.")
(define-token-kind :markup :documentation "A sign of Markdown.")
(define-token-kind :fence :parent :markup
  :documentation "The line that opens or closes a block of code.")
(define-token-kind :link :documentation "The text of a link.")
(define-token-kind :url :parent :link
  :documentation "The address of a link.")
