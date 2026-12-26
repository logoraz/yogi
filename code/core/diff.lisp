(defpackage :yogi/core/diff
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:notify-buffers
                #:register-buffer)
  (:import-from :yogi/core/files
                #:join-path
                #:not-text-file
                #:read-text-file)
  (:import-from :yogi/core/highlight
                #:find-lexer
                #:lex-text)
  (:import-from :yogi/core/mode
                #:path-lexer-name)
  (:import-from :yogi/core/yogit
                #:change-commit
                #:change-from
                #:change-group
                #:change-path
                #:run-git)
  (:export #:diff-row
           #:make-diff-row
           #:diff-row-kind
           #:diff-row-left-number
           #:diff-row-left-text
           #:diff-row-right-number
           #:diff-row-right-text
           #:parse-diff
           #:change-diff
           #:diff-buffer
           #:diff-buffer-root
           #:diff-buffer-change
           #:diff-buffer-path
           #:diff-buffer-rows
           #:diff-buffer-left-title
           #:diff-buffer-right-title
           #:open-diff-buffer
           #:diff-row-target-line
           #:diff-side-tokens)
  (:documentation "The difference between two versions of a file, laid out
to be read side by side, as the source control view of VS Code shows it.

A DIFF-ROW is one line of that, with what the old file has on the left
and the new on the right. Rows are :CONTEXT when both sides have the line,
:CHANGED when a line was replaced, :REMOVED when only the left has one, and
:ADDED when only the right has one; a :NOTE row says something in place of
lines, as a file that is not text must. The rows are read from what git
diff prints, with so much context that all of the file is in it.

A DIFF-BUFFER holds the rows of one change of Yogit: a staged change is
what the index has against HEAD, an unstaged one is what the working tree
has against the index, and a file that git does not know yet is all
added. It is a buffer of its own, in the list of the open buffers, and
the file that it is of is a buffer of its own too."))

(in-package :yogi/core/diff)

;;; Code:

(defstruct (diff-row (:copier nil))
  "One line of a side by side difference. KIND is :CONTEXT, :CHANGED,
:REMOVED, :ADDED or :NOTE. The numbers are those of the line in the old
file, on the left, and in the new one, on the right, and NIL where a side
has no line. For a :NOTE the text is on the left."
  (kind :context :type (member :context :changed :removed :added :note)
        :read-only t)
  (left-number nil :read-only t)
  (left-text nil :read-only t)
  (right-number nil :read-only t)
  (right-text nil :read-only t))

(defun lines-of (text)
  "Return the lines of TEXT, which has no line break at its end, as a
list of strings, with no empty last line for the break that ends it."
  (let ((lines (loop :with start := 0
                     :for end := (position #\Newline text :start start)
                     :collect (subseq text start end)
                     :while end
                     :do (setf start (1+ end)))))
    (if (and lines (string= "" (car (last lines))))
        (butlast lines)
        lines)))

(defun note-rows (text)
  "Return the rows for a file that cannot be shown as lines, saying TEXT."
  (list (make-diff-row :kind :note :left-text text)))

(defun hunk-numbers (line)
  "Return the number of the first line of the old file and of the new one
that the hunk header LINE, as @@ -3,7 +3,8 @@, says."
  (let* ((minus (position #\- line))
         (plus (and minus (position #\+ line :start minus))))
    (values (or (and minus (parse-integer line :start (1+ minus)
                                               :junk-allowed t))
                1)
            (or (and plus (parse-integer line :start (1+ plus)
                                              :junk-allowed t))
                1))))

(defun pair-rows (removed added)
  "Return the rows for the lines REMOVED and ADDED of one run of changes,
each a list of (NUMBER . TEXT), in order: the lines that have a partner on
the other side are :CHANGED, the others :REMOVED or :ADDED."
  (loop :while (or removed added)
        :collect (let ((old (pop removed))
                       (new (pop added)))
                   (make-diff-row
                    :kind (cond ((and old new) :changed)
                                (old :removed)
                                (t :added))
                    :left-number (car old) :left-text (cdr old)
                    :right-number (car new) :right-text (cdr new)))))

(defun parse-diff (text)
  "Return the rows that TEXT, what git diff printed with all of the file
as context, makes. A file that git calls binary is one :NOTE row, and so
is a difference of a conflict, which git prints in a way that is not
read here. A diff with no lines in it has no rows."
  (let ((rows '()) (removed '()) (added '())
        (left 0) (right 0) (started nil))
    (flet ((flush ()
             (when (or removed added)
               (dolist (row (pair-rows (nreverse removed) (nreverse added)))
                 (push row rows))
               (setf removed '() added '()))))
      (dolist (line (lines-of text))
        (cond
          ((and (not started) (or (search "Binary files" line)
                                  (search "GIT binary patch" line)))
           (return-from parse-diff (note-rows "Binary file not shown")))
          ((and (>= (length line) 3) (string= "@@@" line :end2 3))
           (return-from parse-diff
             (note-rows "A conflict. Resolve it in the file")))
          ((and (>= (length line) 2) (string= "@@" line :end2 2))
           (flush)
           (setf started t)
           (multiple-value-setq (left right) (hunk-numbers line)))
          ((not started))
          ((zerop (length line)))
          (t
           (let ((rest (subseq line 1)))
             (case (char line 0)
               (#\Space
                (flush)
                (push (make-diff-row :kind :context
                                     :left-number left :left-text rest
                                     :right-number right :right-text rest)
                      rows)
                (incf left)
                (incf right))
               (#\- (push (cons left rest) removed)
                (incf left))
               (#\+ (push (cons right rest) added)
                (incf right)))))))
      (flush))
    (nreverse rows)))

(defun added-rows (path)
  "Return the rows of the file at PATH as all added, or a note when it is
not text or cannot be read."
  (handler-case
      (loop :for line :in (lines-of (read-text-file path))
            :for number :from 1
            :collect (make-diff-row :kind :added
                                    :right-number number
                                    :right-text line))
    (not-text-file ()
      (note-rows "Binary file not shown"))
    (error ()
      (note-rows "The file cannot be read"))))

(defparameter *empty-tree* "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
  "What git calls the tree that has nothing in it, which a first commit is
the difference to.")

(defun short-hash (hash)
  "Return the first seven characters of HASH."
  (subseq hash 0 (min 7 (length hash))))

(defun commit-parent (root hash)
  "Return the first parent of the commit HASH in the repository at ROOT,
or NIL for the first commit of a history."
  (multiple-value-bind (output errors code)
      (run-git root "rev-parse" "--verify" "--quiet"
               (concatenate 'string hash "^"))
    (declare (ignore errors))
    (and (eql code 0)
         (let ((parent (string-trim '(#\Newline #\Space) output)))
           (and (plusp (length parent)) parent)))))

(defun change-diff (root change)
  "Return the rows of the difference that CHANGE of the repository at
ROOT is, and the words that tell the old and the new side: :STAGED is HEAD
against the index, :UNSTAGED the index against the working tree,
:UNTRACKED a file that is all new, and :COMMIT a file as the commit that
CHANGE says made it, against what its first parent had."
  (let ((paths (remove nil (list (change-from change)
                                 (change-path change)))))
    (ecase (change-group change)
      (:untracked
       (values (added-rows (join-path root (change-path change)))
               nil "Untracked"))
      (:commit
       (let* ((hash (change-commit change))
              (parent (commit-parent root hash)))
         (values (parse-diff (apply #'run-git root "diff" "--no-color"
                                    "--no-ext-diff" "-M" "-U1000000"
                                    (or parent *empty-tree*) hash "--"
                                    paths))
                 (if parent (short-hash parent) "Empty")
                 (short-hash hash))))
      (:staged
       (values (parse-diff (apply #'run-git root "diff" "--cached"
                                  "--no-color" "--no-ext-diff" "-M"
                                  "-U1000000" "--" paths))
               "HEAD" "Index"))
      (:unstaged
       (values (parse-diff (apply #'run-git root "diff" "--no-color"
                                  "--no-ext-diff" "-U1000000" "--" paths))
               "Index" "Working Tree")))))

(defclass diff-buffer (buffer)
  ((root :initarg :root :reader diff-buffer-root
         :documentation "The root of the repository.")
   (change :initarg :change :accessor diff-buffer-change
           :documentation "The CHANGE of Yogit that this is the difference
of.")
   (rows :initform '() :accessor diff-buffer-rows
         :documentation "The DIFF-ROWs, in order.")
   (left-title :initform nil :accessor diff-buffer-left-title
               :documentation "What the left side is, as HEAD, or NIL.")
   (right-title :initform nil :accessor diff-buffer-right-title
                :documentation "What the right side is, as Working Tree."))
  (:documentation "The side by side difference of a change, read only."))

(defmethod buffer-kind ((buffer diff-buffer))
  :diff)

(defun diff-buffer-path (buffer)
  "Return the path of the file that the diff BUFFER is of, in the working
tree."
  (join-path (diff-buffer-root buffer)
             (change-path (diff-buffer-change buffer))))

(defmethod buffer-label ((buffer diff-buffer))
  (format nil "~A (~A)" (change-path (diff-buffer-change buffer))
          (or (diff-buffer-right-title buffer) "Diff")))

(defun file-name-of (path)
  "Return the last part of PATH, a string with slashes."
  (let ((slash (position #\/ path :from-end t)))
    (if slash (subseq path (1+ slash)) path)))

(defun find-diff-buffer (root change)
  "Return the open diff buffer of CHANGE of the repository at ROOT, or
NIL: the one of the same file and the same group."
  (find-if (lambda (buffer)
             (and (typep buffer 'diff-buffer)
                  (equal root (diff-buffer-root buffer))
                  (equal (change-path change)
                         (change-path (diff-buffer-change buffer)))
                  (eq (change-group change)
                      (change-group (diff-buffer-change buffer)))
                  (equal (change-commit change)
                         (change-commit (diff-buffer-change buffer)))))
           *buffers*))

(defun open-diff-buffer (root change)
  "Return the diff buffer of CHANGE of the repository at ROOT, with its
rows read again from git, and true when the buffer is new, in which case
it was added to the open buffers."
  (let ((buffer (find-diff-buffer root change)))
    (multiple-value-bind (rows left right) (change-diff root change)
      (cond (buffer
             (setf (diff-buffer-change buffer) change
                   (diff-buffer-rows buffer) rows
                   (diff-buffer-left-title buffer) left
                   (diff-buffer-right-title buffer) right)
             (notify-buffers)
             (values buffer nil))
            (t
             (let ((new (make-instance
                         'diff-buffer
                         :name (format nil "~A (~A)"
                                       (file-name-of (change-path change))
                                       right)
                         :root root :change change)))
               (setf (diff-buffer-rows new) rows
                     (diff-buffer-left-title new) left
                     (diff-buffer-right-title new) right)
               (register-buffer new)
               (values new t)))))))

(defun diff-row-target-line (rows index)
  "Return the line of the new file to go to for the row at INDEX of ROWS:
its own on the right, or else that of the next row that has one, or else
the last that there is. NIL when no row has a number on the right."
  (let ((rows (coerce rows 'vector)))
    (or (loop :for at :from index :below (length rows)
              :for number := (diff-row-right-number (aref rows at))
              :when number :return number)
        (loop :for at :from (min index (1- (length rows))) :downto 0
              :for number := (diff-row-right-number (aref rows at))
              :when number :return number))))

(defun diff-side-tokens (path rows side lines prefix)
  "Return the tokens that color one SIDE, :LEFT or :RIGHT, of ROWS, the
difference of the file at PATH, as (START END KIND) of places of the text
of LINES, the line that each row has on that side, where the code of a
line that has some comes after its first PREFIX characters. The lexer is
the one the type of PATH has, and the code of the side is read as one text,
so that what runs over lines is kept. Return NIL for a file that no lexer
reads."
  (let* ((name (path-lexer-name path))
         (lexer (and name (find-lexer name))))
    (when lexer
      (let ((codes '()) (starts '()) (code-starts '()) (shown 0) (read 0))
        (loop :for row :in rows
              :for line :in lines
              :for number := (if (eq side :left)
                                 (diff-row-left-number row)
                                 (diff-row-right-number row))
              :for text := (if (eq side :left)
                               (diff-row-left-text row)
                               (diff-row-right-text row))
              :for code := (if (and number text (> (length line) prefix))
                               (subseq line prefix)
                               "")
              :do (push shown starts)
                  (push read code-starts)
                  (push code codes)
                  (incf shown (1+ (length line)))
                  (incf read (1+ (length code))))
        (setf starts (nreverse starts)
              code-starts (nreverse code-starts)
              codes (nreverse codes))
        (let ((tokens '())
              (index 0)
              (count (length codes)))
          (loop :for (from to kind)
                  :in (lex-text lexer
                                (format nil "~{~A~^~%~}" codes))
                :do (loop :while (and (< (1+ index) count)
                                      (>= from (nth (1+ index)
                                                    code-starts)))
                          :do (incf index))
                    (loop :for i :from index :below count
                          :for line-start := (nth i code-starts)
                          :for line-end := (+ line-start
                                              (length (nth i codes)))
                          :while (< line-start to)
                          :do (let ((a (max from line-start))
                                    (b (min to line-end)))
                                (when (< a b)
                                  (push (list (+ (nth i starts) prefix
                                                 (- a line-start))
                                              (+ (nth i starts) prefix
                                                 (- b line-start))
                                              kind)
                                        tokens)))))
          (nreverse tokens))))))
