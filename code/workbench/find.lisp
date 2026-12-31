(defpackage :yogi/workbench/find
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-string
                #:buffer-version
                #:editor-point)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/find
                #:*find-limit*
                #:find-matches
                #:match-end
                #:match-index-at
                #:match-index-before
                #:match-index-from
                #:match-replacement
                #:match-start
                #:replace-matches)
  (:import-from :yogi/core/kill
                #:current-kill
                #:kill-new)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap
                #:modifier-key-p
                #:run-key)
  (:import-from :yogi/core/regex
                #:make-matcher
                #:regex-error)
  (:import-from :yogi/workbench/editor
                #:editor-of
                #:editor-state
                #:place-point
                #:select-offsets
                #:selection-offsets)
  (:import-from :yogi/workbench/pane
                #:focus-entries
                #:pane-buffer
                #:pane-find
                #:pane-frame)
  (:import-from :yogi/workbench/frame
                #:say
                #:frame-active)
  (:export #:finding
           #:finding-open-p
           #:find-open-p
           #:pane-finding
           #:finding-query
           #:finding-matches
           #:finding-index
           #:finding-replace-p
           #:open-find-panel
           #:close-find-panel
           #:find-field
           #:find-focused
           #:focus-find-field
           #:show-find
           #:mark-matches
           #:find-editor
           #:open-find
           #:close-find
           #:find-step
           #:find-typed
           #:find-replace-one
           #:find-replace-all
           #:find-key
           #:apply-find-setting
           #:field-edit
           #:text-edit
           #:note-field-change
           #:sync-field-history
           #:history-step
           #:*find-history*
           #:*replace-history*
           #:find-field-position
           #:find-field-selection
           #:set-find-field
           #:count-text)
  (:documentation "Finding text in the text of a pane, as the find bar of
a code editor does, whatever draws the bar.

C-s opens it at the bottom of the pane, and C-r does too, to look
backward; the Find entry takes what is looked for, and the first match
from the cursor is selected as it is typed. Enter and C-s go to the next
match and Shift+Enter and C-r to the one before, round the end of the
text. The case may matter, M-c, the match may have to be a whole word,
M-w, and the query may be a regular expression, M-r, as in the search of
the sidebar, which has the same matcher. The bar says which match it is
at, as 3 of 12, and every match is shown. M-% opens a Replace entry
too, where Enter replaces the match that is selected and goes on to the
next, and C-M-Return replaces them all, as one change. Escape or C-g
closes the bar, with the cursor where the last match was.

The state is in the pane, as FINDING. What a toolkit has to do is the
generics here: OPEN-FIND-PANEL, CLOSE-FIND-PANEL, FIND-FIELD,
FIND-FOCUSED, FOCUS-FIND-FIELD, SHOW-FIND and MARK-MATCHES."))

(in-package :yogi/workbench/find)


;;; Code:

(define-setting :find-match-case nil
  :type 'boolean
  :documentation "True when the find bar tells capitals from small
letters.")

(define-setting :find-whole-word nil
  :type 'boolean
  :documentation "True when the find bar only takes whole words.")

(define-setting :find-regex nil
  :type 'boolean
  :documentation "True when the find bar reads its query as a regular
expression.")

(define-keymap :find-panel
  "Keys in the find bar of a pane. The context is the view of the pane.")

(defstruct (entry-history (:copier nil))
  "What undo knows of one entry of the find bar: its TEXT as last seen,
the texts it had before, UNDO, and after, REDO, newest first, and TYPING,
true while the last change was one more character at the end."
  (text "") (undo '()) (redo '()) (typing nil))

(defvar *find-history* '()
  "What was looked for, newest first, for Up and Down in the Find entry.")

(defvar *replace-history* '()
  "What was put in, newest first, for Up and Down in the Replace entry.")

(defconstant +history-limit+ 100
  "How many queries the history of an entry keeps.")

(defstruct (finding (:copier nil))
  "What the pane knows of its find: whether the bar is OPEN-P, what is
looked for, QUERY, and the text that replaces it. The MATCHES are the
places of the query in the text, a vector of (START . END), found for the
STAMP, which says which text and which query they are of, and INDEX is the
one that is selected, or NIL. ORIGIN is where the typing of a query goes
on from, BACKWARD is true when the last step looked back, REPLACE-P when
the bar has the replace entry, MATCHER is what was looked for with,
PROBLEM says why the query is not good, or is NIL, and MARKS, a property
list of :FIND and :REPLACE, says where the mark is in each entry, or NIL;
LASTS says what was last made of each entry, as (TEXT POSITION MARK),
HISTORIES is the undo of each, and BROWSING says, for each, where Up and
Down are in the history, as (INDEX . TEXT BEFORE), or NIL."
  (open-p nil) (query "") (matches (vector)) (stamp nil) (index nil)
  (origin 0) (backward nil) (replace-p nil) (matcher nil) (problem nil)
  (marks (list :find nil :replace nil))
  (lasts (list :find nil :replace nil))
  (histories (list :find (make-entry-history) :replace (make-entry-history)))
  (browsing (list :find nil :replace nil)))


;;; What a toolkit draws

(defgeneric open-find-panel (view text replace-p)
  (:documentation "Show the find bar in the pane VIEW, with TEXT in its
Find entry, selected, and the focus there. The Replace entry is shown too
when REPLACE-P."))

(defgeneric close-find-panel (view)
  (:documentation "Take the find bar away from the pane VIEW."))

(defgeneric find-field (view which)
  (:documentation "Return what is typed in the entry WHICH of the find bar
of VIEW, :FIND or :REPLACE."))

(defgeneric find-focused (view)
  (:documentation "Return :FIND or :REPLACE for the entry of the find bar
of VIEW that has the focus, and NIL when none has."))

(defgeneric focus-find-field (view which)
  (:documentation "Give the focus to the entry WHICH, :FIND or :REPLACE,
of the find bar of VIEW, showing the Replace entry when it is that."))

(defgeneric find-field-position (view which)
  (:documentation "Return where the cursor is in the entry WHICH of the
find bar of VIEW, as a count of characters."))

(defgeneric find-field-selection (view which)
  (:documentation "Return the start and the end of what is selected in
the entry WHICH of the find bar of VIEW, or NIL when nothing is."))

(defgeneric set-find-field (view which text position mark)
  (:documentation "Make TEXT what the entry WHICH of the find bar of VIEW
holds, when it is not so already, with the cursor at POSITION, and the
text between MARK and POSITION selected when MARK is not NIL."))

(defgeneric show-find (view text problem-p)
  (:documentation "Have the find bar of VIEW say TEXT as the count of the
matches, in the color of an error when PROBLEM-P, and show the toggles of
the case, of the whole words and of the regular expression as the
settings have them."))

(defgeneric mark-matches (editor matches index)
  (:documentation "Show where MATCHES, a vector of (START . END), are in
EDITOR, the one at INDEX as the current one, or none when the vector is
empty. What was shown before goes."))


;;; Emacs keys in the entries

(defun word-char-p (char)
  "True when CHAR is part of a word."
  (alphanumericp char))

(defun word-end (text position)
  "Return where the word after POSITION in TEXT ends."
  (let* ((length (length text))
         (start (or (position-if #'word-char-p text :start position)
                    length)))
    (or (position-if-not #'word-char-p text :start start) length)))

(defun word-start (text position)
  "Return where the word before POSITION in TEXT begins."
  (let* ((end (let ((last (position-if #'word-char-p text
                                       :end position :from-end t)))
                (if last (1+ last) 0)))
         (before (position-if-not #'word-char-p text
                                  :end end :from-end t)))
    (if before (1+ before) 0)))

(defun field-edit (text position action)
  "Return the text and the cursor that ACTION makes of TEXT with the
cursor at POSITION, as Emacs does: :FORWARD-CHAR, :BACKWARD-CHAR,
:LINE-START, :LINE-END, :FORWARD-WORD, :BACKWARD-WORD, :DELETE-CHAR,
:KILL-LINE, :KILL-WORD and :BACKWARD-KILL-WORD. A kill gives a third
value, the text it took out."
  (let* ((length (length text))
         (position (max 0 (min position length))))
    (flet ((cut (start end)
             (values (concatenate 'string (subseq text 0 start)
                                  (subseq text end))
                     start
                     (subseq text start end))))
      (ecase action
        (:forward-char (values text (min length (1+ position))))
        (:backward-char (values text (max 0 (1- position))))
        (:line-start (values text 0))
        (:line-end (values text length))
        (:forward-word (values text (word-end text position)))
        (:backward-word (values text (word-start text position)))
        (:delete-char (if (< position length)
                          (values-list (subseq (multiple-value-list
                                                (cut position (1+ position)))
                                               0 2))
                          (values text position)))
        (:kill-line (cut position length))
        (:kill-word (cut position (word-end text position)))
        (:backward-kill-word (cut (word-start text position) position))))))

(defun text-edit (text position action)
  "Return what FIELD-EDIT returns for TEXT, which may have several lines:
the same, but :LINE-START, :LINE-END and :KILL-LINE stay on the line of
POSITION, and :KILL-LINE at the end of a line takes the newline."
  (let* ((position (max 0 (min position (length text))))
         (start (let ((newline (position #\Newline text :end position
                                                         :from-end t)))
                  (if newline (1+ newline) 0)))
         (end (or (position #\Newline text :start position)
                  (length text))))
    (case action
      (:line-start (values text start))
      (:line-end (values text end))
      (:kill-line
       (let ((to (if (and (= position end) (< end (length text)))
                     (1+ end)
                     end)))
         (values (concatenate 'string (subseq text 0 position)
                              (subseq text to))
                 position
                 (subseq text position to))))
      (t (field-edit text position action)))))

(defun region-of (view which position)
  "Return the start and the end of the region of the entry WHICH of
VIEW, between the mark and POSITION, or the text selected with the
pointer, or NIL when there is none."
  (let ((mark (getf (finding-marks (pane-finding view)) which)))
    (if mark
        (values (min mark position) (max mark position))
        (find-field-selection view which))))

(defun entry-history-of (view which)
  "Return the undo history of the entry WHICH of VIEW."
  (getf (finding-histories (pane-finding view)) which))

(defun entry-position (view which text)
  "Return where the cursor is in the entry WHICH of VIEW, that holds
TEXT. While the region of the mark is selected, it is what this said it
was when it made it, as the toolkit may put the cursor at either end."
  (let ((last (getf (finding-lasts (pane-finding view)) which))
        (position (find-field-position view which)))
    (if (and last (string= (first last) text) (third last))
        (multiple-value-bind (start end) (find-field-selection view which)
          (if (and start
                   (= start (min (second last) (third last)))
                   (= end (max (second last) (third last))))
              (second last)
              position))
        position)))

(defun sync-field-history (view)
  "Have the undo of both entries of VIEW start from what they hold."
  (dolist (which '(:find :replace))
    (setf (entry-history-text (entry-history-of view which))
          (find-field view which)
          (entry-history-undo (entry-history-of view which)) '()
          (entry-history-redo (entry-history-of view which)) '()
          (entry-history-typing (entry-history-of view which)) nil
          (getf (finding-browsing (pane-finding view)) which) nil
          (getf (finding-marks (pane-finding view)) which) nil)))

(defun note-field-change (view which)
  "Note that the text of the entry WHICH of VIEW was changed, by typing
or by a key, for its undo. A run of characters typed at the end is one
step. What was typed ends the walk through the history."
  (let* ((history (entry-history-of view which))
         (text (find-field view which))
         (before (entry-history-text history)))
    (unless (string= text before)
      (let ((typing (and (= (length text) (1+ (length before)))
                         (string= before text :end2 (length before)))))
        (unless (and typing (entry-history-typing history))
          (push before (entry-history-undo history)))
        (setf (entry-history-typing history) typing
              (entry-history-redo history) '()
              (entry-history-text history) text
              (getf (finding-browsing (pane-finding view)) which) nil)))))

(defun push-history (string history-variable)
  "Put STRING first in the history in HISTORY-VARIABLE, once."
  (when (plusp (length string))
    (let ((list (cons string (remove string (symbol-value history-variable)
                                     :test #'string=))))
      (setf (symbol-value history-variable)
            (if (> (length list) +history-limit+)
                (subseq list 0 +history-limit+)
                list)))))

(defun remember-queries (view)
  "Put what the entries of VIEW hold in their histories."
  (push-history (find-field view :find) '*find-history*)
  (when (finding-replace-p (pane-finding view))
    (push-history (find-field view :replace) '*replace-history*)))

(defun history-step (view older)
  "Put in the entry that has the focus in VIEW the text before it in its
history, or the one after it when not OLDER, as the Up and Down keys of a
terminal do, and give back what was typed when the end is passed.
Return true."
  (let ((which (find-focused view)))
    (when which
      (let* ((state (pane-finding view))
             (list (symbol-value (if (eq which :find)
                                     '*find-history*
                                     '*replace-history*)))
             (cell (getf (finding-browsing state) which))
             (text (find-field view which))
             (new nil))
        (when list
          (cond
            (older
             (let ((index (if cell (min (1+ (car cell)) (1- (length list)))
                              0)))
               (setf (getf (finding-browsing state) which)
                     (cons index (if cell (cdr cell) text))
                     new (nth index list))))
            (cell
             (let ((index (1- (car cell))))
               (if (minusp index)
                   (setf new (cdr cell)
                         (getf (finding-browsing state) which) nil)
                   (setf (getf (finding-browsing state) which)
                         (cons index (cdr cell))
                         new (nth index list))))))
          (when new
            (setf (entry-history-text (entry-history-of view which)) new)
            (set-find-field view which new (length new) nil)
            (let ((history (entry-history-of view which)))
              (setf (entry-history-typing history) nil))
            (setf (getf (finding-lasts state) which) nil)
            (when (eq which :find)
              (find-typed view))))))
    t))

(defun edit-find-entry (view action)
  "Do the Emacs key ACTION in the entry of the find bar of VIEW that has
the focus: one that field-edit does, or :SET-MARK, :KILL-REGION, :YANK,
:CANCEL-MARK, :UNDO and :REDO. Kills go on the kill ring. Return true."
  (let ((which (find-focused view))
        (state (pane-finding view)))
    (when which
      (let* ((text (find-field view which))
             (position (entry-position view which text))
             (history (entry-history-of view which))
             (mark (getf (finding-marks state) which))
             (new text) (new-position position) (new-mark mark))
        (case action
          (:set-mark (setf new-mark position))
          (:kill-region
           (multiple-value-bind (start end) (region-of view which position)
             (when (and start (< start end))
               (kill-new (subseq text start end))
               (setf new (concatenate 'string (subseq text 0 start)
                                      (subseq text end))
                     new-position start)))
           (setf new-mark nil))
          (:yank
           (let ((kill (current-kill 0)))
             (when kill
               (setf new (concatenate 'string (subseq text 0 position)
                                      kill (subseq text position))
                     new-position (+ position (length kill)))))
           (setf new-mark nil))
          (:cancel-mark (setf new-mark nil))
          (:undo
           (when (entry-history-undo history)
             (push text (entry-history-redo history))
             (setf new (pop (entry-history-undo history))
                   new-position (length new)
                   (entry-history-text history) new
                   (entry-history-typing history) nil)
             (setf new-mark nil)))
          (:redo
           (when (entry-history-redo history)
             (push text (entry-history-undo history))
             (setf new (pop (entry-history-redo history))
                   new-position (length new)
                   (entry-history-text history) new
                   (entry-history-typing history) nil)
             (setf new-mark nil)))
          (t
           (multiple-value-bind (edited at killed)
               (field-edit text position action)
             (setf new edited new-position at)
             (cond (killed (kill-new killed) (setf new-mark nil))
                   ((not (string= edited text)) (setf new-mark nil))))))
        (setf (getf (finding-marks state) which) new-mark
              new-mark (and new-mark (min new-mark (length new)))
              (getf (finding-lasts state) which)
              (list new new-position new-mark))
        (set-find-field view which new new-position new-mark)))
    t))


;;; The state

(defun find-editor (view)
  "Return the widget that edits the text of VIEW when it has a text to
look in, else NIL."
  (and (member (buffer-kind (pane-buffer view)) '(:text :messages))
       (editor-of view)))

(defun pane-finding (view)
  "Return the find of the pane VIEW, made the first time."
  (or (pane-find view)
      (setf (pane-find view) (make-finding))))

(defun find-open-p (view)
  "True when the find bar of VIEW is shown."
  (let ((state (pane-find view)))
    (and state (finding-open-p state))))

(defun point-of (editor)
  "Return where the cursor of EDITOR is."
  (editor-point (editor-state editor)))

(defun selected-text (view editor)
  "Return the text that is selected in EDITOR, if it is on one line, or
NIL."
  (multiple-value-bind (start end) (selection-offsets editor)
    (and start (< start end) (< (- end start) 200)
         (let ((text (buffer-string (pane-buffer view) start end)))
           (and (not (find #\Newline text)) text)))))

(defun make-state-matcher (state)
  "Return what the query of STATE looks for, with the settings of the find
bar, or NIL for no query or a bad one, which STATE then says why of."
  (setf (finding-problem state) nil)
  (handler-case
      (make-matcher (finding-query state)
                    :case-sensitive (setting :find-match-case)
                    :whole-word (setting :find-whole-word)
                    :regex (setting :find-regex))
    (regex-error ()
      (setf (finding-problem state) "Not a regular expression")
      nil)))

(defun update-matches (view state)
  "Find the matches of the query of STATE in the text of VIEW again when
the text, the query or the settings are not what they were found for."
  (let* ((buffer (pane-buffer view))
         (stamp (list buffer (buffer-version buffer)
                      (finding-query state) (setting :find-match-case)
                      (setting :find-whole-word) (setting :find-regex))))
    (unless (equal stamp (finding-stamp state))
      (let ((matcher (make-state-matcher state)))
        (setf (finding-matcher state) matcher
              (finding-matches state) (find-matches buffer matcher)
              (finding-stamp state) stamp
              (finding-index state) nil)))))

(defun count-text (state)
  "Return what the bar says of the matches of STATE: which one is
selected of how many, or how many there are."
  (let ((count (length (finding-matches state))))
    (cond ((finding-problem state) (finding-problem state))
          ((zerop (length (finding-query state))) "")
          ((zerop count) "No results")
          ((finding-index state)
           (format nil "~:D of ~:D~:[~;+~]" (1+ (finding-index state))
                   count (>= count *find-limit*)))
          (t (format nil "~:D result~:P~:[~;+~]" count
                     (>= count *find-limit*))))))

(defun refresh-find (view state)
  "Have the bar and the text of VIEW show the matches of STATE."
  (let ((editor (find-editor view)))
    (show-find view (count-text state) (and (finding-problem state) t))
    (when editor
      (mark-matches editor (finding-matches state) (finding-index state)))))


;;; Going about

(defun go-to-match (view state index backward)
  "Select the match INDEX of STATE in the text of VIEW, with the cursor at
its start when BACKWARD and at its end else."
  (let* ((editor (find-editor view))
         (match (svref (finding-matches state) index)))
    (setf (finding-index state) index
          (finding-origin state) (match-start match)
          (finding-backward state) backward)
    (if backward
        (select-offsets editor (match-start match) (match-end match))
        (select-offsets editor (match-end match) (match-start match)))))

(defun here (editor backward)
  "Return where a step from the place of the cursor of EDITOR goes on
from: the end of the selection, or its start when BACKWARD, and the
cursor when nothing is selected."
  (multiple-value-bind (start end) (selection-offsets editor)
    (cond ((null start) (point-of editor))
          (backward start)
          (t end))))

(defun find-step (view backward)
  "Select the next match of the find of VIEW, or the one before when
BACKWARD, from the selection or the cursor, and go round the end of the
text when there is none after. Return true when there is one."
  (let ((state (pane-finding view))
        (editor (find-editor view)))
    (when editor
      (when (find-open-p view)
        (remember-queries view))
      (setf (finding-query state)
            (if (find-open-p view)
                (find-field view :find)
                (finding-query state)))
      (update-matches view state)
      (let* ((matches (finding-matches state))
             (index (and (plusp (length matches))
                         (if backward
                             (or (match-index-before
                                  matches (here editor t))
                                 (1- (length matches)))
                             (or (match-index-from
                                  matches (here editor nil))
                                 0)))))
        (when index
          (go-to-match view state index backward))
        (refresh-find view state)
        (and index t)))))

(defun find-typed (view)
  "The query was typed: find the matches again, and select the first from
where the find was begun, or from where the last match was."
  (let ((state (pane-finding view))
        (editor (find-editor view)))
    (when editor
      (setf (finding-query state) (find-field view :find))
      (update-matches view state)
      (let* ((matches (finding-matches state))
             (index (and (plusp (length matches))
                         (if (finding-backward state)
                             (or (match-index-before
                                  matches (1+ (finding-origin state)))
                                 (1- (length matches)))
                             (or (match-index-from
                                  matches (finding-origin state))
                                 0)))))
        (when index
          (go-to-match view state index (finding-backward state)))
        (refresh-find view state)))))


;;; Opening and closing

(defun open-find (view &key backward replace)
  "Show the find bar in VIEW, and look for what is selected in the text, if
it is on a line, else for what was looked for last, from the cursor, and
backward when BACKWARD. With REPLACE the bar has the replace entry. When it
is shown, REPLACE goes to the replace entry and else a step is made.
Return true when VIEW has a text."
  (let ((editor (find-editor view))
        (state (pane-finding view)))
    (cond
      ((null editor) nil)
      ((finding-open-p state)
       (if replace
           (progn (setf (finding-replace-p state) t)
                  (focus-find-field view :replace))
           (find-step view backward))
       t)
      (t
       (let ((seed (selected-text view editor)))
         (when seed
           (setf (finding-query state) seed))
         (setf (finding-open-p state) t
               (finding-replace-p state) replace
               (finding-backward state) backward
               (finding-origin state) (multiple-value-bind (start end)
                                          (selection-offsets editor)
                                        (declare (ignore end))
                                        (or start (point-of editor)))
               (finding-stamp state) nil)
         (open-find-panel view (finding-query state) replace)
         (sync-field-history view)
         (find-typed view)
         t)))))

(defun close-find (view)
  "Take the find bar away from VIEW and give the text the focus, with the
cursor where the last match was and nothing selected. Return true when it
was shown."
  (let ((state (pane-find view)))
    (when (and state (finding-open-p state))
      (remember-queries view)
      (setf (finding-open-p state) nil
            (finding-stamp state) nil)
      (let ((editor (find-editor view)))
        (close-find-panel view)
        (when editor
          (mark-matches editor (vector) nil)
          (multiple-value-bind (start end) (selection-offsets editor)
            (when start
              (place-point editor (if (finding-backward state)
                                      start
                                      end))))))
      (focus-entries view)
      t)))


;;; Replacing

(defun replacement-text (view)
  "Return what the replace entry of VIEW holds."
  (find-field view :replace))

(defun find-replace-one (view)
  "Replace the match that is selected in VIEW, and select the next one.
When no match is selected, select the next one, as that is what the key
asks for first."
  (let ((state (pane-finding view))
        (editor (find-editor view)))
    (when editor
      (remember-queries view)
      (update-matches view state)
      (multiple-value-bind (start end) (selection-offsets editor)
        (let ((index (and start
                          (match-index-at (finding-matches state)
                                          start end))))
          (cond
            ((and index (finding-matcher state))
             (let* ((match (svref (finding-matches state) index))
                    (text (match-replacement (pane-buffer view)
                                             (finding-matcher state)
                                             match (replacement-text view))))
               (replace-matches (pane-buffer view) (finding-matcher state)
                                (list match) (replacement-text view))
               (place-point editor (+ (match-start match) (length text)))
               (find-step view nil)))
            (t (find-step view nil))))))))

(defun find-replace-all (view)
  "Replace every match in the text of VIEW, as one change, and say how
many."
  (let ((state (pane-finding view))
        (editor (find-editor view)))
    (when editor
      (remember-queries view)
      (setf (finding-query state) (find-field view :find))
      (update-matches view state)
      (let ((count (if (finding-matcher state)
                       (replace-matches (pane-buffer view)
                                        (finding-matcher state)
                                        (finding-matches state)
                                        (replacement-text view))
                       0)))
        (update-matches view state)
        (refresh-find view state)
        (let ((frame (pane-frame view)))
          (when frame
            (say frame (if (zerop count)
                           "No results"
                           (format nil "Replaced ~:D ~:[matches~;match~]"
                                   count (= count 1))))))
        count))))


;;; Keys and commands

(defun find-key (view keyval state)
  "Do what the key KEYVAL does in the find bar of VIEW, as the
:FIND-PANEL keymap has it, when one of its entries has the focus. Return
true when it did."
  (and (find-open-p view)
       (not (modifier-key-p keyval))
       (find-focused view)
       (run-key :find-panel keyval state view)))

(define-command :find-forward (frame)
  "Look for text in the text of the active pane, from the cursor, with
the find bar, which goes to the next match when it is there."
  (if (open-find (frame-active frame))
      t
      (progn (say frame "No text here") t)))

(define-command :find-backward (frame)
  "Look for text in the text of the active pane, backward from the
cursor, with the find bar, which goes to the match before when it is
there."
  (if (open-find (frame-active frame) :backward t)
      t
      (progn (say frame "No text here") t)))

(define-command :find-replace (frame)
  "Look for text in the text of the active pane, and replace it, with the
find bar and its replace entry."
  (if (open-find (frame-active frame) :replace t)
      t
      (progn (say frame "No text here") t)))

(define-command :find-next (view)
  "Select the next match."
  (find-step view nil)
  t)

(define-command :find-previous (view)
  "Select the match before."
  (find-step view t)
  t)

(define-command :find-accept (view)
  "Select the next match from the Find entry, and replace the selected
one and go on from the Replace entry."
  (if (eq (find-focused view) :replace)
      (find-replace-one view)
      (find-step view nil))
  t)

(define-command :find-replace-all (view)
  "Replace every match."
  (find-replace-all view)
  t)

(define-command :find-other-entry (view)
  "Go between the Find entry and the Replace entry, when the latter is
there."
  (let ((state (pane-finding view)))
    (if (finding-replace-p state)
        (progn (focus-find-field view (if (eq (find-focused view) :find)
                                          :replace
                                          :find))
               t)
        :pass)))

(defun apply-find-setting (view name value)
  "Make the setting NAME, of the find bar, VALUE, and look again with it."
  (setf (setting name) (and value t))
  (let ((state (pane-finding view)))
    (setf (finding-stamp state) nil)
    (find-typed view)))

(defun toggle-find-setting (view name)
  "Turn the setting NAME around, and look again with it."
  (apply-find-setting view name (not (setting name))))

(define-command :find-toggle-case (view)
  "Make the case of letters count, or not, in the find bar."
  (toggle-find-setting view :find-match-case)
  t)

(define-command :find-toggle-word (view)
  "Take only whole words, or not, in the find bar."
  (toggle-find-setting view :find-whole-word)
  t)

(define-command :find-toggle-regex (view)
  "Read the query of the find bar as a regular expression, or not."
  (toggle-find-setting view :find-regex)
  t)

(defmacro define-field-keys (&rest specs)
  "Define the commands that edit the entries of the find bar, each as
(NAME KEYS ACTION), and bind them in the :FIND-PANEL keymap."
  `(progn
     ,@(loop for (name keys action) in specs
             collect `(define-command ,name (view)
                        ,(format nil "Do ~(~A~) in the entry of the find bar."
                                 action)
                        (edit-find-entry view ,action))
             collect `(bind-key :find-panel ,keys ,name))))

(define-field-keys
  (:find-field-forward-char "C-f" :forward-char)
  (:find-field-backward-char "C-b" :backward-char)
  (:find-field-line-start "C-a" :line-start)
  (:find-field-line-end "C-e" :line-end)
  (:find-field-forward-word "M-f" :forward-word)
  (:find-field-backward-word "M-b" :backward-word)
  (:find-field-delete-char "C-d" :delete-char)
  (:find-field-kill-line "C-k" :kill-line)
  (:find-field-kill-word "M-d" :kill-word)
  (:find-field-backward-kill-word "M-BackSpace" :backward-kill-word))

(define-field-keys
  (:find-field-undo "C-/" :undo)
  (:find-field-redo "C-?" :redo)
  (:find-field-set-mark "C-SPC" :set-mark)
  (:find-field-kill-region "C-w" :kill-region)
  (:find-field-yank "C-y" :yank))

(define-command :find-history-previous (view)
  "Put the query before this one in the entry, from what was looked for."
  (history-step view t))

(define-command :find-history-next (view)
  "Put the query after this one in the entry, or what was typed."
  (history-step view nil))

(bind-key :find-panel "Up" :find-history-previous)
(bind-key :find-panel "Down" :find-history-next)
(bind-key :find-panel "M-p" :find-history-previous)
(bind-key :find-panel "M-n" :find-history-next)

(define-command :find-cancel (view)
  "Give up the mark of the entry of the find bar, or close the bar when
there is none."
  (let* ((state (pane-finding view))
         (which (find-focused view)))
    (if (and which (getf (finding-marks state) which))
        (edit-find-entry view :cancel-mark)
        (close-find view))
    t))

(define-command :find-close (view)
  "Close the find bar, leaving the cursor at the last match."
  (if (close-find view) t :pass))

(bind-key :frame "C-s" :find-forward)
(bind-key :frame "C-r" :find-backward)
(bind-key :frame "M-%" :find-replace)
(bind-key :editor "Escape" :find-close)

(bind-key :find-panel "Return" :find-accept)
(bind-key :find-panel "S-Return" :find-previous)
(bind-key :find-panel "C-s" :find-next)
(bind-key :find-panel "C-r" :find-previous)
(bind-key :find-panel "C-M-Return" :find-replace-all)
(bind-key :find-panel "Tab" :find-other-entry)
(bind-key :find-panel "M-c" :find-toggle-case)
(bind-key :find-panel "M-w" :find-toggle-word)
(bind-key :find-panel "M-r" :find-toggle-regex)
(bind-key :find-panel "Escape" :find-close)
(bind-key :find-panel "C-g" :find-cancel)
