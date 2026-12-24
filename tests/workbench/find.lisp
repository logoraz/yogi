(defpackage :yogi/tests/workbench/find
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane)
  (:import-from :yogi/core/buffer
                #:buffer-reload
                #:buffer-string
                #:buffer-undo
                #:make-text-buffer
                #:open-editor)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/workbench/editor
                #:clear-selection
                #:place-point
                #:register-editor-state
                #:select-offsets
                #:selection-offsets)
  (:import-from :yogi/workbench/window
                #:pane-buffer
                #:pane-editors)
  (:import-from :yogi/workbench/find
                #:apply-find-setting
                #:close-find
                #:close-find-panel
                #:count-text
                #:field-edit
                #:text-edit
                #:edit-find-entry
                #:find-field
                #:find-field-position
                #:find-field-selection
                #:find-focused
                #:find-open-p
                #:find-replace-all
                #:find-replace-one
                #:find-step
                #:find-typed
                #:history-step
                #:note-field-change
                #:*find-history*
                #:*replace-history*
                #:finding-index
                #:finding-matches
                #:focus-find-field
                #:mark-matches
                #:open-find
                #:open-find-panel
                #:pane-finding
                #:set-find-field
                #:show-find)
  (:documentation "Tests for YOGI/WORKBENCH/FIND."))

(in-package :yogi/tests/workbench/find)

;;; Code:

(in-suite workbench-suite)

(defclass find-editor ()
  ((selection :initform nil :accessor find-editor-selection
              :documentation "The (START END) selected, or NIL.")
   (cursor :initform 0 :accessor find-editor-cursor
           :documentation "Where the cursor is, in the document.")
   (marked :initform nil :accessor find-editor-marked
           :documentation "The matches shown, and the one current."))
  (:documentation "An editor that only notes what it was told."))

(defmethod place-point ((editor find-editor) offset)
  (setf (find-editor-selection editor) nil
        (find-editor-cursor editor) offset))

(defmethod select-offsets ((editor find-editor) insert bound)
  (setf (find-editor-selection editor)
        (list (min insert bound) (max insert bound))
        (find-editor-cursor editor) insert))

(defmethod selection-offsets ((editor find-editor))
  (values-list (find-editor-selection editor)))

(defmethod clear-selection ((editor find-editor))
  (setf (find-editor-selection editor) nil))

(defmethod mark-matches ((editor find-editor) matches index)
  (setf (find-editor-marked editor) (list (length matches) index)))

(defclass find-pane (fake-pane)
  ((fields :initform (list :find "" :replace "") :accessor find-pane-fields
           :documentation "What the entries hold, as a property list.")
   (positions :initform (list :find 0 :replace 0)
              :accessor find-pane-positions
              :documentation "Where the cursor is in the entries.")
   (selected :initform nil :accessor find-pane-selected
             :documentation "The mark of each entry, as it was shown.")
   (shown :initform nil :accessor find-pane-shown
          :documentation "True while the bar is shown.")
   (focus :initform nil :accessor find-pane-focus
          :documentation "Which entry has the focus.")
   (count :initform "" :accessor find-pane-count
          :documentation "What the bar says of the matches.")
   (problem :initform nil :accessor find-pane-problem
            :documentation "True when it says it as an error."))
  (:documentation "A pane that draws no find bar and notes its state."))

(defmethod open-find-panel ((view find-pane) text replace-p)
  (declare (ignore replace-p))
  (setf (getf (find-pane-fields view) :find) text
        (find-pane-shown view) t
        (find-pane-focus view) :find))

(defmethod close-find-panel ((view find-pane))
  (setf (find-pane-shown view) nil
        (find-pane-focus view) nil))

(defmethod find-field ((view find-pane) which)
  (getf (find-pane-fields view) which))

(defmethod find-focused ((view find-pane))
  (find-pane-focus view))

(defmethod focus-find-field ((view find-pane) which)
  (setf (find-pane-focus view) which))

(defmethod find-field-position ((view find-pane) which)
  (getf (find-pane-positions view) which 0))

(defmethod find-field-selection ((view find-pane) which)
  (declare (ignore which))
  nil)

(defmethod set-find-field ((view find-pane) which text position mark)
  (setf (getf (find-pane-fields view) which) text
        (getf (find-pane-positions view) which) position
        (getf (find-pane-selected view) which) mark))

(defmethod show-find ((view find-pane) text problem-p)
  (setf (find-pane-count view) text
        (find-pane-problem view) problem-p))

(defmacro with-find ((view editor text) &body body)
  "Run BODY with VIEW, a find pane that shows a text buffer holding TEXT,
and EDITOR, what edits it, and the settings of the find bar as they are
by default."
  `(let* ((,view (make-instance 'find-pane))
          (buffer (make-text-buffer "/tmp/locutus-find.txt"))
          (,editor (make-instance 'find-editor))
          (saved (list (setting :find-match-case)
                       (setting :find-whole-word)
                       (setting :find-regex))))
     (declare (ignorable ,editor))
     (buffer-reload buffer ,text)
     (setf (pane-buffer ,view) buffer
           (gethash buffer (pane-editors ,view)) ,editor)
     (register-editor-state ,editor (open-editor buffer))
     (setf (setting :find-match-case) nil
           (setting :find-whole-word) nil
           (setting :find-regex) nil)
     (unwind-protect (let ((*find-history* '())
                           (*replace-history* '()))
                       ,@body)
       (setf (setting :find-match-case) (first saved)
             (setting :find-whole-word) (second saved)
             (setting :find-regex) (third saved)))))

(defun type-query (view text)
  "Type TEXT in the Find entry of VIEW."
  (setf (getf (find-pane-fields view) :find) text)
  (note-field-change view :find)
  (find-typed view))

(test opening-selects-the-first-match-and-counts
  "Typing selects the first match from the cursor and says which of how
many."
  (with-find (view editor (format nil "ab cd ab~%ab"))
    (is (open-find view))
    (is (find-open-p view))
    (type-query view "ab")
    (is (equal '(0 2) (find-editor-selection editor)))
    (is (string= "1 of 3" (find-pane-count view)))
    (is (equal '(3 0) (find-editor-marked editor)))))

(test stepping-goes-round-the-text
  "Next goes on to the last match and then to the first again, and
previous goes the other way."
  (with-find (view editor (format nil "ab cd ab~%ab"))
    (open-find view)
    (type-query view "ab")
    (find-step view nil)
    (is (equal '(6 8) (find-editor-selection editor)))
    (find-step view nil)
    (is (equal '(9 11) (find-editor-selection editor)))
    (find-step view nil)
    (is (equal '(0 2) (find-editor-selection editor)))
    (find-step view t)
    (is (equal '(9 11) (find-editor-selection editor)))
    (is (string= "3 of 3" (find-pane-count view)))))

(test no-match-says-so
  "A query that is nowhere says no results and selects nothing."
  (with-find (view editor "abc")
    (open-find view)
    (type-query view "zzz")
    (is (string= "No results" (find-pane-count view)))
    (is (null (find-editor-selection editor)))
    (is (null (find-step view nil)))))

(test settings-change-the-matches
  "Case, whole words and regular expressions change what is found."
  (with-find (view editor "Foo foo food")
    (open-find view)
    (type-query view "foo")
    (is (= 3 (length (finding-matches (pane-finding view)))))
    (apply-find-setting view :find-match-case t)
    (is (= 2 (length (finding-matches (pane-finding view)))))
    (apply-find-setting view :find-whole-word t)
    (is (= 1 (length (finding-matches (pane-finding view)))))
    (apply-find-setting view :find-match-case nil)
    (apply-find-setting view :find-whole-word nil)
    (apply-find-setting view :find-regex t)
    (type-query view "fo+d?")
    (is (= 3 (length (finding-matches (pane-finding view)))))))

(test bad-regular-expression-is-an-error
  "A query that is not a regular expression says so, as an error."
  (with-find (view editor "abc")
    (open-find view)
    (apply-find-setting view :find-regex t)
    (type-query view "(")
    (is (find-pane-problem view))
    (is (string= "Not a regular expression" (find-pane-count view)))
    (is (null (find-editor-selection editor)))))

(test selection-seeds-the-query
  "What is selected on a line is what is looked for when the bar opens."
  (with-find (view editor "one two one")
    (select-offsets editor 3 0)
    (open-find view)
    (is (string= "one" (find-field view :find)))
    (is (equal '(0 3) (find-editor-selection editor)))))

(test closing-leaves-the-cursor-on-the-match
  "Escape closes the bar and puts the cursor at the end of the match."
  (with-find (view editor "xx ab yy")
    (open-find view)
    (type-query view "ab")
    (is (equal '(3 5) (find-editor-selection editor)))
    (is (close-find view))
    (is (not (find-open-p view)))
    (is (null (find-pane-shown view)))
    (is (null (find-editor-selection editor)))
    (is (= 5 (find-editor-cursor editor)))
    (is (equal '(0 nil) (find-editor-marked editor)))
    (is (null (close-find view)))))

(test backward-close-leaves-the-cursor-at-the-start
  "After a search backward the cursor is left at the start of the match."
  (with-find (view editor "xx ab yy")
    (open-find view :backward t)
    (type-query view "ab")
    (close-find view)
    (is (= 3 (find-editor-cursor editor)))))

(test replace-one-goes-on-to-the-next
  "Replacing the selected match puts the replacement in and selects the
next one."
  (with-find (view editor "ab ab ab")
    (open-find view :replace t)
    (type-query view "ab")
    (setf (getf (find-pane-fields view) :replace) "xyz")
    (find-replace-one view)
    (is (string= "xyz ab ab" (buffer-string (pane-buffer view) 0 9)))
    (is (equal '(4 6) (find-editor-selection editor)))))

(test replace-all-is-one-change
  "Replacing everything is done at once, and undone at once."
  (with-find (view editor "ab ab ab")
    (open-find view :replace t)
    (type-query view "ab")
    (setf (getf (find-pane-fields view) :replace) "c")
    (is (= 3 (find-replace-all view)))
    (is (string= "c c c" (buffer-string (pane-buffer view) 0 5)))
    (is (string= "No results" (find-pane-count view)))
    (buffer-undo (pane-buffer view))
    (is (string= "ab ab ab" (buffer-string (pane-buffer view) 0 8)))))

(test no-text-no-bar
  "A pane that shows no text cannot be searched."
  (let* ((buffer (make-directory-buffer :location "/tmp"))
         (view (make-instance 'find-pane :directory buffer :buffer buffer)))
    (is (null (open-find view)))
    (is (not (find-open-p view)))))

(test count-text-has-no-index-before-a-step
  "The count says how many results there are while none is selected."
  (with-find (view editor "ab ab")
    (open-find view)
    (type-query view "ab")
    (setf (finding-index (pane-finding view)) nil)
    (is (string= "2 results" (count-text (pane-finding view))))))

(test field-edit-moves-by-characters-and-lines
  "C-f, C-b, C-a and C-e move the cursor and stop at the ends."
  (is (equal '("abc" 2) (multiple-value-list
                         (field-edit "abc" 1 :forward-char))))
  (is (equal '("abc" 3) (multiple-value-list
                         (field-edit "abc" 3 :forward-char))))
  (is (equal '("abc" 0) (multiple-value-list
                         (field-edit "abc" 0 :backward-char))))
  (is (equal '("abc" 0) (multiple-value-list
                         (field-edit "abc" 2 :line-start))))
  (is (equal '("abc" 3) (multiple-value-list
                         (field-edit "abc" 1 :line-end)))))

(test field-edit-moves-by-words
  "M-f goes to the end of the next word and M-b to the start of the
word before."
  (is (equal '("foo bar" 3) (multiple-value-list
                             (field-edit "foo bar" 0 :forward-word))))
  (is (equal '("foo bar" 7) (multiple-value-list
                             (field-edit "foo bar" 3 :forward-word))))
  (is (equal '("foo bar" 4) (multiple-value-list
                             (field-edit "foo bar" 7 :backward-word))))
  (is (equal '("foo bar" 0) (multiple-value-list
                             (field-edit "foo bar" 3 :backward-word)))))

(test field-edit-deletes
  "C-d, C-k, M-d and M-BackSpace take text out and leave the cursor at
the cut."
  (is (equal '("ac" 1) (multiple-value-list
                        (field-edit "abc" 1 :delete-char))))
  (is (equal '("abc" 3) (multiple-value-list
                         (field-edit "abc" 3 :delete-char))))
  (is (equal '("fo" 2 "o bar") (multiple-value-list
                                (field-edit "foo bar" 2 :kill-line))))
  (is (equal '("foo " 4 "bar") (multiple-value-list
                                (field-edit "foo bar" 4 :kill-word))))
  (is (equal '("foo " 4 "bar")
             (multiple-value-list
              (field-edit "foo bar" 7 :backward-kill-word)))))

(test mark-kill-and-yank-in-the-entry
  "C-SPC, a move and C-w kill the region, and C-y puts it back."
  (with-find (view editor "abc")
    (open-find view)
    (type-query view "hello world")
    (setf (getf (find-pane-positions view) :find) 6)
    (edit-find-entry view :set-mark)
    (setf (getf (find-pane-positions view) :find) 11)
    (edit-find-entry view :line-end)
    (is (= 6 (getf (find-pane-selected view) :find)))
    (edit-find-entry view :kill-region)
    (is (string= "hello " (find-field view :find)))
    (is (null (getf (find-pane-selected view) :find)))
    (setf (getf (find-pane-positions view) :find) 0)
    (edit-find-entry view :yank)
    (is (string= "worldhello " (find-field view :find)))
    (is (= 5 (getf (find-pane-positions view) :find)))))

(test kill-line-goes-on-the-ring
  "C-k takes the rest of the entry and C-y gives it back."
  (with-find (view editor "abc")
    (open-find view)
    (type-query view "foo bar")
    (setf (getf (find-pane-positions view) :find) 3)
    (edit-find-entry view :kill-line)
    (is (string= "foo" (find-field view :find)))
    (edit-find-entry view :yank)
    (is (string= "foo bar" (find-field view :find)))))

(test undo-takes-back-typing-in-runs
  "C-/ takes back what was typed as a whole, and C-? gives it again."
  (with-find (view editor "abc")
    (open-find view)
    (type-query view "f")
    (type-query view "fo")
    (type-query view "foo")
    (edit-find-entry view :undo)
    (is (string= "" (find-field view :find)))
    (edit-find-entry view :redo)
    (is (string= "foo" (find-field view :find)))
    (setf (getf (find-pane-positions view) :find) 3)
    (edit-find-entry view :kill-line)
    (type-query view "foo")
    (edit-find-entry view :undo)
    (is (string= "" (find-field view :find)))))

(test history-walks-the-queries
  "Up goes to older queries, Down comes back, and ends with what was
typed."
  (with-find (view editor "abc")
    (open-find view)
    (dolist (query '("one" "two" "three"))
      (type-query view query)
      (find-step view nil))
    (type-query view "draft")
    (history-step view t)
    (is (string= "three" (find-field view :find)))
    (history-step view t)
    (is (string= "two" (find-field view :find)))
    (history-step view t)
    (history-step view t)
    (is (string= "one" (find-field view :find)))
    (history-step view nil)
    (is (string= "two" (find-field view :find)))
    (history-step view nil)
    (history-step view nil)
    (is (string= "draft" (find-field view :find)))
    (history-step view nil)
    (is (string= "draft" (find-field view :find)))))

(test history-keeps-a-query-once
  "A query looked for twice is in the history once, first."
  (with-find (view editor "abc")
    (open-find view)
    (type-query view "a")
    (find-step view nil)
    (type-query view "b")
    (find-step view nil)
    (type-query view "a")
    (find-step view nil)
    (is (equal '("a" "b") *find-history*))))

(test text-edit-stays-on-the-line
  "C-a, C-e and C-k work on the line of the cursor, and C-k at the end of
a line takes the newline."
  (is (equal '("ab
cd" 3) (multiple-value-list (text-edit "ab
cd" 4 :line-start))))
  (is (equal '("ab
cd" 2) (multiple-value-list (text-edit "ab
cd" 0 :line-end))))
  (is (equal '("ab
" 3 "cd") (multiple-value-list (text-edit "ab
cd" 3 :kill-line))))
  (is (equal '("abcd" 2 "
") (multiple-value-list (text-edit "ab
cd" 2 :kill-line)))))
