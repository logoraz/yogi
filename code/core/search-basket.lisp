(defpackage :yogi/core/search-basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:base-name
                #:basket
                #:basket-act
                #:basket-actions
                #:basket-badge
                #:basket-close-all
                #:basket-field-delay
                #:basket-field-value
                #:basket-fields
                #:basket-footers
                #:basket-items
                #:basket-refresh
                #:basket-shape
                #:basket-status
                #:basket-status-spans
                #:directory-p
                #:field
                #:item
                #:item-action
                #:item-branch-p
                #:item-buttons
                #:item-children
                #:item-count
                #:item-detail
                #:item-key
                #:item-open-p
                #:item-path
                #:make-field
                #:notify-basket)
  (:import-from :yogi/core/buffer
                #:buffer-reload-file
                #:find-text-buffer
                #:text-buffer-modified-p)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/files
                #:hit-directory-p
                #:merge-hits
                #:resolve-path
                #:search-files)
  (:import-from :yogi/core/process
                #:job-cancel
                #:job-cancelled-p
                #:job-post
                #:start-job)
  (:import-from :yogi/core/regex
                #:file-hit-count
                #:file-hit-lines
                #:file-hit-name
                #:file-hit-path
                #:line-hit-number
                #:line-hit-ranges
                #:line-hit-text
                #:make-matcher
                #:parse-globs
                #:regex-error
                #:replace-in-file
                #:search-content)
  (:export #:search-basket
           #:search-history
           #:search-history-entries
           #:search-basket-history
           #:search-basket-matches
           #:search-basket-file-count
           #:search-basket-hits
           #:search-files-found
           #:search-basket-messenger
           #:search-basket-busy-p
           #:search-replace
           #:hit-item
           #:hit-item-hit
           #:hit-matches
           #:match-item
           #:match-item-line
           #:name-item
           #:name-item-hit
           #:*row-limit*)
  (:documentation "The search of the Search view as a basket. It has the
inputs of the view, a line for what to look for, buttons for the case,
whole words and regular expressions, a line for what to put in its place,
and lines for the files to look in. Its items are what it found,
grouped by file, each file with the number of matches in it and under it
the lines. The Names input changes it to a search for the names of files,
as the fuzzy search of M-s f does, and Folders then leaves the files out.

The search is of the text in the files of the project, or of the
directory the pane is in when there is no project, and it can be
narrowed to a directory, and to files by globs for what to include and
what to leave out. It goes on in the background, and what it finds is
added as it comes, and the basket tells those who watch it. Typing starts
it again after the delay that BASKET-FIELD-DELAY says."))

(in-package :yogi/core/search-basket)

;;; Code:

(define-setting :search-match-case nil
  :type 'boolean
  :documentation "True when the search of the text in files tells capital
letters from small ones.")

(define-setting :search-whole-word nil
  :type 'boolean
  :documentation "True when the search of the text in files finds only
whole words.")

(define-setting :search-regex nil
  :type 'boolean
  :documentation "True when the text to look for in files is a regular
expression.")

(defparameter *search-delay* 300
  "The milliseconds to wait after a key before the search starts, so that
what is typed fast is searched once.")

(defparameter *row-limit* 3000
  "The most rows the list of what was found holds, so that a search that
finds very much does not slow the window.")

(defparameter *match-limit* 10000
  "The most matches a search of text looks for.")

(defparameter *name-limit* 500
  "The most names a search of names keeps.")


;;; Items

(defclass hit-item (item)
  ((basket :initarg :basket :reader hit-item-basket)
   (hit :initarg :hit :reader hit-item-hit))
  (:documentation "A file with matches: its name, the directory it is in
and the number of matches. A click goes to the first of them."))

(defun directory-text (name)
  "Return the directory part of the path NAME, or an empty text."
  (let ((slash (position #\/ name :from-end t)))
    (if slash (subseq name 0 slash) "")))

(defmethod item-detail ((item hit-item))
  (directory-text (file-hit-name (hit-item-hit item))))

(defmethod item-count ((item hit-item))
  (file-hit-count (hit-item-hit item)))

(defun hit-matches (hit)
  "Return the places of the matches of the file HIT, as (LINE START END),
in order."
  (loop :for line :in (file-hit-lines hit)
        :append (loop :for (start . end) :in (line-hit-ranges line)
                      :collect (list (line-hit-number line) start end))))

(defmethod item-action ((item hit-item))
  (list :result (item-path item) (hit-matches (hit-item-hit item))))

(defmethod item-children ((item hit-item))
  (mapcar (lambda (line)
            (make-instance 'match-item
                           :basket (hit-item-basket item)
                           :hit (hit-item-hit item) :line line
                           :name (line-hit-text line)
                           :path (file-hit-path (hit-item-hit item))))
          (file-hit-lines (hit-item-hit item))))

(defmethod item-buttons ((item hit-item))
  (let ((basket (hit-item-basket item))
        (hit (hit-item-hit item)))
    (list (list "yogi-replace-symbolic" "Replace in this file"
                (list :call (lambda (frame)
                              (declare (ignore frame))
                              (search-replace basket (list hit)))
                      )
                :replace))))

(defclass match-item (item)
  ((basket :initarg :basket :reader match-item-basket)
   (hit :initarg :hit :reader match-item-hit)
   (line :initarg :line :reader match-item-line))
  (:documentation "A line of a file with a match in it."))

(defmethod item-key ((item match-item))
  (format nil "~A:~D" (item-path item)
          (line-hit-number (match-item-line item))))

(defmethod item-action ((item match-item))
  (let* ((line (match-item-line item))
         (range (first (line-hit-ranges line))))
    (list :match (item-path item) (line-hit-number line)
          (car range) (cdr range))))

(defmethod item-buttons ((item match-item))
  (let* ((basket (match-item-basket item))
         (hit (match-item-hit item))
         (line (match-item-line item))
         (only (cons (line-hit-number line)
                     (car (first (line-hit-ranges line))))))
    (list (list "yogi-replace-symbolic" "Replace this match"
                (list :call (lambda (frame)
                              (declare (ignore frame))
                              (search-replace basket (list hit)
                                              :only only)))
                :replace))))

(defclass name-item (item)
  ((hit :initarg :hit :reader name-item-hit))
  (:documentation "A file or folder whose name matched."))

(defmethod item-detail ((item name-item))
  (directory-text (yogi/core/files:hit-name (name-item-hit item))))

(defmethod item-action ((item name-item))
  (list :name (name-item-hit item)))


;;; The basket

(defparameter *fields*
  (list (make-field :key :query :kind :text :placeholder "Search")
        (make-field :key :case :kind :toggle :label "Aa"
                    :tooltip "Match case" :within :query)
        (make-field :key :word :kind :toggle :label "ab"
                    :tooltip "Match whole word" :within :query)
        (make-field :key :regex :kind :toggle :label ".*"
                    :tooltip "Use regular expression" :within :query)
        (make-field :key :replace-arrow :kind :arrow :group :replace
                    :tooltip "Toggle replace")
        (make-field :key :replace :kind :text :placeholder "Replace"
                    :group :replace
                    :buttons '(("yogi-replace-symbolic" "Replace all"
                                (:command :search-replace-all))))
        (make-field :key :names :kind :toggle :label "Names"
                    :tooltip "Search the names of files, not the text")
        (make-field :key :folders :kind :toggle :label "Folders"
                    :tooltip "Only folders, when searching names"
                    :enabled-by :names)
        (make-field :key :details :kind :reveal :label "..."
                    :tooltip "Toggle search details" :group :details)
        (make-field :key :include :kind :text :label "files to include"
                    :placeholder "e.g. *.lisp, code/**" :group :details)
        (make-field :key :exclude :kind :text :label "files to exclude"
                    :placeholder "e.g. docs, *.md" :group :details)
        (make-field :key :scope :kind :text :label "search in"
                    :placeholder "the project" :group :details
                    :buttons '(("yogi-lambda-symbolic"
                                "Search the whole project"
                                (:basket :scope-project))
                               ("yogi-folder-symbolic"
                                "Search the directory the pane is in"
                                (:basket :scope-here)))))
  "The inputs of a search, in the order they are drawn.")

;;; HISTORY

(defclass search-history (basket)
  ((entries :initform '() :accessor search-history-entries
            :documentation "The earlier searches, the last first."))
  (:default-initargs :title "History")
  (:documentation "The searches that were made, as a section under the
search. It keeps none yet."))

(defmethod basket-items ((basket search-history))
  '())

(defmethod basket-badge ((basket search-history))
  "The number of the earlier searches, drawn blue when there are some and
gray when there are none."
  (let ((count (length (search-history-entries basket))))
    (values count (plusp count))))

;;; SEARCH

(defclass search-basket (basket)
  ((values :initform (make-hash-table :test #'eq) :reader search-values)
   (root-function :initarg :root-function :initform nil
                  :reader search-root-function
                  :documentation "A function with no arguments that
returns the root of the project, or NIL.")
   (directory-function :initarg :directory-function :initform nil
                       :reader search-directory-function
                       :documentation "A function with no arguments that
returns the directory of the active pane.")
   (messenger :initarg :messenger :initform nil
              :accessor search-basket-messenger
              :documentation "A function of a line of text, to say
something to the user, or NIL.")
   (items :initform '() :accessor search-items)
   (history :initform (make-instance 'search-history)
            :reader search-basket-history
            :documentation "The section of the earlier searches.")
   (hits :initform '() :accessor search-basket-hits
         :documentation "What a search of names found, the best first.")
   (files :initform '() :accessor search-files-found
          :documentation "The file hits of a search of text, the last
first.")
   (rows :initform 0 :accessor search-rows)
   (matches :initform 0 :accessor search-basket-matches)
   (file-count :initform 0 :accessor search-basket-file-count)
   (truncated-p :initform nil :accessor search-truncated-p)
   (limited-p :initform nil :accessor search-limited-p)
   (problem :initform nil :accessor search-problem)
   (job :initform nil :accessor search-job))
  (:default-initargs :title "Advanced Search")
  (:documentation "A search of the files of a project, for text or for
names."))

(defmethod basket-shape ((basket search-basket))
  :fields)

(defmethod basket-fields ((basket search-basket))
  *fields*)

(defmethod basket-footers ((basket search-basket))
  (list (search-basket-history basket)))

(defun field-setting (key)
  "Return the setting that the toggle KEY is, or NIL."
  (case key
    (:case :search-match-case)
    (:word :search-whole-word)
    (:regex :search-regex)))

(defmethod basket-field-value ((basket search-basket) key)
  (let ((name (field-setting key)))
    (if name
        (and (setting name) t)
        (multiple-value-bind (value found)
            (gethash key (search-values basket))
          (cond (found value)
                ((member key '(:names :folders)) nil)
                (t ""))))))

(defmethod (setf basket-field-value) (value (basket search-basket) key)
  (let ((name (field-setting key)))
    (if name
        (setf (setting name) (and value t))
        (setf (gethash key (search-values basket)) value))))

(defmethod basket-field-delay ((basket search-basket) key)
  (case key
    ((:query :include :exclude :scope :names :folders) *search-delay*)
    ((:case :word :regex)
     (unless (basket-field-value basket :names) *search-delay*))))

(defmethod basket-actions ((basket search-basket))
  '(("yogi-collapse-symbolic" "Collapse all" (:basket :collapse))
    ("yogi-clear-symbolic" "Clear search results" (:basket :clear))))

(defmethod basket-items ((basket search-basket))
  (copy-list (search-items basket)))

(defun search-basket-busy-p (basket)
  "True while the search of BASKET is going on."
  (and (search-job basket) t))

(defun text-of (basket key)
  "Return what is typed in the line KEY of BASKET."
  (string-trim " " (basket-field-value basket key)))

(defun default-root (basket)
  "Return the directory a search is of when none is given: the root of
the project, or the directory of the active pane."
  (or (and (search-root-function basket)
           (funcall (search-root-function basket)))
      (and (search-directory-function basket)
           (funcall (search-directory-function basket)))))

(defun scope-root (basket)
  "Return the directory that BASKET searches: the one typed in the
details, which a relative name is taken from the default, or the
default."
  (let ((default (default-root basket))
        (text (text-of basket :scope)))
    (if (zerop (length text))
        default
        (resolve-path text default))))

(defun basket-matcher (basket)
  "Return the matcher for what is typed in BASKET, as its buttons say, or
NIL when nothing is typed. Signal REGEX-ERROR when a regular expression
is wrong."
  (make-matcher (basket-field-value basket :query)
                :case-sensitive (setting :search-match-case)
                :whole-word (setting :search-whole-word)
                :regex (setting :search-regex)))

(defun say (basket text)
  "Tell the user TEXT through BASKET, if it can."
  (when (search-basket-messenger basket)
    (funcall (search-basket-messenger basket) text)))

(defmethod basket-status ((basket search-basket))
  (let ((busy (and (search-job basket) t)))
    (cond
      ((search-problem basket) (search-problem basket))
      ((zerop (length (basket-field-value basket :query))) "")
      ((basket-field-value basket :names)
       (format nil "~:D found~:[~;, searching...~]"
               (length (search-basket-hits basket)) busy))
      ((zerop (search-basket-matches basket))
       (if busy "Searching..." "No results found"))
      (t
       (format nil "Matches: ~:D/~:D file~:P~:[~;, searching...~]~
                    ~:[~; (only the first ones are counted)~]~
                    ~:[~; (the list is cut short)~]"
               (search-basket-matches basket)
               (search-basket-file-count basket)
               busy (search-truncated-p basket)
               (search-limited-p basket))))))

(defmethod basket-status-spans ((basket search-basket))
  "Mark the number of matches and the number of files of the status."
  (when (and (not (search-problem basket))
             (not (basket-field-value basket :names))
             (plusp (search-basket-matches basket)))
    (let* ((matches (format nil "~:D" (search-basket-matches basket)))
           (files (format nil "~:D" (search-basket-file-count basket)))
           (from (length "Matches: "))
           (slash (+ from (length matches))))
      (list (list from slash :matches)
            (list (1+ slash) (+ 1 slash (length files)) :files)))))

(defmethod basket-badge ((basket search-basket))
  "The number of files that have the text, or of the names found, once a
search has been made; NIL before. Drawn blue when there are some and gray
when there are none."
  (when (and (plusp (length (basket-field-value basket :query)))
             (not (search-problem basket)))
    (let ((count (if (basket-field-value basket :names)
                     (length (search-basket-hits basket))
                     (search-basket-file-count basket))))
      (values count (plusp count)))))

;;; Searching

(defun clear-results (basket)
  "Drop what BASKET found."
  (setf (search-items basket) '()
        (search-files-found basket) '()
        (search-basket-hits basket) '()
        (search-rows basket) 0
        (search-basket-matches basket) 0
        (search-basket-file-count basket) 0
        (search-truncated-p basket) nil
        (search-limited-p basket) nil
        (search-problem basket) nil))

(defun cancel-search (basket)
  "Stop the search that BASKET is doing, if there is one."
  (when (search-job basket)
    (job-cancel (search-job basket))
    (setf (search-job basket) nil)))

(defun add-file-hit (basket hit)
  "Add the file HIT, with its lines, to the items of BASKET, unless the
list is full, in which case the matches are only counted."
  (incf (search-basket-file-count basket))
  (incf (search-basket-matches basket) (file-hit-count hit))
  (push hit (search-files-found basket))
  (let ((rows (1+ (search-rows basket))))
    (if (> rows *row-limit*)
        (setf (search-limited-p basket) t)
        (setf (search-rows basket) rows
              (search-items basket)
              (append (search-items basket)
                      (list (make-instance
                             'hit-item :basket basket :hit hit
                                       :name (base-name
                                              (file-hit-name hit))
                                       :path (file-hit-path hit))))))))

(defun fail (basket condition)
  "Note that the search of BASKET ended in CONDITION."
  (setf (search-job basket) nil
        (search-problem basket) (princ-to-string condition))
  (notify-basket basket))

(defun search-text (basket root)
  "Start the search of the text typed in BASKET in the files under ROOT."
  (let ((matcher (handler-case (basket-matcher basket)
                   (regex-error (condition)
                     (setf (search-problem basket)
                           (format nil "~A" condition))
                     nil)))
        (include (parse-globs (basket-field-value basket :include)))
        (exclude (parse-globs (basket-field-value basket :exclude))))
    (cond
      ((null matcher) (notify-basket basket))
      (t
       (setf (search-job basket)
             (start-job
              (lambda (job)
                (multiple-value-list
                 (search-content
                  root matcher
                  :include include
                  :exclude exclude
                  :max-matches *match-limit*
                  :cancelled-p (lambda () (job-cancelled-p job))
                  :on-batch (lambda (batch) (job-post job batch)))))
              :name "search text"
              :on-result (lambda (batch)
                           (dolist (hit batch)
                             (add-file-hit basket hit))
                           (notify-basket basket))
              :on-done (lambda (values)
                         (setf (search-job basket) nil
                               (search-truncated-p basket) (second values))
                         (notify-basket basket))
              :on-error (lambda (condition) (fail basket condition))))
       (notify-basket basket)))))

(defun show-names (basket)
  "Make the items of BASKET from the names it found."
  (setf (search-items basket)
        (mapcar (lambda (hit)
                  (make-instance 'name-item :hit hit
                                            :name (base-name
                                                   (yogi/core/files:hit-name
                                                    hit))
                                            :path (yogi/core/files:hit-path
                                                   hit)
                                            :icon (if (hit-directory-p hit)
                                                      "yogi-folder-symbolic"
                                                      "yogi-file-symbolic")))
                (search-basket-hits basket))))

(defun search-names (basket root)
  "Start the search of the names of files, or of folders only, under
ROOT, for what is typed in BASKET."
  (let ((query (basket-field-value basket :query))
        (folders-only (basket-field-value basket :folders)))
    (setf (search-job basket)
          (start-job
           (lambda (job)
             (search-files root query
                           :cancelled-p (lambda () (job-cancelled-p job))
                           :on-batch (lambda (hits) (job-post job hits))))
           :name "search names"
           :on-result (lambda (hits)
                        (setf (search-basket-hits basket)
                              (merge-hits
                               (search-basket-hits basket)
                               (if folders-only
                                   (remove-if-not #'hit-directory-p hits)
                                   hits)
                               *name-limit*))
                        (show-names basket)
                        (notify-basket basket))
           :on-done (lambda (looked)
                      (declare (ignore looked))
                      (setf (search-job basket) nil)
                      (notify-basket basket))
           :on-error (lambda (condition) (fail basket condition))))
    (notify-basket basket)))

(defmethod basket-refresh ((basket search-basket))
  (cancel-search basket)
  (clear-results basket)
  (let ((root (scope-root basket)))
    (cond ((zerop (length (basket-field-value basket :query)))
           (notify-basket basket))
          ((not (and root (directory-p root)))
           (setf (search-problem basket)
                 (format nil "~A is not a directory" root))
           (notify-basket basket))
          ((basket-field-value basket :names)
           (search-names basket root))
          (t (search-text basket root)))))

(defmethod basket-act ((basket search-basket) key &rest arguments)
  (declare (ignore arguments))
  (case key
    (:collapse (basket-close-all basket))
    (:clear (setf (basket-field-value basket :query) ""
                  (basket-field-value basket :replace) "")
     (basket-refresh basket))
    (:scope-project (setf (basket-field-value basket :scope) "")
     (notify-basket basket)
     (basket-refresh basket))
    (:scope-here
     (setf (basket-field-value basket :scope)
           (or (and (search-directory-function basket)
                    (funcall (search-directory-function basket)))
               ""))
     (notify-basket basket)
     (basket-refresh basket))))


;;; Replacing

(defun reload-text (path)
  "Make the open buffer of the file at PATH, if there is one, hold what
the file holds now. Only what differs is changed, so the cursors stay by
their words."
  (let ((buffer (find-text-buffer path)))
    (when buffer
      (buffer-reload-file buffer path))))

(defun modified-path-p (path)
  "True when the file at PATH is open in a buffer with changes that are
not saved, which a replacement leaves alone."
  (let ((buffer (find-text-buffer path)))
    (and buffer (text-buffer-modified-p buffer))))

(defun search-replace (basket hits &key only)
  "Put what is typed for the replacement in place of the matches in the
files of the list HITS, or, when ONLY is (LINE . COLUMN), of that match.
The work is done in the background, the open buffers of the files take
the new text, and the search is made again. Files with unsaved changes
in a buffer are left alone, and said."
  (let* ((matcher (handler-case (basket-matcher basket)
                    (regex-error () nil)))
         (replacement (basket-field-value basket :replace))
         (skipped (remove-if-not #'modified-path-p
                                 (mapcar #'file-hit-path hits)))
         (paths (set-difference (mapcar #'file-hit-path hits) skipped
                                :test #'string=)))
    (when matcher
      (start-job
       (lambda (job)
         (declare (ignore job))
         (let ((count 0)
               (changed '()))
           (dolist (path paths)
             (let ((done (handler-case
                             (replace-in-file path matcher replacement
                                              :only only)
                           (error () 0))))
               (when (plusp done)
                 (incf count done)
                 (push path changed))))
           (cons count changed)))
       :name "replace"
       :on-done (lambda (result)
                  (mapc #'reload-text (cdr result))
                  (say basket
                       (format nil "Replaced ~:D match~:P in ~:D file~:P~
                                    ~:[~;, left ~:D with unsaved changes~]"
                               (car result) (length (cdr result))
                               skipped (length skipped)))
                  (basket-refresh basket))))))
