(defpackage :yogi/core/commits
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-actions
                #:basket-current-key
                #:item
                #:item-action
                #:item-badges
                #:item-branch-p
                #:item-card
                #:item-children
                #:item-key
                #:item-open-p
                #:item-tooltip
                #:notify-basket)
  (:import-from :yogi/core/yogit
                #:change-code
                #:make-change
                #:make-change-item
                #:run-git
                #:section-root
                #:split-lines
                #:split-nul
                #:yogit-section
                #:yogit-section-all-refs
                #:yogit-section-items
                #:yogit-section-kind
                #:yogit-section-limit)
  (:export #:time-ago
           #:stats-parts
           #:commit
           #:commit-hash
           #:commit-short
           #:commit-parents
           #:commit-author
           #:commit-time
           #:commit-refs
           #:commit-subject
           #:parse-log
           #:repository-log
           #:commit-files
           #:commit-stats
           #:commit-parent-ref
           #:head-hash
           #:commit-item
           #:commit-item-commit
           #:commit-item-root
           #:commit-item-owner
           #:commit-item-current-p
           #:commit-item-first-p
           #:commit-item-last-p
           #:more-item
           #:*page-size*)
  (:documentation "The commits of a repository, for the Graph of Yogit:
what git log says, read into COMMIT structs, the files that a commit
changed, and the rows that list them.

The graph is a single line, with a dot for each commit and the newest
first, as the Graph of VS Code draws a branch that has no merges in it.
It lists the branch at hand and the branch it follows, or, when the
section says so, every branch and remote. The first *PAGE-SIZE* commits
are listed, and a row at the end asks for as many again, so that the
whole history can be reached without reading all of it at once. A commit
opens in place into the files that it changed."))

(in-package :yogi/core/commits)

;;; Code:

(defparameter *page-size* 300
  "How many more commits the graph lists each time it is asked for more.")

(defparameter *empty-tree* "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
  "The name that git gives the tree with nothing in it, which is what the
first commit of a history is the difference to.")

(defstruct (commit (:copier nil))
  "One commit. HASH is the full name of it and SHORT the short one,
PARENTS are the hashes of the commits it follows, TIME is when it was made
in universal time, and REFS are the names that point at it, as a list of
(KIND LABEL): KIND is :HEAD for the branch that is checked out, :BRANCH,
:REMOTE or :TAG."
  (hash "" :type string :read-only t)
  (short "" :type string :read-only t)
  (parents '() :type list :read-only t)
  (author "" :type string :read-only t)
  (time 0 :type integer :read-only t)
  (refs '() :type list :read-only t)
  (subject "" :type string :read-only t))

(defun split-on (character text)
  "Return the pieces of TEXT between the CHARACTERs in it, empty ones
too."
  (let ((pieces '())
        (start 0))
    (loop :for end := (position character text :start start)
          :while end
          :do (push (subseq text start end) pieces)
              (setf start (1+ end)))
    (push (subseq text start) pieces)
    (nreverse pieces)))

(defun words-of (text)
  "Return the pieces of TEXT between the spaces in it, with no empty one."
  (remove "" (split-on #\Space text) :test #'string=))

(defun parse-refs (text remotes)
  "Return the REFS of a commit from TEXT, what git says of the names
that point at it, as `HEAD -> main, origin/main, tag: v1`. REMOTES are the
names of the remotes, which tell a remote branch from a local one that has
a slash in its name."
  (let ((refs '()))
    (dolist (name (split-on #\, text))
      (let ((name (string-trim " " name)))
        (cond ((zerop (length name)))
              ((and (> (length name) 8)
                    (string= "HEAD -> " name :end2 8))
               (push (list :head (subseq name 8)) refs))
              ((string= name "HEAD")
               (push (list :head "HEAD") refs))
              ((and (> (length name) 5) (string= "tag: " name :end2 5))
               (push (list :tag (subseq name 5)) refs))
              ((let ((slash (position #\/ name)))
                 (and slash
                      (member (subseq name 0 slash) remotes
                              :test #'string=)))
               (unless (let ((end (length name)))
                         (and (> end 5)
                              (string= "/HEAD" name :start2 (- end 5))))
                 (push (list :remote name) refs)))
              (t (push (list :branch name) refs)))))
    (nreverse refs)))

(defparameter *log-format*
  "%H%x1f%h%x1f%P%x1f%an%x1f%at%x1f%D%x1f%s%x1e"
  "What git log is asked to print for each commit, the fields apart by the
unit separator and each commit ended by the record separator.")

(defun parse-log (text remotes)
  "Return the COMMITs that TEXT, what git log printed in *LOG-FORMAT*,
holds, in its order. REMOTES are the names of the remotes."
  (loop :for record :in (split-on (code-char #x1e) text)
        :for fields := (split-on (code-char #x1f)
                                 (string-left-trim '(#\Newline) record))
        :when (>= (length fields) 7)
          :collect (destructuring-bind (hash short parents author time refs
                                        subject &rest more)
                       fields
                     (declare (ignore more))
                     (make-commit
                      :hash hash :short short
                      :parents (words-of parents)
                      :author author
                      :time (or (ignore-errors (parse-integer time)) 0)
                      :refs (parse-refs refs remotes)
                      :subject subject))))

(defun remote-names (root)
  "Return the names of the remotes of the repository at ROOT."
  (split-lines (run-git root "remote")))

(defun log-revisions (root all-refs)
  "Return what git log is asked to start from, for the repository at ROOT:
every ref when ALL-REFS, else HEAD and what its branch follows."
  (if all-refs
      (list "--all")
      (let ((upstream (multiple-value-bind (output errors code)
                          (run-git root "rev-parse" "--verify" "--quiet"
                                   "@{upstream}")
                        (declare (ignore errors))
                        (and (eql code 0) (plusp (length output))
                             "@{upstream}"))))
        (if upstream (list "HEAD" upstream) (list "HEAD")))))

(defun repository-log (root limit all-refs)
  "Return the first LIMIT commits of the repository at ROOT, newest first,
as COMMITs, and true when there are more of them. ALL-REFS says whether
every branch and remote is listed, or only the branch at hand and what it
follows. A repository with no commit gives none."
  (multiple-value-bind (output errors code)
      (apply #'run-git root "log" "--no-color"
             (format nil "--max-count=~D" (1+ limit))
             (format nil "--format=~A" *log-format*)
             "--decorate=short"
             (log-revisions root all-refs))
    (declare (ignore errors))
    (if (eql code 0)
        (let ((commits (parse-log output (remote-names root))))
          (if (> (length commits) limit)
              (values (subseq commits 0 limit) t)
              (values commits nil)))
        (values '() nil))))

(defun head-hash (root)
  "Return the full hash of the commit at HEAD of the repository at ROOT,
or NIL when there is none."
  (multiple-value-bind (output errors code)
      (run-git root "rev-parse" "--verify" "--quiet" "HEAD")
    (declare (ignore errors))
    (and (eql code 0)
         (let ((hash (string-trim '(#\Newline #\Space) output)))
           (and (plusp (length hash)) hash)))))

(defun commit-parent-ref (commit)
  "Return the name that the difference of COMMIT is against: its first
parent, or the empty tree for the first commit of a history."
  (or (first (commit-parents commit)) *empty-tree*))

(defun parse-name-status (text commit)
  "Return the CHANGEs that TEXT, the NUL separated output of git diff
--name-status, holds, for COMMIT."
  (let ((pieces (split-nul text))
        (changes '()))
    (loop :while pieces
          :do (let* ((status (pop pieces))
                     (code (if (plusp (length status))
                               (char status 0)
                               #\M))
                     (renamed (member code '(#\R #\C))))
                (when pieces
                  (let ((first (pop pieces)))
                    (if (and renamed pieces)
                        (push (make-change :group :commit :code code
                                           :from first :path (pop pieces)
                                           :commit (commit-hash commit))
                              changes)
                        (push (make-change :group :commit :code code
                                           :path first
                                           :commit (commit-hash commit))
                              changes))))))
    (nreverse changes)))

(defun commit-files (root commit)
  "Return the CHANGEs, of the group :COMMIT, that COMMIT made in the
repository at ROOT, in the order of their paths."
  (parse-name-status
   (run-git root "diff" "--name-status" "-z" "-M" "--no-color"
            "--no-ext-diff" (commit-parent-ref commit) (commit-hash commit))
   commit))

(defun commit-stats (root commit)
  "Return the line that sums up what COMMIT changed in the repository at
ROOT, as git says it: the files, and the lines added and taken away, or
an empty string."
  (string-trim '(#\Newline #\Space)
               (run-git root "diff" "--shortstat" "--no-color"
                        (commit-parent-ref commit) (commit-hash commit))))


;;; The rows

(defclass commit-item (item)
  ((commit :initarg :commit :reader commit-item-commit)
   (root :initarg :root :reader commit-item-root)
   (owner :initarg :owner :reader commit-item-owner
          :documentation "The section that lists it.")
   (current-p :initarg :current-p :initform nil
              :reader commit-item-current-p
              :documentation "True for the commit at HEAD.")
   (first-p :initarg :first-p :initform nil :reader commit-item-first-p
            :documentation "True for the newest commit listed, which has
no line above its dot.")
   (last-p :initarg :last-p :initform nil :reader commit-item-last-p
           :documentation "True for the oldest commit there is, which has
no line under its dot: not when more commits can be listed."))
  (:documentation "A commit, as a row of the Graph, which opens into the
files that it changed."))

(defmethod item-key ((item commit-item))
  (format nil "commit:~A" (commit-hash (commit-item-commit item))))

(defmethod item-action ((item commit-item))
  (list :toggle))

(defmethod item-branch-p ((item commit-item))
  t)

(defmethod item-badges ((item commit-item))
  (commit-refs (commit-item-commit item)))

(defmethod item-children ((item commit-item))
  (let ((commit (commit-item-commit item))
        (root (commit-item-root item)))
    (mapcar (lambda (change)
              (make-change-item (commit-item-owner item) root change))
            (commit-files root commit))))

(defun time-text (time)
  "Return TIME, in universal time, as a date and a time of day."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ time (encode-universal-time 0 0 0 1 1 1970 0))
                             0)
    (declare (ignore second))
    (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
            year month day hour minute)))

(defun unix-now ()
  "Return the time now, as the time of a commit is, in seconds since 1970."
  (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))

(defun time-ago (time &optional (now (unix-now)))
  "Return how long before NOW TIME was, both in seconds since 1970, in the
words of one unit, as 3 days ago."
  (let ((seconds (max 0 (- now time))))
    (flet ((ago (count unit)
             (format nil "~D ~A~A ago" count unit (if (= count 1) "" "s"))))
      (cond ((< seconds 60) "just now")
            ((< seconds 3600) (ago (floor seconds 60) "minute"))
            ((< seconds 86400) (ago (floor seconds 3600) "hour"))
            ((< seconds (* 30 86400)) (ago (floor seconds 86400) "day"))
            ((< seconds (* 365 86400))
             (ago (floor seconds (* 30 86400)) "month"))
            (t (ago (floor seconds (* 365 86400)) "year"))))))

(defun stats-parts (stats)
  "Return the parts of STATS, the line that git sums up changes in, as a
list of the words of each: 4 files changed, 166 insertions(+) and 3
deletions(-). Return NIL for an empty line."
  (loop :for part :in (split-on #\, stats)
        :for trimmed := (string-trim " " part)
        :when (plusp (length trimmed))
          :collect trimmed))

(defmethod item-card ((item commit-item))
  (let* ((commit (commit-item-commit item))
         (stats (commit-stats (commit-item-root item) commit)))
    (list :author (commit-author commit)
          :ago (time-ago (commit-time commit))
          :date (time-text (commit-time commit))
          :subject (commit-subject commit)
          :stats (stats-parts stats)
          :short (commit-short commit))))

(defmethod item-tooltip ((item commit-item))
  (let* ((commit (commit-item-commit item))
         (stats (commit-stats (commit-item-root item) commit)))
    (remove nil
            (list (format nil "~A, ~A" (commit-author commit)
                          (time-text (commit-time commit)))
                  (commit-subject commit)
                  (and (plusp (length stats)) stats)
                  (commit-short commit)))))

(defclass more-item (item)
  ()
  (:documentation "The last row of the graph when it has more commits than
it lists, which lists more when it is chosen."))

(defmethod item-key ((item more-item))
  "more")

(defmethod item-action ((item more-item))
  (list :basket :more))


;;; The graph

(defmethod yogit-section-items ((section yogit-section)
                                (kind (eql :graph)))
  (let ((root (section-root section)))
    (when root
      (multiple-value-bind (commits more)
          (repository-log root (yogit-section-limit section)
                          (yogit-section-all-refs section))
        (let ((head (head-hash root)))
          (append
           (loop :for (commit . rest) :on commits
                 :for first := t :then nil
                 :collect (make-instance
                           'commit-item
                           :commit commit :root root :owner section
                           :name (commit-subject commit)
                           :path (commit-hash commit)
                           :current-p (equal head (commit-hash commit))
                           :first-p first
                           :last-p (and (null rest) (not more))))
           (and more
                (list (make-instance 'more-item
                                     :name "Show more commits"
                                     :path "more")))))))))

(defparameter *share-menu*
  '(("Fetch From All Remotes" (:command :graph-fetch))
    ("Pull" (:command :graph-pull))
    ("Push" (:command :graph-push))
    ("Push (Force)" (:command :graph-force-push))
    :separator
    ("Tags" (:submenu (("Create Tag..." (:command :graph-tag))
                       :separator
                       ("Push Tags" (:command :graph-push-tags))))))
  "The entries of the menu of a section of Yogit that share the branch:
the name, and the action, which is (:SUBMENU ENTRIES) for an entry that
opens a menu of its own; :SEPARATOR stands for a line between entries.")

(defmethod basket-actions ((section yogit-section))
  (case (yogit-section-kind section)
    (:graph
     `(("yogi-cloud-symbolic" "Show Remote Branches" (:basket :remotes))
       ("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
       ("yogi-more-symbolic" "More Actions..."
        (:menu (("Go to Current History Item" (:keep :current))
                ,@*share-menu*)))))
    (:changes
     `(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
       ("yogi-more-symbolic" "More Actions..." (:menu ,*share-menu*))))))

(defmethod basket-act ((section yogit-section) key &rest arguments)
  (declare (ignore arguments))
  (case key
    (:more (incf (yogit-section-limit section) *page-size*)
     (notify-basket section))
    (:remotes (setf (yogit-section-all-refs section)
                    (not (yogit-section-all-refs section))
                    (yogit-section-limit section) *page-size*)
     (notify-basket section))
    (:refresh (notify-basket section))))

(defmethod basket-current-key ((section yogit-section))
  (let* ((root (section-root section))
         (head (and root (head-hash root))))
    (and head (format nil "commit:~A" head))))
