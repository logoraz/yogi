(defpackage :yogi-tests/core/commits
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:skip
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-items
                #:item-badges
                #:item-card
                #:item-children
                #:item-key
                #:item-name)
  (:import-from :yogi/core/commits
                #:commit-files
                #:commit-hash
                #:commit-item
                #:commit-item-first-p
                #:commit-item-last-p
                #:commit-parent-ref
                #:commit-parents
                #:commit-refs
                #:commit-stats
                #:commit-subject
                #:head-hash
                #:more-item
                #:parse-log
                #:repository-log
                #:stats-parts
                #:time-ago)
  (:import-from :yogi/core/diff
                #:change-diff)
  (:import-from :yogi/core/yogit
                #:change-code
                #:change-from
                #:change-group
                #:change-path
                #:git-available-p
                #:initialize-repository
                #:run-git
                #:yogit-basket
                #:yogit-section-kind
                #:yogit-section-limit)
  (:import-from :yogi/core/basket
                #:basket-members)
  (:documentation "Tests for YOGI/CORE/COMMITS."))

(in-package :yogi-tests/core/commits)

;;; Code:

(in-suite core-suite)

(defmacro with-git (&body body)
  "Run BODY when there is a git program, and skip the test when there is
none."
  `(if (git-available-p)
       (progn ,@body)
       (skip "git is not installed")))

(defun commit-file (work name text subject)
  "Write TEXT to the file NAME in the repository at WORK and commit it
with SUBJECT."
  (with-open-file (out (format nil "~A/~A" work name)
                       :direction :output :if-exists :supersede)
    (write-string text out))
  (run-git work "add" "-A")
  (run-git work "commit" "-q" "-m" subject))

(defun make-history (work)
  "Make a repository at WORK with three commits, and return it."
  (initialize-repository work)
  (run-git work "config" "user.name" "locutus")
  (run-git work "config" "user.email" "locutus@example.com")
  (run-git work "config" "commit.gpgsign" "false")
  (commit-file work "a.lisp" "one" "feat: a")
  (commit-file work "b.lisp" "two" "feat: b")
  (commit-file work "a.lisp" "three" "fix: a")
  work)

(test the-log-is-read-with-its-names-and-parents
  "What git log prints in the format that is asked for is read into
commits, with the branch at HEAD, the tags and the remote branches told
apart."
  (let* ((us (string (code-char #x1f)))
         (rs (string (code-char #x1e)))
         (text (format nil "~{~A~}"
                       (list "aaa" us "aa" us "bbb ccc" us "locutus" us
                             "1700000000" us
                             "HEAD -> main, tag: v1, origin/main, topic/x"
                             us "feat: a" rs (string #\Newline)
                             "bbb" us "bb" us "" us "locutus" us "1" us ""
                             us "first" rs)))
         (commits (parse-log text '("origin"))))
    (is (= 2 (length commits)))
    (is (equal '("bbb" "ccc") (commit-parents (first commits))))
    (is (equal '((:head "main") (:tag "v1") (:remote "origin/main")
                 (:branch "topic/x"))
               (commit-refs (first commits))))
    (is (null (commit-parents (second commits))))
    (is (string= "first" (commit-subject (second commits))))))

(test the-log-lists-a-page-and-says-when-there-is-more
  "Only as many commits as asked for are listed, the newest first, and
the second value is true when others are left."
  (with-git
    (with-temp-tree (root '(("work")))
      (let ((work (make-history (tree-path root "work"))))
        (multiple-value-bind (commits more) (repository-log work 2 nil)
          (is (equal '("fix: a" "feat: b")
                     (mapcar #'commit-subject commits)))
          (is (eq t more)))
        (multiple-value-bind (commits more) (repository-log work 3 nil)
          (is (= 3 (length commits)))
          (is (null more)))
        (is (equal (head-hash work)
                   (commit-hash (first (repository-log work 1 nil)))))
        (let ((branch (string-trim '(#\Newline)
                                   (run-git work "branch"
                                            "--show-current"))))
          (is (equal (list :head branch)
                     (find :head (commit-refs
                                  (first (repository-log work 1 nil)))
                           :key #'first))))))))

(test a-repository-with-no-commit-has-no-log
  "A repository that has no commit yet has no history, and no head."
  (with-git
    (with-temp-tree (root '(("work")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (is (null (repository-log work 10 nil)))
        (is (null (head-hash work)))))))

(test a-commit-says-the-files-it-changed
  "The files of a commit are its difference to its first parent, with the
letter of what was done, and those of the first commit are all added."
  (with-git
    (with-temp-tree (root '(("work")))
      (let* ((work (make-history (tree-path root "work")))
             (commits (repository-log work 10 nil))
             (last (first commits))
             (first (third commits)))
        (let ((changes (commit-files work last)))
          (is (equal '("a.lisp") (mapcar #'change-path changes)))
          (is (eql #\M (change-code (first changes))))
          (is (eq :commit (change-group (first changes)))))
        (is (equal '(#\A) (mapcar #'change-code
                                  (commit-files work first))))
        (is (string= "4b825dc642cb6eb9a060e54bf8d69288fbee4904"
                     (commit-parent-ref first)))
        (is (search "1 file changed" (commit-stats work last)))))))

(test a-renamed-file-keeps-where-it-came-from
  "A file that a commit renamed is one change, with the old path."
  (with-git
    (with-temp-tree (root '(("work")))
      (let ((work (make-history (tree-path root "work"))))
        (run-git work "mv" "b.lisp" "c.lisp")
        (run-git work "commit" "-q" "-m" "refactor: rename")
        (let ((change (first (commit-files
                              work (first (repository-log work 1 nil))))))
          (is (eql #\R (change-code change)))
          (is (string= "b.lisp" (change-from change)))
          (is (string= "c.lisp" (change-path change))))))))

(test the-difference-of-a-file-of-a-commit-is-against-its-parent
  "The rows of a file of a commit are what it changed against what its
first parent had, and the sides are called by the short hashes."
  (with-git
    (with-temp-tree (root '(("work")))
      (let* ((work (make-history (tree-path root "work")))
             (commits (repository-log work 10 nil))
             (change (first (commit-files work (first commits)))))
        (multiple-value-bind (rows left right) (change-diff work change)
          (is (= 1 (length rows)))
          (is (string= (subseq (commit-hash (second commits)) 0 7) left))
          (is (string= (subseq (commit-hash (first commits)) 0 7) right)))
        (let ((change (first (commit-files work (third commits)))))
          (is (string= "Empty" (nth-value 1 (change-diff work change)))))))))

(test the-graph-lists-commits-and-opens-them-into-files
  "The Graph section has a row for each commit, a last one that asks for
more when there are more, and a commit opens into its files."
  (with-git
    (with-temp-tree (root '(("work")))
      (let* ((work (make-history (tree-path root "work")))
             (basket (make-instance 'yogit-basket
                                    :directory-function (lambda () work)))
             (graph (find :graph (basket-members basket)
                          :key #'yogit-section-kind)))
        (let ((items (basket-items graph)))
          (is (= 3 (length items)))
          (is (every (lambda (item) (typep item 'commit-item)) items))
          (is (equal "fix: a" (item-name (first items))))
          (is (equal '(t nil nil) (mapcar #'commit-item-first-p items)))
          (is (equal '(nil nil t) (mapcar #'commit-item-last-p items)))
          (is (eq :head (first (find :head (item-badges (first items))
                                     :key #'first))))
          (is (equal '("a.lisp")
                     (mapcar #'item-name (item-children (first items)))))
          (is (string= (format nil "commit:~A" (head-hash work))
                       (item-key (first items)))))
        (setf (yogit-section-limit graph) 2)
        (let ((items (basket-items graph)))
          (is (= 3 (length items)))
          (is (typep (third items) 'more-item))
          (is (notany #'commit-item-last-p (butlast items))))))))

(test the-age-of-a-commit-is-told-in-one-unit
  "How long ago a commit was made is told in the greatest unit that fits."
  (is (string= "just now" (time-ago 100 130)))
  (is (string= "1 minute ago" (time-ago 100 160)))
  (is (string= "5 hours ago" (time-ago 0 (* 5 3600))))
  (is (string= "3 days ago" (time-ago 0 (* 3 86400))))
  (is (string= "2 months ago" (time-ago 0 (* 65 86400))))
  (is (string= "1 year ago" (time-ago 0 (* 400 86400)))))

(test the-line-of-changes-is-split-into-its-parts
  "The line that sums up changes is split at its commas."
  (is (equal '("4 files changed" "166 insertions(+)" "3 deletions(-)")
             (stats-parts (format nil "4 files changed, 166 ~
                                       insertions(+), 3 deletions(-)"))))
  (is (null (stats-parts ""))))

(test a-commit-has-a-card
  "The card of a commit says who made it, when, what for, and what it
changed."
  (with-git
    (with-temp-tree (root '(("work")))
      (let* ((work (make-history (tree-path root "work")))
             (last (first (repository-log work 10 nil)))
             (card (item-card (make-instance 'commit-item :commit last
                                                          :root work
                                                          :owner nil))))
        (is (equal (commit-subject last) (getf card :subject)))
        (is (plusp (length (getf card :author))))
        (is (search "file" (first (getf card :stats))))
        (is (equal (subseq (commit-hash last) 0 (length (getf card :short)))
                   (getf card :short)))))))
