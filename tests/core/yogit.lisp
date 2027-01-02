(defpackage :yogi-tests/core/yogit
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
                #:basket-members
                #:basket-busy-p
                #:basket-item-open-p
                #:basket-set-open
                #:basket-note
                #:basket-note-heading-p
                #:basket-splash
                #:basket-title)
  (:import-from :yogi/core/basket
                #:basket-composer
                #:basket-field-value
                #:basket-items
                #:composer-groups
                #:composer-enabled
                #:composer-main
                #:item-children
                #:item-count
                #:item-key
                #:item-name)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/yogit
                #:change-code
                #:change-from
                #:change-group
                #:change-path
                #:clone-failure-message
                #:clone-repository
                #:commit-and-share
                #:commit-changes
                #:last-commit-message
                #:yogit-section-busy
                #:sync-label
                #:yogit-section-amending
                #:discard-change
                #:discard-changes
                #:parse-status
                #:repository-changes
                #:stage-change
                #:stage-changes
                #:unstage-change
                #:unstage-changes
                #:git-available-p
                #:git-version
                #:initialize-repository
                #:repository-name
                #:repository-root
                #:run-git
                #:stage-all
                #:staged-changes-p
                #:push-repository
                #:push-tags
                #:tag-and-push
                #:tag-remote
                #:sync-repository
                #:yogit-basket
                #:yogit-basket-count
                #:yogit-basket-repository
                #:update-yogit-count
                #:watch-yogit-count
                #:yogit-section-message
                #:yogit-section-kind)
  (:documentation "Tests for YOGI/CORE/YOGIT."))

(in-package :yogi-tests/core/yogit)

;;; Code:

(in-suite core-suite)

(defmacro with-git (&body body)
  "Run BODY when there is a git program, and skip the test when there is
none."
  `(if (git-available-p)
       (progn ,@body)
       (skip "git is not installed")))

(test repository-root-is-the-nearest-directory-with-a-dot-git
  "The root is the nearest directory above the path that has a .git, which
may be a file, as it is in a worktree. Git is not asked."
  (with-temp-tree (root '(("app" (".git") ("src" "a.lisp"))
                          ("tree" (".git" . "gitdir: elsewhere")
                           ("src" "b.lisp"))
                          ("plain" "c.lisp")))
    (is (equal (tree-path root "app")
               (repository-root (tree-path root "app"))))
    (is (equal (tree-path root "app")
               (repository-root (tree-path root "app" "src"))))
    (is (equal (tree-path root "app")
               (repository-root (tree-path root "app" "src" "a.lisp"))))
    (is (equal (tree-path root "tree")
               (repository-root (tree-path root "tree" "src" "b.lisp"))))
    (is (null (repository-root (tree-path root "plain"))))))

(test git-runs-and-says-its-version
  "RUN-GIT gives what git printed and its exit code, and the version is
the number in it."
  (with-git
    (multiple-value-bind (output errors code) (run-git "/" "--version")
      (declare (ignore errors))
      (is (eql 0 code))
      (is (search "git version" output)))
    (is (stringp (git-version)))
    (is (digit-char-p (char (git-version) 0)))))

(test initialize-repository-makes-a-repository
  "A directory with no repository has one after it is initialized, and
the answer is the directory."
  (with-git
    (with-temp-tree (root '(("app" "a.lisp")))
      (let ((app (tree-path root "app")))
        (is (null (repository-root app)))
        (is (equal app (initialize-repository app)))
        (is (equal app (repository-root app)))))))

(test initialize-repository-says-why-not
  "A directory that is not there cannot be initialized, and git says so."
  (with-git
    (multiple-value-bind (done problem)
        (initialize-repository "/nonexistent/locutus")
      (is (null done))
      (is (plusp (length problem))))))

(test yogit-has-a-changes-and-a-graph-section
  "The basket of Yogit has two sections, Changes then Graph."
  (let ((basket (make-instance 'yogit-basket)))
    (is (equal '("Changes" "Graph")
               (mapcar #'basket-title (basket-members basket))))
    (is (equal '(:changes :graph)
               (mapcar #'yogit-section-kind (basket-members basket))))
    (is (every #'basket-note (basket-members basket)))))

(test the-changes-section-keeps-its-title-when-empty
  "Changes is called Changes even when there are none, and Graph says it
has no commits in place of its title."
  (let ((basket (make-instance 'yogit-basket)))
    (is (equal '(nil t)
               (mapcar #'basket-note-heading-p (basket-members basket))))))

(test yogit-offers-to-initialize-a-directory-with-no-repository
  "With no repository the basket has a splash that says so, with a button
that runs the command that makes one, and with a repository it has none."
  (with-git
    (with-temp-tree (root '(("app" "a.lisp")))
      (let* ((app (tree-path root "app"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () app))))
        (is (null (yogit-basket-repository basket)))
        (destructuring-bind (text label action) (basket-splash basket)
          (is (plusp (length text)))
          (is (equal "Initialize Repository" label))
          (is (equal '(:command :initialize-repository) action)))
        (initialize-repository app)
        (is (equal app (yogit-basket-repository basket)))
        (is (null (basket-splash basket)))))))

(test yogit-with-no-directory-has-no-repository
  "A basket that has no directory to look at finds no repository."
  (let ((basket (make-instance 'yogit-basket)))
    (is (null (yogit-basket-repository basket)))))

(test repository-name-is-the-last-part-of-the-address
  "The name of a clone is the last part of the address, with no .git, for
an address, a path and the form that ssh has."
  (is (equal "yogi" (repository-name "https://codeberg.org/locutus/yogi")))
  (is (equal "yogi" (repository-name "https://codeberg.org/locutus/yogi.git")))
  (is (equal "yogi" (repository-name "https://codeberg.org/locutus/yogi/")))
  (is (equal "yogi" (repository-name "git@codeberg.org:locutus/yogi.git")))
  (is (equal "yogi" (repository-name "  /home/locutus/yogi  ")))
  (is (equal "yogi" (repository-name "codeberg.org:yogi")))
  (is (null (repository-name "")))
  (is (null (repository-name "/"))))

(test a-failed-clone-says-what-went-wrong-and-what-to-set-up
  "What matters of what git said is kept, and a failure to sign in or to
trust a host says what to set up."
  (is (equal "fatal: repository 'x' does not exist"
             (clone-failure-message
              (format nil "Cloning into 'x'...~%fatal: repository 'x' ~
                           does not exist"))))
  (is (search "SSH" (clone-failure-message
                     "git@host: Permission denied (publickey).")))
  (is (search "credential helper"
              (clone-failure-message
               (format nil "fatal: could not read Username for 'https://h': ~
                            terminal prompts disabled"))))
  (is (search "ssh to trust"
              (clone-failure-message "Host key verification failed.")))
  (is (equal "git clone did not work" (clone-failure-message ""))))

(test clone-repository-clones-into-a-directory-of-its-own-name
  "A repository is cloned into a directory that has the name of the
repository, and the answer is its path."
  (with-git
    (with-temp-tree (root '(("source" "a.lisp") ("target")))
      (let ((source (tree-path root "source"))
            (target (tree-path root "target")))
        (initialize-repository source)
        (run-git source "add" "a.lisp")
        (run-git source "-c" "user.name=locutus"
                 "-c" "user.email=locutus@example.com"
                 "commit" "-m" "first")
        (is (equal (tree-path root "target" "source")
                   (clone-repository source target)))
        (is (probe-file (tree-path root "target" "source" "a.lisp")))
        (is (equal (tree-path root "target" "source")
                   (repository-root (tree-path root "target" "source"))))))))

(test clone-repository-says-why-it-could-not
  "A repository that is not there is not cloned, and git says so."
  (with-git
    (with-temp-tree (root '(("target")))
      (multiple-value-bind (path problem)
          (clone-repository (tree-path root "nothing")
                            (tree-path root "target"))
        (is (null path))
        (is (search "does not exist" problem))))))

(defun nul-join (&rest records)
  "Return RECORDS as git prints them with -z, each ended by a NUL."
  (with-output-to-string (out)
    (dolist (record records)
      (write-string record out)
      (write-char (code-char 0) out))))

(test parse-status-reads-every-kind-of-record
  "The staged and the unstaged state of a file are two changes, a rename
has where it came from, and a file git does not know is untracked."
  (multiple-value-bind (changes branch)
      (parse-status
       (nul-join "# branch.oid abc" "# branch.head main"
                 "1 MM N... 100644 100644 100644 aa bb a b.lisp"
                 "1 .D N... 100644 100644 000000 aa bb gone.lisp"
                 "2 R. N... 100644 100644 100644 aa bb R100 new.lisp"
                 "old.lisp"
                 "u UU N... 1 2 3 4 aa bb cc clash.lisp"
                 "? loose file.txt"))
    (is (equal "main" branch))
    (is (equal '((:staged #\M "a b.lisp") (:unstaged #\M "a b.lisp")
                 (:unstaged #\D "gone.lisp") (:staged #\R "new.lisp")
                 (:unstaged #\U "clash.lisp")
                 (:untracked #\? "loose file.txt"))
               (mapcar (lambda (change)
                         (list (change-group change) (change-code change)
                               (change-path change)))
                       changes)))
    (is (equal "old.lisp" (change-from (fourth changes))))))

(test parse-status-of-a-detached-head-has-no-branch
  "A checkout with no branch has none."
  (is (null (nth-value 1 (parse-status
                          (nul-join "# branch.head (detached)"))))))

(test changes-are-staged-unstaged-and-discarded
  "A file that is new is untracked, staging it makes it a staged change,
unstaging puts it back, and discarding it deletes it."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (flet ((changes () (repository-changes work)))
          (is (equal '(:untracked) (mapcar #'change-group (changes))))
          (is (stage-change work (first (changes))))
          (is (equal '(:staged) (mapcar #'change-group (changes))))
          (is (unstage-change work (first (changes))))
          (is (equal '(:untracked) (mapcar #'change-group (changes))))
          (is (discard-change work (first (changes))))
          (is (null (changes)))
          (is (not (probe-file (tree-path root "work" "a.lisp")))))))))

(test a-list-of-changes-is-staged-unstaged-and-discarded-at-once
  "Staging, unstaging and discarding take a list of changes, which is one
run of git."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp" "b.lisp" "c.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (flet ((groups () (mapcar #'change-group
                                  (repository-changes work))))
          (is (equal '(:untracked :untracked :untracked) (groups)))
          (is (stage-changes work (repository-changes work)))
          (is (equal '(:staged :staged :staged) (groups)))
          (is (unstage-changes work (repository-changes work)))
          (is (equal '(:untracked :untracked :untracked) (groups)))
          (is (stage-changes work '()))
          (is (discard-changes work (repository-changes work)))
          (is (null (groups))))))))

(test a-group-shut-by-hand-is-open-again-when-it-has-changes-again
  "A group that was shut stays shut while it has changes, but once it has
none it is forgotten as shut, so that it is open when it has changes
again."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let* ((work (tree-path root "work"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () work)))
             (section (first (basket-members basket))))
        (initialize-repository work)
        (let ((group (first (basket-items section))))
          (basket-set-open section (item-key group) nil)
          (is (not (basket-item-open-p section group)))
          (is (not (basket-item-open-p section
                                       (first (basket-items section)))))
          (is (discard-changes work (repository-changes work)))
          (is (null (basket-items section)))
          (with-open-file (out (tree-path work "b.lisp")
                               :direction :output)
            (write-string "b" out))
          (is (basket-item-open-p section
                                  (first (basket-items section)))))))))

(test the-changes-section-lists-groups-in-the-order-of-magit
  "The section of changes has a group for each that has any, with the
number of its changes, and nothing when the tree is clean."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp" "b.lisp")))
      (let* ((work (tree-path root "work"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () work)))
             (section (first (basket-members basket))))
        (initialize-repository work)
        (is (equal '("Untracked files")
                   (mapcar #'item-name (basket-items section))))
        (is (equal '(2) (mapcar #'item-count (basket-items section))))
        (stage-change work (first (repository-changes work)))
        (is (equal '("Untracked files" "Staged changes")
                   (mapcar #'item-name (basket-items section))))
        (is (equal '(1 1) (mapcar #'item-count (basket-items section))))
        (is (equal '("a.lisp")
                   (mapcar #'item-name
                           (item-children
                            (second (basket-items section))))))))))


(defun make-committer (work)
  "Make the repository at WORK one that can commit, with a name to do it
as, and no signing."
  (run-git work "config" "user.name" "locutus")
  (run-git work "config" "user.email" "locutus@example.com")
  (run-git work "config" "commit.gpgsign" "false"))

(defun last-subjects (directory)
  "Return the subjects of the commits of the repository at DIRECTORY, of
all its branches, newest first, as a list of strings."
  (let ((output (run-git directory "log" "--all" "--format=%s")))
    (remove "" (uiop:split-string output :separator '(#\Newline))
            :test #'string=)))

(test a-commit-needs-a-message-and-something-staged
  "Commit has what is staged: nothing is committed without a message,
and with nothing staged git says so."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (make-committer work)
        (stage-all work)
        (is (staged-changes-p work))
        (multiple-value-bind (done problem) (commit-changes work "  ")
          (is (null done))
          (is (search "message" problem)))
        (is (commit-changes work "feat: a"))
        (is (not (staged-changes-p work)))
        (is (equal '("feat: a") (last-subjects work)))
        (multiple-value-bind (done problem)
            (commit-changes work "feat: b")
          (is (null done))
          (is (plusp (length problem))))))))

(test amend-makes-the-last-commit-again
  "Amending with a message changes the subject of the last commit, and
with a blank one keeps it while taking in what is staged."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp" "b.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (is (commit-changes work "feat: a"))
        (is (commit-changes work "feat: a, again" :amend t))
        (is (equal '("feat: a, again") (last-subjects work)))
        (run-git work "add" "b.lisp")
        (is (commit-changes work "" :amend t))
        (is (equal '("feat: a, again") (last-subjects work)))
        (is (equal "a.lisp
b.lisp
"
                   (run-git work "ls-tree" "--name-only" "HEAD")))))))

(test commit-and-share-pushes-and-syncs
  "Commit & Push sends the commit to the remote, Commit & Sync does too,
and a push with nowhere to go says what failed after the commit was
made."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp" "b.lisp")))
      (let ((work (tree-path root "work"))
            (remote (tree-path root "remote.git")))
        (run-git root "init" "--bare" "-q" "remote.git")
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (multiple-value-bind (status problem)
            (commit-and-share work "feat: a" :push)
          (is (eq :committed status))
          (is (plusp (length problem))))
        (run-git work "remote" "add" "origin" remote)
        (run-git work "push" "-q" "-u" "origin" "HEAD")
        (run-git work "add" "b.lisp")
        (is (eq :done (commit-and-share work "feat: b" :push)))
        (is (equal '("feat: b" "feat: a") (last-subjects remote)))
        (run-git work "commit" "-q" "--allow-empty" "-m" "feat: c")
        (is (sync-repository work))
        (is (equal '("feat: c" "feat: b" "feat: a")
                   (last-subjects remote)))))))

(test force-push-replaces-an-amended-commit
  "After the last commit is amended, a plain push fails and a force push
replaces the commit on the remote."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp" "b.lisp")))
      (let ((work (tree-path root "work"))
            (remote (tree-path root "remote.git")))
        (run-git root "init" "--bare" "-q" "remote.git")
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (is (eq :done (commit-and-share work "feat: a" :commit)))
        (run-git work "remote" "add" "origin" remote)
        (run-git work "push" "-q" "-u" "origin" "HEAD")
        (run-git work "add" "b.lisp")
        (is (eq :done (commit-and-share work "feat: b" :amend)))
        (is (null (push-repository work)))
        (is (push-repository work :force t))
        (is (equal '("feat: b") (last-subjects remote)))))))

(test the-changes-section-has-a-box-to-commit-with
  "A section of changes in a repository has a composer whose first choice
is Commit, with the message it holds, and has none without a repository."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp") ("plain" "b.lisp")))
      (let* ((work (tree-path root "work"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () work)))
             (section (first (basket-members basket)))
             (graph (second (basket-members basket))))
        (is (null (basket-composer section)))
        (initialize-repository work)
        (is (null (basket-composer graph)))
        (is (equal '("Commit" (:command :commit))
                   (composer-main (basket-composer section))))
        (is (equal '(("Commit" "Commit (Amend)")
                     ("Commit & Push" "Commit & Sync"))
                   (mapcar (lambda (group) (mapcar #'first group))
                           (composer-groups (basket-composer section)))))
        (setf (setting :commit-pushes) t)
        (unwind-protect
             (is (equal '("Commit & Push" (:command :commit-push))
                        (composer-main (basket-composer section))))
          (setf (setting :commit-pushes) nil))
        (setf (yogit-section-amending section) t)
        (is (equal '("Amend" (:command :commit-amend))
                   (composer-main (basket-composer section))))
        (setf (yogit-section-amending section) nil)
        (is (equal "" (yogit-section-message section)))
        (setf (basket-field-value section :message) "feat: a")
        (is (equal "feat: a" (basket-field-value section :message)))))))

(test yogit-counts-the-changed-files-and-tells-its-watchers
  "The count of the changed files is NIL with no repository, follows the
repository, and is told to the watchers only when it changes."
  (with-git
    (with-temp-tree (root '(("app" "a.lisp")))
      (let* ((app (tree-path root "app"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () app)))
             (told '()))
        (watch-yogit-count basket (lambda (count) (push count told)))
        (is (null (update-yogit-count basket)))
        (is (null told))
        (initialize-repository app)
        (is (eql 1 (update-yogit-count basket)))
        (update-yogit-count basket)
        (is (equal '(1) told))
        (is (eql 1 (yogit-basket-count basket)))))))


(test parse-status-reads-ahead-and-behind
  "What the branch is ahead and behind of its upstream is read, and is
NIL when it follows none."
  (is (equal '(2 . 1)
             (nth-value 2 (parse-status
                           (nul-join "# branch.head main"
                                     "# branch.upstream origin/main"
                                     "# branch.ab +2 -1")))))
  (is (null (nth-value 2 (parse-status (nul-join "# branch.head main"))))))

(test sync-label-names-what-is-behind-and-ahead
  "The label has the commits to bring in, then those to send, and leaves
out what is none."
  (is (equal (format nil "Sync Changes 1~A 2~A" (code-char #x2193)
                     (code-char #x2191))
             (sync-label 2 1)))
  (is (equal (format nil "Sync Changes 3~A" (code-char #x2191))
             (sync-label 3 0)))
  (is (equal (format nil "Sync Changes 4~A" (code-char #x2193))
             (sync-label 0 4))))

(test the-last-message-is-the-one-to-amend
  "The last message is the one of the last commit, with its lines, and is
NIL before there is a commit."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (make-committer work)
        (is (null (last-commit-message work)))
        (stage-all work)
        (is (commit-changes work (format nil "feat: a~%~%More of it.")))
        (is (equal (format nil "feat: a~%~%More of it.")
                   (last-commit-message work)))))))

(test the-button-syncs-when-nothing-is-changed-and-the-branch-is-ahead
  "With a commit to send and nothing changed the button syncs; a changed
file brings back the commit button."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp") ("remote" "x")))
      (let* ((work (tree-path root "work"))
             (remote (tree-path root "remote"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () work)))
             (section (first (basket-members basket))))
        (run-git remote "init" "--bare")
        (initialize-repository work)
        (make-committer work)
        (stage-all work)
        (is (commit-changes work "feat: a"))
        (run-git work "remote" "add" "origin" remote)
        (is (nth-value 0 (run-git work "push" "-u" "origin" "HEAD")))
        (basket-items section)
        (is (equal "Commit"
                   (first (composer-main (basket-composer section)))))
        (with-open-file (out (tree-path work "b.lisp") :direction :output)
          (write-string "(x)" out))
        (stage-all work)
        (is (commit-changes work "feat: b"))
        (basket-items section)
        (is (equal (sync-label 1 0)
                   (first (composer-main (basket-composer section)))))
        (with-open-file (out (tree-path work "c.lisp") :direction :output)
          (write-string "(y)" out))
        (basket-items section)
        (is (equal "Commit"
                   (first (composer-main (basket-composer section)))))))))


(test a-section-is-busy-while-work-is-going-on
  "A section says it is busy when it is told it is, and only then."
  (let ((section (first (basket-members
                         (make-instance 'yogit-basket
                                        :directory-function
                                        (constantly nil))))))
    (is (not (basket-busy-p section)))
    (setf (yogit-section-busy section) t)
    (is (basket-busy-p section))
    (setf (yogit-section-busy section) nil)
    (is (not (basket-busy-p section)))))

(test the-commit-is-told-of-before-the-rest-is-done
  "The function for after the commit is called once, after a commit that
was made, and not when there is nothing to commit."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work"))
            (calls 0))
        (initialize-repository work)
        (make-committer work)
        (is (null (commit-and-share work "feat: none" :commit
                                    :after-commit (lambda () (incf calls)))))
        (is (= 0 calls))
        (stage-all work)
        (is (eq :done (commit-and-share work "feat: a" :commit
                                        :after-commit
                                        (lambda () (incf calls)))))
        (is (= 1 calls))))))


(test a-tag-is-made-and-sent-to-the-remote-of-the-branch
  "An annotated tag, with words, and a plain one, without, are made on the
commit checked out and are on the remote afterwards; a name taken or
not fit for a tag is refused."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work"))
            (remote (tree-path root "remote.git")))
        (run-git root "init" "--bare" "-q" "remote.git")
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (is (eq :done (commit-and-share work "feat: a" :commit)))
        (is (equal "origin" (tag-remote work)))
        (run-git work "remote" "add" "origin" remote)
        (run-git work "push" "-q" "-u" "origin" "HEAD")
        (is (tag-and-push work "v1.0.0" "first release"))
        (is (tag-and-push work "v1.0.1" ""))
        (is (equal "tag" (string-trim
                          '(#\Newline)
                          (run-git remote "cat-file" "-t" "v1.0.0"))))
        (is (equal "commit" (string-trim
                             '(#\Newline)
                             (run-git remote "cat-file" "-t" "v1.0.1"))))
        (is (null (tag-and-push work "v1.0.0" "again")))
        (is (null (tag-and-push work "-bad" "")))
        (is (null (tag-and-push work "a b" "")))
        (is (null (tag-and-push work "" "")))))))

(test a-tag-that-cannot-be-sent-says-it-was-made
  "With no remote to send to, the tag stays and what is said tells so."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work")))
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (is (eq :done (commit-and-share work "feat: a" :commit)))
        (multiple-value-bind (done problem)
            (tag-and-push work "v0.0.1" "x")
          (is (null done))
          (is (search "was made but not sent" problem)))
        (is (search "v0.0.1" (run-git work "tag" "--list")))))))


(test every-tag-is-sent-together
  "Tags made on their own are on the remote after they are all pushed."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let ((work (tree-path root "work"))
            (remote (tree-path root "remote.git")))
        (run-git root "init" "--bare" "-q" "remote.git")
        (initialize-repository work)
        (make-committer work)
        (run-git work "add" "a.lisp")
        (is (eq :done (commit-and-share work "feat: a" :commit)))
        (run-git work "remote" "add" "origin" remote)
        (run-git work "push" "-q" "-u" "origin" "HEAD")
        (run-git work "tag" "-a" "-m" "one" "v1")
        (run-git work "tag" "v2")
        (is (equal "" (run-git remote "tag" "--list")))
        (is (push-tags work))
        (is (equal (format nil "v1~%v2~%")
                   (run-git remote "tag" "--list")))))))


(test the-commit-button-rests-when-nothing-is-changed
  "The button to commit is enabled with something changed, and is not with
nothing changed."
  (with-git
    (with-temp-tree (root '(("work" "a.lisp")))
      (let* ((work (tree-path root "work"))
             (basket (make-instance 'yogit-basket
                                    :directory-function
                                    (lambda () work)))
             (section (first (basket-members basket))))
        (initialize-repository work)
        (make-committer work)
        (basket-items section)
        (is (composer-enabled (basket-composer section)))
        (stage-all work)
        (is (commit-changes work "feat: a"))
        (basket-items section)
        (is (equal "Commit"
                   (first (composer-main (basket-composer section)))))
        (is (not (composer-enabled (basket-composer section))))))))
