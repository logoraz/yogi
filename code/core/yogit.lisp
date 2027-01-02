(defpackage :yogi/core/yogit
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/basket
                #:basket
                #:basket-composer
                #:basket-field-value
                #:basket-busy-p
                #:basket-items
                #:basket-members
                #:basket-note
                #:basket-opened
                #:basket-note-heading-p
                #:basket-room-role
                #:basket-shares-room-p
                #:basket-shape
                #:basket-splash
                #:directory-p
                #:item
                #:item-action
                #:item-branch-p
                #:item-count
                #:item-children
                #:item-detail
                #:item-heading-p
                #:item-key
                #:item-open-p
                #:item-path
                #:make-composer
                #:nested-basket)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/files
                #:join-path
                #:normalize-path
                #:parent-directory)
  (:export #:run-git
           #:*git-environment*
           #:clone-repository
           #:clone-failure-message
           #:repository-name
           #:git-version
           #:git-available-p
           #:forget-git-version
           #:repository-root
           #:initialize-repository
           #:change
           #:make-change
           #:change-group
           #:change-code
           #:change-path
           #:change-from
           #:change-commit
           #:fetch-repository
           #:pull-repository
           #:yogit-section-items
           #:yogit-section-busy
           #:yogit-section-limit
           #:yogit-section-all-refs
           #:parse-status
           #:repository-changes
           #:stage-change
           #:unstage-change
           #:discard-change
           #:staged-changes-p
           #:blank-p
           #:stage-all
           #:commit-changes
           #:last-commit-message
           #:yogit-section-amending
           #:yogit-section-sync
           #:sync-label
           #:push-repository
           #:tag-remote
           #:create-tag
           #:push-tag
           #:push-tags
           #:tag-and-push
           #:sync-repository
           #:commit-and-share
           #:yogit-basket-changes
           #:yogit-basket-graph
           #:yogit-basket-count
           #:update-yogit-count
           #:watch-yogit-count
           #:yogit-section-message
           #:change-item
           #:make-change-item
           #:section-root
           #:split-lines
           #:split-nul
           #:change-item-change
           #:change-item-root
           #:change-item-owner
           #:group-item
           #:group-item-group
           #:stage-changes
           #:unstage-changes
           #:discard-changes
           #:yogit-basket
           #:yogit-basket-directory
           #:yogit-basket-directory-function
           #:yogit-basket-repository
           #:yogit-section
           #:yogit-section-kind)
  (:documentation "Source control, which yogi calls Yogit: the view of
the rail that shows the changes and the history of the Git repository
that the directory at hand is in. It is made of the git program, which
does the work; what yogi has of its own is what to ask it and how to read
what it says, so that a new version of git, with what it adds, needs
nothing here. None of it knows of a toolkit.

RUN-GIT runs git in a directory and says what it printed. REPOSITORY-ROOT
finds the repository a path is in, by the .git that it has, without
asking git. INITIALIZE-REPOSITORY makes one, and CLONE-REPOSITORY fetches
one, with no question asked of the user: git is run so that it cannot wait
for a password, and what it says when it fails is made short and, when
that is what went wrong, the user is told to set up SSH.

The basket of the view, a YOGIT-BASKET, has two sections, Changes and
Graph, once there is a repository. With none it has a splash, a line
that says so with the way to make one, as the source control view of VS
Code has, and the sections are left out."))

(in-package :yogi/core/yogit)

;;; Code:

;;; The git program

(defvar *git-environment* '()
  "Variables, as NAME=VALUE strings, that RUN-GIT adds to the environment
of git.")

(defun run-git (directory &rest arguments)
  "Run git in DIRECTORY with ARGUMENTS, in the language of git that has no
translation, so that what it says can be read by a program. Return what it
printed as a string, then what it said on its error output, then its
exit code, which is NIL when git could not be run at all, as when there
is none."
  (handler-case
      (let* ((output (make-string-output-stream))
             (errors (make-string-output-stream))
             (process (sb-ext:run-program
                       "git" (list* "-C" directory arguments)
                       :search t :input nil
                       :output output :error errors
                       :environment (append *git-environment*
                                            (list "LC_ALL=C")
                                            (sb-ext:posix-environ)))))
        (values (get-output-stream-string output)
                (string-trim '(#\Newline #\Space)
                             (get-output-stream-string errors))
                (sb-ext:process-exit-code process)))
    (error (condition)
      (values "" (princ-to-string condition) nil))))

(defvar *git-version* :unknown
  "The version of the git program as a string, NIL when there is none,
or :UNKNOWN until it has been asked for.")

(defun forget-git-version ()
  "Ask for the version of git again the next time it is wanted, as when
git has been installed since."
  (setf *git-version* :unknown))

(defun parse-git-version (text)
  "Return the version in TEXT, what git prints for --version, such as
git version 2.47.1, or NIL when TEXT does not have one."
  (let* ((prefix "git version ")
         (start (search prefix text)))
    (when start
      (let* ((from (+ start (length prefix)))
             (end (or (position-if (lambda (char)
                                     (member char '(#\Space #\Newline)))
                                   text :start from)
                      (length text))))
        (and (< from end) (subseq text from end))))))

(defun git-version ()
  "Return the version of the git program as a string, such as 2.47.1, or
NIL when there is no git. It is asked once, and kept."
  (when (eq *git-version* :unknown)
    (multiple-value-bind (output errors code)
        (run-git "/" "--version")
      (declare (ignore errors))
      (setf *git-version* (and (eql code 0) (parse-git-version output)))))
  *git-version*)

(defun git-available-p ()
  "True when there is a git program to run."
  (and (git-version) t))


;;; Repositories

(defun repository-root (path)
  "Return the root of the Git repository that PATH, a file or a directory,
is in: the nearest directory above it, itself when it is one, that has a
.git, a directory or, in a worktree or a submodule, a file. Return NIL
when there is none. Git is not asked."
  (loop :for directory := (let ((path (normalize-path path)))
                            (if (directory-p path)
                                path
                                (parent-directory path)))
          :then (parent-directory directory)
        :while (and directory (string/= directory "/"))
        :when (ignore-errors (psx:stat (join-path directory ".git")))
          :return directory))

(defun initialize-repository (directory)
  "Make a Git repository of DIRECTORY, with git init. Return the
directory, or NIL and what git said when it could not be done."
  (cond ((not (git-available-p))
         (values nil "git was not found"))
        (t
         (multiple-value-bind (output errors code)
             (run-git directory "init")
           (declare (ignore output))
           (if (eql code 0)
               directory
               (values nil (if (plusp (length errors))
                               errors
                               "git init did not work")))))))


;;; Cloning

(defun repository-name (url)
  "Return the name that a clone of the repository at URL goes by: the last
part of it, with no .git at its end, as git names it, or NIL when there is
none. URL may be a path, an address or the form git@host:owner/name."
  (let* ((trimmed (string-right-trim "/" (string-trim " " url)))
         (end (length trimmed))
         (bare (if (and (> end 4) (string= ".git" trimmed :start2 (- end 4)))
                   (subseq trimmed 0 (- end 4))
                   trimmed))
         (cut (position-if (lambda (char) (member char '(#\/ #\:)))
                           bare :from-end t))
         (name (subseq bare (if cut (1+ cut) 0))))
    (and (plusp (length name)) name)))

(defun git-error-lines (text)
  "Return what matters in TEXT, what git said on its error output: the
lines that say fatal or error, or the last line when there are none, as
one line."
  (let* ((lines (remove "" (mapcar (lambda (line)
                                     (string-trim '(#\Space #\Return) line))
                                   (split-lines text))
                        :test #'string=))
         (matters (remove-if-not (lambda (line)
                                   (or (search "fatal:" line)
                                       (search "error:" line)
                                       (search "ERROR:" line)))
                                 lines)))
    (format nil "~{~A~^ ~}" (or matters (last lines)))))

(defun split-lines (text)
  "Return the lines of TEXT as a list of strings."
  (loop :with start := 0
        :for end := (position #\Newline text :start start)
        :collect (subseq text start end)
        :while end
        :do (setf start (1+ end))))

(defun clone-failure-message (text &optional (what "git clone"))
  "Return what to tell the user when a clone failed and git said TEXT:
what matters of it, and, when the failure was one of signing in or of
trusting a host, what to set up, as git cannot ask here. WHAT is the
command that is said not to have worked when git said nothing."
  (let* ((matters (git-error-lines text))
         (hint (cond ((search "Host key verification failed" matters)
                      "Connect to the host once with ssh to trust it.")
                     ((or (search "Permission denied" matters)
                          (search "terminal prompts disabled" matters)
                          (search "could not read" matters)
                          (search "Authentication failed" matters))
                      (concatenate 'string
                                   "Set up SSH, with an ssh-agent that "
                                   "holds your key, or a git credential "
                                   "helper for HTTPS.")))))
    (cond ((zerop (length matters))
           (format nil "~A did not work" what))
          (hint (format nil "~A ~A" matters hint))
          (t matters))))

(defun clone-environment (directory)
  "Return what to add to the environment of git so that a clone never
waits to be asked something: no questions at a terminal, and ssh that
does not ask for a password, which leaves the ssh-agent, or the
credential helpers of git, to sign in. The ssh command of the user, if
there is one, is kept, with that added."
  (let ((ssh (or (sb-posix:getenv "GIT_SSH_COMMAND")
                 (let ((configured (string-trim
                                    '(#\Newline #\Space)
                                    (run-git directory "config" "--get"
                                             "core.sshCommand"))))
                   (and (plusp (length configured)) configured))
                 "ssh")))
    (list "GIT_TERMINAL_PROMPT=0"
          (concatenate 'string "GIT_SSH_COMMAND=" ssh
                       " -o BatchMode=yes"))))

(defun clone-repository (url directory)
  "Clone the repository at URL into a directory of its own name in
DIRECTORY, which is there. Return the path of the clone, or NIL and what
to tell the user when it could not be done. It may take long, so it is for
a thread of its own."
  (let ((name (repository-name url)))
    (cond ((not (git-available-p))
           (values nil "git was not found"))
          ((null name)
           (values nil (format nil "Cannot tell a name from ~A" url)))
          (t
           (let ((*git-environment* (clone-environment directory)))
             (multiple-value-bind (output errors code)
                 (run-git directory "clone" "--" url name)
               (declare (ignore output))
               (if (eql code 0)
                   (normalize-path (join-path directory name))
                   (values nil (clone-failure-message errors)))))))))


;;; Changes

(defstruct (change (:copier nil))
  "One change of the working tree. GROUP says where it is as Magit lists
it: :UNTRACKED, :UNSTAGED or :STAGED, or :COMMIT for a file that a
commit changed, COMMIT being the full hash of that commit. CODE is the
letter of what was done: M, A, D, R, C, T, U for a conflict, or ? for a
file git does not know. PATH is relative to the root of the repository,
and FROM is where a renamed or copied file came from, or NIL."
  (group :unstaged :type (member :untracked :unstaged :staged :commit)
         :read-only t)
  (code #\M :type character :read-only t)
  (path "" :type string :read-only t)
  (from nil :read-only t)
  (commit nil :read-only t))

(defun split-nul (text)
  "Return the pieces of TEXT between the NUL characters in it, with no
empty piece at the end."
  (let ((pieces '())
        (start 0))
    (loop :for end := (position (code-char 0) text :start start)
          :while end
          :do (push (subseq text start end) pieces)
              (setf start (1+ end)))
    (when (< start (length text))
      (push (subseq text start) pieces))
    (nreverse pieces)))

(defun fields-of (record count)
  "Return the first COUNT minus one space separated fields of RECORD, and
the rest of it, which is a path and may have spaces, as COUNT strings."
  (let ((fields '())
        (start 0))
    (dotimes (index (1- count))
      (let ((end (position #\Space record :start start)))
        (unless end
          (return-from fields-of nil))
        (push (subseq record start end) fields)
        (setf start (1+ end))))
    (push (subseq record start) fields)
    (nreverse fields)))

(defun status-changes (code path from)
  "Return the changes that the two letters CODE, the state in the index
and the state in the working tree, make for PATH: one that is staged when
the first is not a dot, and one that is not when the second is not."
  (let ((changes '()))
    (unless (char= (char code 0) #\.)
      (push (make-change :group :staged :code (char code 0) :path path
                         :from from)
            changes))
    (unless (char= (char code 1) #\.)
      (push (make-change :group :unstaged :code (char code 1) :path path
                         :from from)
            changes))
    (nreverse changes)))

(defun read-branch-counts (text)
  "Read TEXT, as +3 -1, which git status has after # branch.ab, and
return the commits ahead and behind of the upstream as (AHEAD . BEHIND),
or NIL when it is not that."
  (let* ((space (position #\Space text))
         (ahead (and space (parse-integer text :end space :junk-allowed t)))
         (behind (and space (parse-integer text :start (1+ space)
                                                :junk-allowed t))))
    (and ahead behind (cons (abs ahead) (abs behind)))))

(defun parse-status (output)
  "Read OUTPUT, what git status --porcelain=v2 -z --branch printed, and
return the list of its changes, as CHANGE structures, in the order of
git, the name of the branch, or NIL when none is checked out, and, when
it follows an upstream, the commits it is ahead and behind of it, as
(AHEAD . BEHIND)."
  (let ((changes '())
        (branch nil)
        (counts nil)
        (pieces (split-nul output)))
    (loop :while pieces
          :do (let* ((record (pop pieces))
                     (kind (and (plusp (length record)) (char record 0))))
                (case kind
                  (#\#
                   (let ((prefix "# branch.head ")
                         (ahead "# branch.ab "))
                     (when (eql 0 (search prefix record))
                       (let ((name (subseq record (length prefix))))
                         (setf branch (and (string/= name "(detached)")
                                           name))))
                     (when (eql 0 (search ahead record))
                       (setf counts (read-branch-counts
                                     (subseq record (length ahead)))))))
                  (#\1
                   (destructuring-bind (&optional type code &rest more)
                       (fields-of record 9)
                     (declare (ignore type))
                     (when code
                       (setf changes
                             (append (reverse (status-changes
                                               code (car (last more)) nil))
                                     changes)))))
                  (#\2
                   (destructuring-bind (&optional type code &rest more)
                       (fields-of record 10)
                     (declare (ignore type))
                     (let ((from (pop pieces)))
                       (when code
                         (setf changes
                               (append (reverse (status-changes
                                                 code (car (last more))
                                                 from))
                                       changes))))))
                  (#\u
                   (destructuring-bind (&optional type code &rest more)
                       (fields-of record 11)
                     (declare (ignore type code))
                     (when more
                       (push (make-change :group :unstaged :code #\U
                                          :path (car (last more)))
                             changes))))
                  (#\?
                   (push (make-change :group :untracked :code #\?
                                      :path (subseq record 2))
                         changes))))
          )
    (values (nreverse changes) branch counts)))

(defun repository-changes (root)
  "Return the changes of the repository at ROOT, as git status has them,
the name of its branch and what it is ahead and behind of its upstream,
as PARSE-STATUS has them. Untracked files are listed one by one."
  (multiple-value-bind (output errors code)
      (run-git root "--no-optional-locks" "status" "--porcelain=v2" "-z"
               "--branch" "--untracked-files=all")
    (declare (ignore errors))
    (if (eql code 0)
        (parse-status output)
        (values '() nil nil))))

(defun git-step (root &rest arguments)
  "Run git in ROOT with ARGUMENTS. Return true, or NIL and what git said
when it did not work."
  (multiple-value-bind (output errors code) (apply #'run-git root arguments)
    (declare (ignore output))
    (if (eql code 0)
        t
        (values nil (if (plusp (length errors))
                        errors
                        "git did not work")))))

(defun head-p (root)
  "True when the repository at ROOT has a commit to compare with."
  (eql 0 (nth-value 2 (run-git root "rev-parse" "--verify" "-q" "HEAD"))))

(defun change-paths (change)
  "Return the paths a git command has to be given for CHANGE: the file,
and where it came from when it was renamed."
  (remove nil (list (change-from change) (change-path change))))

(defun stage-change (root change)
  "Put CHANGE of the repository at ROOT in the index. Return true, or NIL
and what git said."
  (apply #'git-step root "add" "--" (change-paths change)))

(defun unstage-change (root change)
  "Take CHANGE of the repository at ROOT out of the index, leaving the
file as it is. Return true, or NIL and what git said."
  (if (head-p root)
      (apply #'git-step root "restore" "--staged" "--"
             (change-paths change))
      (apply #'git-step root "rm" "--cached" "-q" "--"
             (change-paths change))))

(defun discard-change (root change)
  "Give up CHANGE of the repository at ROOT, for good: a file git does not
know is deleted, and one it does is made what the index has. Return true,
or NIL and what git said."
  (if (eq (change-group change) :untracked)
      (git-step root "clean" "-f" "-q" "--" (change-path change))
      (git-step root "restore" "--" (change-path change))))

(defun changes-paths (changes)
  "Return the paths a git command has to be given for CHANGES, a list."
  (loop :for change :in changes
        :append (change-paths change)))

(defun stage-changes (root changes)
  "Put CHANGES, a list, of the repository at ROOT in the index, with one
run of git. Return true, or NIL and what git said."
  (if changes
      (apply #'git-step root "add" "--" (changes-paths changes))
      t))

(defun unstage-changes (root changes)
  "Take CHANGES, a list, of the repository at ROOT out of the index,
leaving the files as they are. Return true, or NIL and what git said."
  (cond ((null changes) t)
        ((head-p root)
         (apply #'git-step root "restore" "--staged" "--"
                (changes-paths changes)))
        (t
         (apply #'git-step root "rm" "--cached" "-q" "--"
                (changes-paths changes)))))

(defun discard-changes (root changes)
  "Give up CHANGES, a list, of the repository at ROOT, for good, as
DISCARD-CHANGE does for one. Return true, or NIL and what git said."
  (let ((new (remove :untracked changes :key #'change-group
                                        :test-not #'eq))
        (old (remove :untracked changes :key #'change-group)))
    (multiple-value-bind (done problem)
        (if new
            (apply #'git-step root "clean" "-f" "-q" "--"
                   (mapcar #'change-path new))
            t)
      (cond ((not done) (values nil problem))
            (old (apply #'git-step root "restore" "--"
                        (mapcar #'change-path old)))
            (t t)))))

(defun staged-changes-p (root)
  "True when the repository at ROOT has something in the index to commit."
  (and (find :staged (repository-changes root) :key #'change-group) t))

(defun stage-all (root)
  "Put every change of the repository at ROOT in the index. Return true,
or NIL and what git said."
  (git-step root "add" "-A"))


;;; Commits

(defun blank-p (text)
  "True when TEXT has nothing in it but white space."
  (every (lambda (char)
           (member char '(#\Space #\Tab #\Newline #\Return)))
         text))

(defun commit-changes (root message &key amend)
  "Commit what is in the index of the repository at ROOT with MESSAGE.
With AMEND the last commit is made again instead, and keeps its message
when MESSAGE is blank. Return true, or NIL and what to tell the user."
  (cond
    ((and (not amend) (blank-p message))
     (values nil "There is no message to commit with"))
    (t
     (multiple-value-bind (output errors code)
         (apply #'run-git root "commit"
                (append (and amend (list "--amend"))
                        (if (blank-p message)
                            (list "--no-edit")
                            (list "-m" (string-trim
                                        '(#\Space #\Tab #\Newline
                                          #\Return)
                                        message)))))
       (if (eql code 0)
           t
           (values nil
                   (let ((matters (git-error-lines
                                   (format nil "~A~%~A" errors output))))
                     (if (zerop (length matters))
                         "git commit did not work"
                         matters))))))))

(defun last-commit-message (root)
  "Return the message of the last commit of the repository at ROOT, with
no blank space around it, or NIL when it has no commit."
  (multiple-value-bind (output errors code)
      (run-git root "log" "-1" "--format=%B")
    (declare (ignore errors))
    (and (eql code 0)
         (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  output)))
           (and (plusp (length text)) text)))))

(defun push-repository (root &key force)
  "Send the commits of the repository at ROOT to where its branch goes.
With FORCE, replace what is there, as long as nobody else has put anything
on it that was not brought in. Return true, or NIL and what to tell the
user. It may take long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (if force
            (run-git root "push" "--force-with-lease")
            (run-git root "push"))
      (declare (ignore output))
      (if (eql code 0)
          t
          (values nil (clone-failure-message errors "git push"))))))

(defun tag-remote (root)
  "Return the name of the remote that the branch of the repository at
ROOT goes to, which is what the graph pushes to, or origin when the
branch has none set."
  (let* ((branch (string-trim '(#\Newline #\Space)
                              (run-git root "symbolic-ref" "--quiet"
                                       "--short" "HEAD")))
         (remote (and (plusp (length branch))
                      (string-trim
                       '(#\Newline #\Space)
                       (run-git root "config" "--get"
                                (format nil "branch.~A.remote" branch))))))
    (if (and remote (plusp (length remote)) (string/= remote "."))
        remote
        "origin")))

(defun create-tag (root name message)
  "Make the tag NAME on the commit that is checked out in the repository
at ROOT, an annotated one with the words MESSAGE, or a plain one when
MESSAGE is empty. Return true, or NIL and what to tell the user."
  (cond ((or (zerop (length name)) (char= (char name 0) #\-)
             (not (eql 0 (nth-value
                          2 (run-git root "check-ref-format"
                                     (format nil "refs/tags/~A" name))))))
         (values nil (format nil "~S is not a name for a tag" name)))
        ((plusp (length message))
         (git-step root "tag" "-a" "-m" message name))
        (t (git-step root "tag" name))))

(defun push-tag (root name)
  "Send the tag NAME of the repository at ROOT to the remote that
TAG-REMOTE names. Return true, or NIL and what to tell the user. It may
take long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (run-git root "push" (tag-remote root)
                 (format nil "refs/tags/~A" name))
      (declare (ignore output))
      (if (eql code 0)
          t
          (values nil (clone-failure-message errors "git push"))))))

(defun push-tags (root)
  "Send every tag of the repository at ROOT that the remote that
TAG-REMOTE names does not have. Return true, or NIL and what to tell the
user. It may take long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (run-git root "push" (tag-remote root) "--tags")
      (declare (ignore output))
      (if (eql code 0)
          t
          (values nil (clone-failure-message errors "git push"))))))

(defun tag-and-push (root name message)
  "Make the tag NAME, as CREATE-TAG does with MESSAGE, and send it with
PUSH-TAG. Return true, or NIL and what to tell the user, which says that
the tag was made when only the sending failed."
  (multiple-value-bind (made problem) (create-tag root name message)
    (if made
        (multiple-value-bind (sent trouble) (push-tag root name)
          (if sent
              t
              (values nil (format nil "~A was made but not sent: ~A"
                                  name trouble))))
        (values nil problem))))

(defun sync-repository (root)
  "Bring in what the repository at ROOT is behind by, and then send what
it is ahead by, as the Sync of VS Code does. Return true, or NIL and what
to tell the user. It may take long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (run-git root "pull" "--no-edit")
      (declare (ignore output))
      (if (eql code 0)
          (push-repository root)
          (values nil (clone-failure-message errors "git pull"))))))

(defun fetch-repository (root)
  "Bring in what every remote of the repository at ROOT has, without
changing the branch. Return true, or NIL and what to tell the user. It may
take long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (run-git root "fetch" "--all" "--prune")
      (declare (ignore output))
      (if (eql code 0)
          t
          (values nil (clone-failure-message errors "git fetch"))))))

(defun pull-repository (root)
  "Bring in what the repository at ROOT is behind by, and merge it into
the branch. Return true, or NIL and what to tell the user. It may take
long, so it is for a thread of its own."
  (let ((*git-environment* (clone-environment root)))
    (multiple-value-bind (output errors code)
        (run-git root "pull" "--no-edit")
      (declare (ignore output))
      (if (eql code 0)
          t
          (values nil (clone-failure-message errors "git pull"))))))

(defun commit-and-share (root message mode &key after-commit)
  "Commit in the repository at ROOT with MESSAGE, and then do what MODE
says: :COMMIT nothing more, :AMEND to make the last commit again,
:PUSH to push, :SYNC to sync. AFTER-COMMIT, a function of no arguments, is
called once the commit is made, before the rest. Return :DONE when all was
done, :COMMITTED and what to tell the user when the commit was made and the
rest was not, or NIL and what to tell the user when there is no commit."
  (multiple-value-bind (done problem)
      (commit-changes root message :amend (eq mode :amend))
    (cond
      ((not done)
       (values nil problem))
      (t
       (when after-commit
         (funcall after-commit))
       (multiple-value-bind (shared problem)
           (case mode
             (:push (push-repository root))
             (:sync (sync-repository root))
             (t t))
         (if shared
             :done
             (values :committed problem)))))))


(defclass group-item (item)
  ((group :initarg :group :reader group-item-group)
   (members :initarg :members :reader group-item-members))
  (:documentation "A section of the list of changes, Untracked files,
Unstaged changes or Staged changes, that can be shut, over the changes of
its group."))

(defmethod item-action ((item group-item))
  (list :toggle))

(defmethod item-count ((item group-item))
  (length (group-item-members item)))

(defmethod item-branch-p ((item group-item))
  t)

(defmethod item-open-p ((item group-item))
  t)

(defmethod item-children ((item group-item))
  (group-item-members item))

(defclass change-item (item)
  ((change :initarg :change :reader change-item-change)
   (root :initarg :root :reader change-item-root)
   (owner :initarg :owner :reader change-item-owner
          :documentation "The section that lists it, to tell to look
again after it is done something to."))
  (:documentation "A change of the working tree, as a row: the file, and
what was done to it."))

(defmethod item-key ((item change-item))
  (format nil "~(~A~):~A" (change-group (change-item-change item))
          (change-path (change-item-change item))))

(defmethod item-detail ((item change-item))
  (let* ((path (change-path (change-item-change item)))
         (slash (position #\/ path :from-end t)))
    (and slash (subseq path 0 slash))))

(defun make-change-item (owner root change)
  "Return the row for CHANGE, of the repository at ROOT, that the section
OWNER lists: the name of its file, with its folder as the detail."
  (make-instance 'change-item
                 :change change :root root :owner owner
                 :name (let ((path (change-path change)))
                         (subseq path (1+ (or (position #\/ path
                                                        :from-end t)
                                              -1))))
                 :path (join-path root (change-path change))
                 :icon "text-x-generic-symbolic"))

(defparameter *group-titles*
  '((:untracked . "Untracked files")
    (:unstaged . "Unstaged changes")
    (:staged . "Staged changes"))
  "The headings of the groups of changes, in the order that Magit lists
them.")

(defun change-groups (section root changes)
  "Return the items of the Changes of SECTION, for CHANGES of the
repository at ROOT: a group that can be shut for each that has any, with
its changes under it, in the order of *GROUP-TITLES*. A group that has none
is forgotten as shut, so that it is open when it has changes again."
  (loop :for (group . title) :in *group-titles*
        :for members := (remove group changes :key #'change-group
                                              :test-not #'eq)
        :unless members
          :do (remhash title (basket-opened section))
        :when members
          :collect (make-instance
                    'group-item
                    :group group
                    :name title
                    :path title
                    :members
                    (mapcar (lambda (change)
                              (make-change-item section root change))
                            members))))


;;; The basket

(defclass yogit-section (basket)
  ((kind :initarg :kind :reader yogit-section-kind
         :documentation "What the section lists: :CHANGES or :GRAPH.")
   (owner :initform nil :accessor yogit-section-owner
          :documentation "The YOGIT-BASKET that the section is a member
of, which tells where the repository is.")
   (message :initform "" :accessor yogit-section-message
            :documentation "What is written in the box to commit with.")
   (busy :initform nil :accessor yogit-section-busy
         :documentation "True while a commit, a push, a pull or a sync that
this section shows is being done.")
   (amending :initform nil :accessor yogit-section-amending
             :documentation "True while the box holds the message of the
last commit to change it, and the button amends.")
   (sync :initform nil :accessor yogit-section-sync
         :documentation "What the last look at the repository found, as
(CHANGES AHEAD BEHIND): how many files are changed, and the commits that
the branch is ahead and behind of its upstream. NIL when the branch
follows none.")
   (limit :initform 300 :accessor yogit-section-limit
          :documentation "How many commits the graph lists, which grows
when more are asked for.")
   (all-refs :initform nil :accessor yogit-section-all-refs
             :documentation "True when the graph lists the commits of every
branch and remote, and not only those of the branch at hand and what it
follows."))
  (:documentation "One section of the view: the changes of the working
tree, or the graph of the commits."))

(defun section-root (section)
  "Return the root of the repository that SECTION looks at, or NIL."
  (let ((owner (yogit-section-owner section)))
    (and owner (yogit-basket-repository owner))))

(defmethod basket-shape ((section yogit-section))
  :tree)

(defgeneric yogit-section-items (section kind)
  (:documentation "Return the items of SECTION, which lists what KIND
says. The graph is made by YOGI/CORE/COMMITS, which adds its method.")
  (:method ((section yogit-section) kind)
    (declare (ignore kind))
    '()))

(defmethod yogit-section-items ((section yogit-section) (kind (eql :changes)))
  (let ((root (section-root section)))
    (and root (git-available-p)
         (multiple-value-bind (changes branch counts)
             (repository-changes root)
           (setf (yogit-section-sync section)
                 (and (or counts branch)
                      (list (length changes) (if counts (car counts) 0)
                            (if counts (cdr counts) 0))))
           (change-groups section root changes)))))

(defmethod basket-busy-p ((section yogit-section))
  (yogit-section-busy section))

(defmethod basket-items ((section yogit-section))
  (yogit-section-items section (yogit-section-kind section)))

(define-setting :commit-pushes nil
  :type 'boolean :kind :config
  :documentation "True for the Commit button of Yogit, and Ctrl+Enter in
its box, to push the commit as well. Otherwise, as by default, they only
commit, and the menu beside the button has the other ways.")

(defun sync-label (ahead behind)
  "Return the label of the button that syncs: the commits BEHIND to bring
in and the AHEAD to send, each with an arrow, and neither when it is none."
  (with-output-to-string (out)
    (write-string "Sync Changes" out)
    (when (plusp behind)
      (format out " ~D~A" behind (code-char #x2193)))
    (when (plusp ahead)
      (format out " ~D~A" ahead (code-char #x2191)))))

(defun commit-main (section)
  "Return what the button of SECTION does, as (LABEL ACTION): Amend while
the box is for that, Sync Changes when nothing is changed and the branch
is ahead or behind of its upstream, and otherwise Commit & Push while the
setting :COMMIT-PUSHES is true, and Commit when it is not."
  (destructuring-bind (&optional (changes 1) (ahead 0) (behind 0))
      (yogit-section-sync section)
    (cond ((yogit-section-amending section)
           '("Amend" (:command :commit-amend)))
          ((and (zerop changes) (plusp (+ ahead behind)))
           (list (sync-label ahead behind) '(:command :sync-changes)))
          ((setting :commit-pushes)
           '("Commit & Push" (:command :commit-push)))
          (t '("Commit" (:command :commit))))))

(defun commit-idle-p (section main)
  "True when MAIN, what the button of SECTION does, is to commit and
there is nothing changed to commit. Amending and syncing have their own
reasons, and when it is not known what is changed, the button is not
held back."
  (and (member (second main) '((:command :commit) (:command :commit-push))
               :test #'equal)
       (eql 0 (first (yogit-section-sync section)))))

(defun commit-groups ()
  "Return the menu of the commit button, as VS Code groups it: the ways
to commit, and the ways to commit and share, each as (LABEL ACTION)."
  '((("Commit" (:command :commit))
     ("Commit (Amend)" (:command :commit-amend)))
    (("Commit & Push" (:command :commit-push))
     ("Commit & Sync" (:command :commit-sync)))))

(defmethod basket-composer ((section yogit-section))
  (and (eq (yogit-section-kind section) :changes)
       (section-root section)
       (make-composer
        :key :message
        :placeholder (if (yogit-section-amending section)
                         "Message (Ctrl+Enter to amend)"
                         "Message (Ctrl+Enter to commit)")
        :main (commit-main section)
        :groups (commit-groups)
        :enabled (not (commit-idle-p section (commit-main section))))))

(defmethod basket-field-value ((section yogit-section) key)
  (and (eq key :message) (yogit-section-message section)))

(defmethod (setf basket-field-value) (value (section yogit-section) key)
  (when (eq key :message)
    (setf (yogit-section-message section) value)))

(defmethod basket-note ((section yogit-section))
  (ecase (yogit-section-kind section)
    (:changes "No changes")
    (:graph "No commits yet")))

(defmethod basket-note-heading-p ((section yogit-section))
  (not (eq (yogit-section-kind section) :changes)))

(defclass yogit-basket (nested-basket)
  ((directory-function :initarg :directory-function
                       :initform (constantly nil)
                       :reader yogit-basket-directory-function
                       :documentation "A function with no arguments that
returns the directory to find a repository from, or NIL.")
   (count :initform nil :reader yogit-basket-count
          :documentation "How many files are changed in the repository,
or NIL when there is none, as of the last look.")
   (count-watchers :initform '() :accessor yogit-basket-count-watchers
                   :documentation "The functions to call with the count
when it changes."))
  (:default-initargs
   :title "Yogit"
   :members (list (make-instance 'yogit-section :title "Changes"
                                                :kind :changes)
                  (make-instance 'yogit-section :title "Graph"
                                                :kind :graph)))
  (:documentation "The view of source control: the Changes and the Graph
of the repository that the directory of the window is in, or, with no
repository, the way to make one."))

(defmethod basket-shares-room-p ((basket yogit-basket))
  t)

(defmethod basket-room-role ((section yogit-section))
  "The graph is a third of the page high while a section is open over it."
  (and (eq (yogit-section-kind section) :graph) :graph))

(defmethod initialize-instance :after ((basket yogit-basket) &key)
  (dolist (section (basket-members basket))
    (setf (yogit-section-owner section) basket)))

(defun yogit-basket-changes (basket)
  "Return the section of BASKET that lists the changes."
  (find :changes (basket-members basket) :key #'yogit-section-kind))

(defun yogit-basket-graph (basket)
  "Return the section of BASKET that draws the graph."
  (find :graph (basket-members basket) :key #'yogit-section-kind))

(defun watch-yogit-count (basket function)
  "Have FUNCTION called with the count of the changed files of BASKET, or
NIL when it has no repository, whenever that changes."
  (push function (yogit-basket-count-watchers basket))
  basket)

(defun update-yogit-count (basket)
  "Look at the repository of BASKET again and tell those that watch its
count if it changed. Return the count."
  (let* ((root (ignore-errors (yogit-basket-repository basket)))
         (count (and root (git-available-p)
                     (length (ignore-errors (repository-changes root))))))
    (unless (eql count (slot-value basket 'count))
      (setf (slot-value basket 'count) count)
      (dolist (watcher (reverse (yogit-basket-count-watchers basket)))
        (funcall watcher count)))
    count))

(defun yogit-basket-directory (basket)
  "Return the directory that BASKET looks at, or NIL when it has none."
  (funcall (yogit-basket-directory-function basket)))

(defun yogit-basket-repository (basket)
  "Return the root of the repository that BASKET looks at, or NIL when
there is none."
  (let ((directory (yogit-basket-directory basket)))
    (and directory (repository-root directory))))

(defmethod basket-splash ((basket yogit-basket))
  (cond ((not (git-available-p))
         (list "git was not found. Install it to use source control."))
        ((yogit-basket-repository basket) nil)
        (t
         (list (concatenate 'string
                            "The directory has no Git repository. "
                            "Initialize one to turn on source control, "
                            "powered by git.")
               "Initialize Repository"
               '(:command :initialize-repository)))))
