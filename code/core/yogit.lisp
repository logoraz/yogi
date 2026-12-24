(defpackage :yogi/core/yogit
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/basket
                #:basket
                #:basket-items
                #:basket-note
                #:basket-splash
                #:directory-p
                #:nested-basket)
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

(defun clone-failure-message (text)
  "Return what to tell the user when a clone failed and git said TEXT:
what matters of it, and, when the failure was one of signing in or of
trusting a host, what to set up, as git cannot ask here."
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
    (cond ((zerop (length matters)) "git clone did not work")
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


;;; The basket

(defclass yogit-section (basket)
  ((kind :initarg :kind :reader yogit-section-kind
         :documentation "What the section lists: :CHANGES or :GRAPH."))
  (:documentation "One section of the view: the changes of the working
tree, or the graph of the commits."))

(defmethod basket-items ((section yogit-section))
  '())

(defmethod basket-note ((section yogit-section))
  (ecase (yogit-section-kind section)
    (:changes "Changes are not shown yet")
    (:graph "The graph is not shown yet")))

(defclass yogit-basket (nested-basket)
  ((directory-function :initarg :directory-function
                       :initform (constantly nil)
                       :reader yogit-basket-directory-function
                       :documentation "A function with no arguments that
returns the directory to find a repository from, or NIL."))
  (:default-initargs
   :title "Yogit"
   :members (list (make-instance 'yogit-section :title "Changes"
                                                :kind :changes)
                  (make-instance 'yogit-section :title "Graph"
                                                :kind :graph)))
  (:documentation "The view of source control: the Changes and the Graph
of the repository that the directory of the window is in, or, with no
repository, the way to make one."))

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
