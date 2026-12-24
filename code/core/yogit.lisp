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
asking git. INITIALIZE-REPOSITORY makes one.

The basket of the view, a YOGIT-BASKET, has two sections, Changes and
Graph, once there is a repository. With none it has a splash, a line
that says so with the way to make one, as the source control view of VS
Code has, and the sections are left out."))

(in-package :yogi/core/yogit)

;;; Code:

;;; The git program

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
                       :environment (cons "LC_ALL=C"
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
