(defpackage :yogi-tests/core/extension
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/keymap
                #:command-names
                #:define-command)
  (:import-from :yogi/core/extension
                #:*core-extensions*
                #:*extensions*
                #:*overrides*
                #:define-extension
                #:disable-extension
                #:enable-extension
                #:extension-name
                #:extension-names
                #:extension-origin
                #:extension-icon-file
                #:extension-readme-file
                #:extension-title
                #:extension-override
                #:extension-problem
                #:extension-status
                #:find-extension
                #:install-extension
                #:load-core-extensions
                #:load-extension-state
                #:save-extension-state
                #:start-extension
                #:start-extensions
                #:stop-extension
                #:uninstall-extension
                #:use-extension)
  (:documentation "Tests for YOGI/CORE/EXTENSION."))

(in-package :yogi-tests/core/extension)

;;; Code:

(in-suite core-suite)

(defmacro with-registry (&body body)
  "Run BODY with no extensions and no choices of the user, and the state
file in a directory of its own, so that nothing of the tests stays."
  `(with-temp-tree (root '())
     (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
       (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
         (let ((*extensions* '())
               (*overrides* '()))
           ,@body)))))

(defun status (name)
  "Return the status of the extension NAME."
  (extension-status (find-extension name)))

(defun command-there-p (name)
  "True when the command NAME is defined."
  (and (member name (command-names)) t))

(defun define-with-command (name command &rest options)
  "Define the extension NAME with OPTIONS, so that switching it on
defines the command COMMAND."
  (apply #'define-extension name
         :enable (lambda ()
                   (eval `(define-command ,command (view) "A test.")))
         options))

(test on-and-off
  "Switching on runs the function, and switching off takes back what it
did."
  (with-registry
    (define-with-command :ext-a :ext-a-command :title "A")
    (is (eq :available (status :ext-a)))
    (is (eq t (start-extension :ext-a)))
    (is (eq :enabled (status :ext-a)))
    (is (command-there-p :ext-a-command))
    (is (eq t (stop-extension :ext-a)))
    (is (eq :disabled (status :ext-a)))
    (is (not (command-there-p :ext-a-command)))
    (is (eq t (start-extension :ext-a)))
    (is (command-there-p :ext-a-command))
    (stop-extension :ext-a)))

(test no-such-extension
  "An extension that is not there is said not to be."
  (with-registry
    (is (null (start-extension :ext-none)))
    (is (null (stop-extension :ext-none)))))

(test requirements
  "What an extension needs is switched on first, and stays on while it is
needed."
  (with-registry
    (define-with-command :ext-base :ext-base-command)
    (define-with-command :ext-top :ext-top-command
      :requires '(:ext-base))
    (is (eq t (start-extension :ext-top)))
    (is (eq :enabled (status :ext-base)))
    (multiple-value-bind (ok reason) (stop-extension :ext-base)
      (is (null ok))
      (is (search "ext-top" reason)))
    (is (eq :enabled (status :ext-base)))
    (is (eq t (stop-extension :ext-top)))
    (is (eq t (stop-extension :ext-base)))))

(test missing-requirement
  "An extension that needs one that is not there does not start."
  (with-registry
    (define-with-command :ext-lonely :ext-lonely-command
      :requires '(:ext-nothing))
    (multiple-value-bind (ok reason) (start-extension :ext-lonely)
      (is (null ok))
      (is (search "ext-nothing" reason)))
    (is (eq :failed (status :ext-lonely)))
    (is (not (command-there-p :ext-lonely-command)))))

(test cycles
  "Extensions that need each other are not switched on, and do not loop."
  (with-registry
    (define-extension :ext-one :requires '(:ext-two))
    (define-extension :ext-two :requires '(:ext-one))
    (is (null (start-extension :ext-one)))
    (is (eq :failed (status :ext-one)))))

(test failing-start
  "An extension that fails is :FAILED, with the reason, and what it did
before it failed is taken back."
  (with-registry
    (define-extension :ext-bad
      :enable (lambda ()
                (eval '(define-command :ext-bad-command (view)
                        "A test."))
                (error "it broke")))
    (multiple-value-bind (ok reason) (start-extension :ext-bad)
      (is (null ok))
      (is (search "it broke" reason)))
    (is (eq :failed (status :ext-bad)))
    (is (search "it broke" (extension-problem (find-extension :ext-bad))))
    (is (not (command-there-p :ext-bad-command)))))

(test disable-function
  "The function for switching off is called."
  (with-registry
    (let ((called nil))
      (define-extension :ext-bye :disable (lambda () (setf called t)))
      (start-extension :ext-bye)
      (stop-extension :ext-bye)
      (is (eq t called)))))

(test what-the-user-chose
  "A choice from the window is kept, goes before the config, and is read
back."
  (with-registry
    (define-with-command :ext-keep :ext-keep-command)
    (define-with-command :ext-drop :ext-drop-command)
    (is (eq t (disable-extension :ext-keep)))
    (is (eq :disabled (extension-override :ext-keep)))
    (let ((file (yogi/core/layout:extension-state-file)))
      (is (probe-file file))
      (setf *overrides* '())
      (is (eq t (load-extension-state file)))
      (is (eq :disabled (extension-override :ext-keep))))
    (is (null (start-extensions)))
    (is (eq :disabled (status :ext-keep)))
    (is (eq :enabled (status :ext-drop)))
    (is (eq t (enable-extension :ext-keep)))
    (is (eq :enabled (extension-override :ext-keep)))
    (stop-extension :ext-keep)
    (stop-extension :ext-drop)))

(test a-bad-state-file
  "A file that is not a state is left out."
  (with-registry
    (is (null (load-extension-state
               (tree-path (yogi/core/layout:log-directory) "none"))))
    (save-extension-state)
    (with-open-file (out (yogi/core/layout:extension-state-file)
                         :direction :output :if-exists :supersede)
      (write-string "(:something-else)" out))
    (setf *overrides* '(:ext-x :enabled))
    (is (null (load-extension-state)))
    (is (equal '(:ext-x :enabled) *overrides*))))

(defvar *config-ran* nil
  "Set by the config of an extension in the tests.")

(test use-in-the-config
  "Using an extension switches it on, and runs its config after."
  (with-registry
    (setf *config-ran* nil)
    (define-with-command :ext-used :ext-used-command)
    (use-extension :ext-used :config (setf *config-ran* :yes))
    (is (eq :enabled (status :ext-used)))
    (is (eq :yes *config-ran*))
    (setf *config-ran* nil)
    (use-extension :ext-used :config (setf *config-ran* :again))
    (is (eq :again *config-ran*))
    (stop-extension :ext-used)))

(test use-without-enabling
  "An extension used with :ENABLED NIL is loaded and left off, and the
choice of the user goes before that."
  (with-registry
    (define-with-command :ext-off :ext-off-command)
    (use-extension :ext-off :enabled nil)
    (is (eq :disabled (status :ext-off)))
    (is (not (command-there-p :ext-off-command)))
    (is (eq t (enable-extension :ext-off)))
    (is (command-there-p :ext-off-command))
    (stop-extension :ext-off)))

(test not-installed
  "An extension to be fetched that is not there is :MISSING, with the
reason, and is not switched on."
  (with-registry
    (use-extension :ext-fetch :repo "https://example.invalid/fetch.git")
    (is (eq :missing (status :ext-fetch)))
    (is (eq :repo (extension-origin (find-extension :ext-fetch))))
    (is (search "install-extension"
                (extension-problem (find-extension :ext-fetch))))
    (is (null (start-extension :ext-fetch)))
    (is (eq :missing (status :ext-fetch)))))

(test install-needs-a-repo
  "Only an extension with a repository is fetched."
  (with-registry
    (define-extension :ext-plain)
    (is (null (install-extension :ext-plain)))
    (is (null (install-extension :ext-none)))))

(test core-is-not-removed
  "An extension that comes with yogi is switched off, not removed."
  (with-registry
    (define-extension :ext-core)
    (multiple-value-bind (ok reason) (uninstall-extension :ext-core)
      (is (null ok))
      (is (search "disabled" reason)))
    (is (find-extension :ext-core))))

(test a-path-is-only-forgotten
  "An extension on a path of the user is loaded from there, and removing
it leaves the files."
  (with-temp-tree (root '(("yogi-ext-path.asd" .
                           "(defsystem \"yogi-ext-path\"
  :components ((:file \"ext-path\")))")
                          ("ext-path.lisp" .
                           "(yogi/core/extension:define-extension
 :ext-path :title \"From a path\")")))
    (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
      (let ((*extensions* '())
            (*overrides* '())
            (asdf:*central-registry* asdf:*central-registry*))
        (use-extension :ext-path :path root)
        (is (eq :enabled (status :ext-path)))
        (is (eq :path (extension-origin (find-extension :ext-path))))
        (is (eq t (uninstall-extension :ext-path)))
        (is (null (find-extension :ext-path)))
        (is (probe-file (tree-path root "ext-path.lisp")))))))

(test a-path-needs-only-its-extension-file
  "An extension on a path that has no system file is loaded by its file,
as a package inferred system, and a file of it that the first uses is
found by its path."
  (with-temp-tree (root '(("extension.lisp" .
                           "(defpackage :yogi-ext-bare/extension
  (:use :cl)
  (:import-from :yogi-ext-bare/other #:title))
(in-package :yogi-ext-bare/extension)
(yogi/core/extension:define-extension :ext-bare :title title)")
                          ("other.lisp" .
                           "(defpackage :yogi-ext-bare/other
  (:use :cl)
  (:export #:title))
(in-package :yogi-ext-bare/other)
(defparameter title \"From a bare file\")")))
    (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
      (with-environment ("XDG_CACHE_HOME" (tree-path root "cache"))
        (dotimes (run 2)
          (let ((*extensions* '())
                (*overrides* '())
                (asdf:*central-registry* asdf:*central-registry*))
            (use-extension :ext-bare :path root)
            (is (eq :enabled (status :ext-bare))
                "~A" (extension-problem (find-extension :ext-bare)))
            (is (equal "From a bare file"
                       (extension-title (find-extension :ext-bare))))))))))

(test an-extension-has-an-icon-file
  "The data directory of an extension on a path is searched for its icon,
that of a core extension is in the source of yogi, and one with neither
has no file."
  (with-temp-tree (root '(("extension.lisp" .
                           "(defpackage :yogi-ext-icon/extension
  (:use :cl))
(in-package :yogi-ext-icon/extension)
(yogi/core/extension:define-extension :ext-icon)")
                          ("data" . (("icon.svg" . "<svg/>")))))
    (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
      (with-environment ("XDG_CACHE_HOME" (tree-path root "cache"))
        (let ((*extensions* '())
              (*overrides* '())
              (asdf:*central-registry* asdf:*central-registry*))
          (define-extension :icon-none)
          (is (null (extension-icon-file (find-extension :icon-none))))
          (use-extension :ext-icon :path root)
          (is (equal (namestring (probe-file (tree-path root
                                                        "data/icon.svg")))
                     (namestring (probe-file
                                  (extension-icon-file
                                   (find-extension :ext-icon)))))))))))

(test an-extension-readme-is-found-in-its-directory
  "The readme in the directory of an extension on a path is its readme
file, and so is that of a core extension in the source of yogi."
  (with-temp-tree (root '(("extension.lisp" .
                           "(defpackage :yogi-ext-readme/extension
  (:use :cl))
(in-package :yogi-ext-readme/extension)
(yogi/core/extension:define-extension :ext-readme)")
                          ("README.md" . "# Locutus")))
    (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
      (with-environment ("XDG_CACHE_HOME" (tree-path root "cache"))
        (let ((*extensions* '())
              (*overrides* '())
              (asdf:*central-registry* asdf:*central-registry*))
          (use-extension :ext-readme :path root)
          (is (equal (namestring (probe-file (tree-path root "README.md")))
                     (namestring
                      (probe-file
                       (extension-readme-file
                        (find-extension :ext-readme)))))))))))

(test names-keep-their-order
  "The names are in the order the extensions were heard of."
  (with-registry
    (define-extension :ext-first)
    (define-extension :ext-second)
    (is (equal '(:ext-first :ext-second) (extension-names)))
    (is (eq :ext-first (extension-name (find-extension :ext-first))))))

(test core-extensions-are-on-unless-the-config-says-not
  "A core extension is loaded before the config is read and switched on
after it, unless the config used it with :ENABLED NIL, or the user
switched it off from the window."
  (with-registry
    (let ((*core-extensions* '(:core-on :core-off :core-chosen)))
      (dolist (name *core-extensions*)
        (define-with-command name (intern (format nil "~A-COMMAND" name)
                                          :keyword)))
      (is (= 3 (length (load-core-extensions))))
      (is (eq :available (status :core-on)))
      (use-extension :core-off :enabled nil)
      (setf (extension-override :core-chosen) :disabled)
      (is (null (start-extensions)))
      (is (eq :enabled (status :core-on)))
      (is (eq :disabled (status :core-off)))
      (is (eq :disabled (status :core-chosen))))))

(test an-extension-has-a-readme-file
  "The readme that an extension says it has is written to a file that
can be opened, and one with no readme has no file."
  (with-registry
    (define-extension :readme-on :readme "# Locutus")
    (define-extension :readme-off)
    (let ((file (extension-readme-file (find-extension :readme-on))))
      (is (and file (probe-file file)))
      (is (string= "# Locutus"
                   (string-trim '(#\Newline)
                                (uiop:read-file-string file)))))
    (is (null (extension-readme-file (find-extension :readme-off))))))
