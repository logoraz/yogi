(defpackage :yogi/core/extension
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/files
                #:cache-directory
                #:data-directory
                #:home-directory
                #:join-path
                #:perform
                #:write-text-file)
  (:import-from :yogi/core/layout
                #:extension-state-file
                #:extensions-directory)
  (:import-from :yogi/core/undo
                #:call-with-undo-log
                #:make-undo-log
                #:undo-log-run)
  (:export #:*extensions*
           #:*overrides*
           #:extension
           #:extension-name
           #:extension-title
           #:extension-version
           #:extension-author
           #:extension-icon
           #:extension-icon-file
           #:extension-readme-file
           #:extension-description
           #:extension-requires
           #:extension-origin
           #:extension-path
           #:extension-repo
           #:extension-ref
           #:extension-status
           #:extension-problem
           #:extension-core-p
           #:find-extension
           #:extension-names
           #:define-extension
           #:use-extension
           #:*core-extensions*
           #:load-core-extensions
           #:start-extension
           #:stop-extension
           #:start-extensions
           #:enable-extension
           #:disable-extension
           #:install-extension
           #:uninstall-extension
           #:extension-override
           #:load-extension-state
           #:save-extension-state
           #:watch-extensions)
  (:documentation "The extensions of yogi, and what they are in one place.

An extension is a piece of yogi that can be switched on and off, and
that is a system of its own. The ones that come with yogi are core
extensions, in the extensions directory, and the user may switch them off
but not remove them. The others are fetched from a repository into the
extensions directory, or are on the disk where the user says.

An extension says what it is with DEFINE-EXTENSION, in the system that
holds it, and the user says in the config file which ones to use, and
where they come from, with USE-EXTENSION:

  (use-extension :terminal)
  (use-extension :notes :repo \"https://example.org/notes.git\"
                        :ref \"v1.0\")
  (use-extension :mine :path \"~/src/mine/\" :enabled nil
                       :config (setf (setting :mine-width) 80))

An extension is :AVAILABLE once it is defined, and then :ENABLED or
:DISABLED, :MISSING when it is to be fetched and has not been, or
:FAILED, with a reason in EXTENSION-PROBLEM, when it could not be loaded
or switched on. Whatever an extension does when it is switched on, with
the parts of yogi that say what they would undo, is taken back when it
is switched off.

What the user switched on or off from the window is kept in the state
directory, never in the config, and goes before the :ENABLED of
USE-EXTENSION."))

(in-package :yogi/core/extension)

;;; Code:

(defstruct (extension (:copier nil))
  "What is known of an extension. NAME is a keyword. TITLE, VERSION,
AUTHOR and DESCRIPTION say what it is, ICON the file of a picture that it
comes with, or NIL, README its readme as text, or NIL, REQUIRES the
names of the extensions it needs, and ENABLE and DISABLE are the
functions that switch it on and off. ORIGIN is :CORE, :REPO or :PATH,
with the PATH, REPO and REF that go with it, SYSTEM the name of the ASDF
system that holds it, and DEFAULT whether it is switched on unless the
user said otherwise. CONFIG is what the config file does after it is
switched on. STATUS is :AVAILABLE, :ENABLED, :DISABLED, :FAILED or
:MISSING, PROBLEM the reason for the last two, DEFINED true once the code
of the extension has said what it is, and UNDO what takes it back."
  (name nil :read-only t)
  (title nil)
  (version nil)
  (author nil)
  (icon nil)
  (readme nil)
  (description nil)
  (requires '())
  (enable nil)
  (disable nil)
  (origin :core)
  (path nil)
  (repo nil)
  (ref nil)
  (system nil)
  (default t)
  (config nil)
  (status :available)
  (problem nil)
  (defined nil)
  (undo nil))

(defvar *extensions* '()
  "The extensions, in the order they were first heard of.")

(defvar *core-extensions* '(:thumbnailer)
  "The names of the extensions that come with yogi, in code/extensions,
which are on unless the config or the user switches them off.")

(defvar *overrides* '()
  "What the user chose from the window, a list of names and :ENABLED or
:DISABLED, as a plist.")

(defvar *starting* '()
  "The names of the extensions being switched on, to see a cycle.")

(defvar *watchers* '()
  "The functions to call when an extension was defined, switched on or
off, fetched or removed, or did not work, the last put there first.")

(defun watch-extensions (function)
  "Have FUNCTION, with no arguments, called whenever the extensions
change, so that a list of them can be drawn again. Return FUNCTION."
  (push function *watchers*)
  function)

(defun changed ()
  "Tell those who watch the extensions that they changed. What goes wrong
in a watcher is not for the extensions to mind."
  (dolist (watcher (reverse *watchers*))
    (ignore-errors (funcall watcher))))

(defun find-extension (name)
  "Return the extension called NAME, or NIL."
  (find name *extensions* :key #'extension-name))

(defun extension-names ()
  "Return the names of the extensions, in the order they were first
heard of."
  (mapcar #'extension-name *extensions*))

(defun extension-core-p (extension)
  "True when EXTENSION comes with yogi."
  (eq (extension-origin extension) :core))

(defun ensure-extension (name)
  "Return the extension called NAME, making it when there is none."
  (check-type name keyword)
  (or (find-extension name)
      (let ((new (make-extension :name name)))
        (setf *extensions* (append *extensions* (list new)))
        new)))

(defun said (control &rest arguments)
  "Say what CONTROL makes of ARGUMENTS in the messages."
  (log-message (the-messages-buffer) (apply #'format nil control arguments)))

(defun lower (name)
  "Return the name of an extension as it is written to the user."
  (string-downcase (symbol-name name)))

(defun fail (extension control &rest arguments)
  "Note that EXTENSION did not work, for the reason CONTROL makes of
ARGUMENTS, say so, and return NIL and the reason. An extension that is
:MISSING stays so."
  (let ((reason (apply #'format nil control arguments)))
    (unless (eq (extension-status extension) :missing)
      (setf (extension-status extension) :failed))
    (setf (extension-problem extension) reason)
    (said "Extension ~A: ~A" (lower (extension-name extension)) reason)
    (changed)
    (values nil reason)))

(defun refused (control &rest arguments)
  "Say the reason that CONTROL makes of ARGUMENTS for not doing what was
asked, and return NIL and the reason."
  (let ((reason (apply #'format nil control arguments)))
    (said "~A" reason)
    (values nil reason)))


;;; Defining

(defun define-extension (name &key title version author icon readme
                                description requires enable disable)
  "Say what the extension NAME, a keyword, is: its TITLE, VERSION, AUTHOR,
ICON, the file of a picture for it, else data/icon.svg or data/icon.png
of its directory, README, its readme as text, and DESCRIPTION, REQUIRES,
the names of the extensions it needs, ENABLE, a function with no
arguments that switches it on, and DISABLE, one that
switches off what the undo log cannot. What ENABLE defines, binds or
puts on a hook is taken back when the extension is switched off.
Defining a name again changes what was said. Return NAME."
  (let ((extension (ensure-extension name)))
    (setf (extension-title extension)
          (or title (string-capitalize (lower name)))
          (extension-version extension) version
          (extension-author extension) author
          (extension-icon extension) icon
          (extension-readme extension) readme
          (extension-description extension) (or description "")
          (extension-requires extension) requires
          (extension-enable extension) enable
          (extension-disable extension) disable
          (extension-defined extension) t))
  (changed)
  name)


;;; What the user chose

(defun extension-override (name)
  "Return :ENABLED or :DISABLED when the user switched the extension NAME
on or off from the window, else NIL."
  (getf *overrides* name))

(defun (setf extension-override) (value name)
  "Remember that the user chose VALUE, :ENABLED or :DISABLED, for the
extension NAME, or forget the choice when VALUE is NIL."
  (if value
      (setf (getf *overrides* name) value)
      (remf *overrides* name))
  value)

(defun wanted-p (extension)
  "True when EXTENSION is to be switched on: what the user chose from the
window, else what the config says, which is on unless it says :ENABLED
NIL."
  (case (extension-override (extension-name extension))
    (:enabled t)
    (:disabled nil)
    (t (extension-default extension))))

(defun save-extension-state (&optional (file (extension-state-file)))
  "Write what the user switched on or off to FILE, making the directory
if need be. The old file stays whole until the new one is complete.
Return FILE."
  (let ((part (concatenate 'string file ".part")))
    (ensure-directories-exist (sb-ext:parse-native-namestring file))
    (with-open-file (out (sb-ext:parse-native-namestring part)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (with-standard-io-syntax
        (format out "(:yogi-extensions~% :version 1~% :overrides (")
        (loop :for (name value) :on *overrides* :by #'cddr
              :for first := t :then nil
              :do (format out "~:[ ~;~]~S ~S" first name value))
        (format out "))~%")))
    (psx:rename part file))
  file)

(defun load-extension-state (&optional (file (extension-state-file)))
  "Set what the user switched on or off from FILE, and return true.
Return NIL, and leave it as it was, when there is no such file or it
holds nothing of the kind, so a bad file never keeps yogi from
starting."
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring file)
                          :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (let ((data (with-standard-io-syntax
                        (let ((*read-eval* nil))
                          (read in))))
                (found '()))
            (unless (and (consp data)
                         (eq (first data) :yogi-extensions)
                         (eql (getf (rest data) :version) 1))
              (error "Not an extension state."))
            (loop :for (name value) :on (getf (rest data) :overrides)
                    :by #'cddr
                  :when (and (keywordp name)
                             (member value '(:enabled :disabled)))
                    :do (setf (getf found name) value))
            (setf *overrides* found)
            t)))
    (error () nil)))


;;; Switching on and off

(defun start-requirements (extension)
  "Switch on the extensions that EXTENSION needs. Return NIL when they
are all on, else the reason one is not."
  (dolist (name (extension-requires extension))
    (multiple-value-bind (ok reason) (start-extension name)
      (unless ok
        (return (format nil "it needs ~A, which does not work: ~A"
                        (lower name) reason))))))

(defun run-enable (extension)
  "Call the function that switches EXTENSION on, with an undo log kept,
and note that it is on. When it fails, take back what it did."
  (let ((log (make-undo-log)))
    (handler-case
        (progn
          (call-with-undo-log log
                              (lambda ()
                                (when (extension-enable extension)
                                  (funcall (extension-enable extension)))))
          (setf (extension-undo extension) log
                (extension-status extension) :enabled
                (extension-problem extension) nil)
          (said "Extension ~A enabled" (lower (extension-name extension)))
          (changed)
          (values t nil))
      (error (condition)
        (undo-log-run log)
        (fail extension "~A" condition)))))

(defun start-extension (name)
  "Switch on the extension NAME, and first the ones it needs. Return
true, or NIL and the reason it is not on. One that is on already is left
as it is."
  (let ((extension (find-extension name)))
    (cond ((null extension)
           (values nil (format nil "No extension is called ~A."
                               (lower name))))
          ((eq (extension-status extension) :enabled)
           (values t nil))
          ((eq (extension-status extension) :missing)
           (values nil (extension-problem extension)))
          ((not (extension-defined extension))
           (fail extension "it has not said what it is"))
          ((member name *starting*)
           (fail extension "it needs itself, by way of ~{~A~^, ~}"
                 (mapcar #'lower (reverse *starting*))))
          (t
           (let* ((*starting* (cons name *starting*))
                  (reason (start-requirements extension)))
             (if reason
                 (fail extension "~A" reason)
                 (run-enable extension)))))))

(defun dependents (extension)
  "Return the extensions that are on and need EXTENSION."
  (remove-if-not (lambda (other)
                   (and (eq (extension-status other) :enabled)
                        (member (extension-name extension)
                                (extension-requires other))))
                 *extensions*))

(defun stop-extension (name)
  "Switch off the extension NAME: call its function for it, then take
back what it did. Return true, or NIL and the reason it stays on, which
is that another extension that is on needs it. One that is not on is
left as it is."
  (let ((extension (find-extension name)))
    (cond ((null extension)
           (values nil (format nil "No extension is called ~A."
                               (lower name))))
          ((not (eq (extension-status extension) :enabled))
           (values t nil))
          ((dependents extension)
           (refused "~A is needed by ~{~A~^, ~}." (lower name)
                    (mapcar (lambda (other)
                              (lower (extension-name other)))
                            (dependents extension))))
          (t
           (handler-case
               (when (extension-disable extension)
                 (funcall (extension-disable extension)))
             (error (condition)
               (said "Extension ~A: disabling it failed: ~A"
                     (lower name) condition)))
           (when (extension-undo extension)
             (dolist (problem (undo-log-run (extension-undo extension)))
               (said "Extension ~A: ~A" (lower name) problem)))
           (setf (extension-undo extension) nil
                 (extension-status extension) :disabled)
           (said "Extension ~A disabled" (lower name))
           (changed)
           (values t nil)))))

(defun start-extensions ()
  "Switch on the extensions that are to be on, as WANTED-P says, in the
order they were heard of. Those that are not become :DISABLED. Return the
list of the reasons the ones that did not work did not."
  (let ((problems '()))
    (dolist (extension (copy-list *extensions*))
      (when (eq (extension-status extension) :available)
        (if (wanted-p extension)
            (multiple-value-bind (ok reason)
                (start-extension (extension-name extension))
              (unless ok (push reason problems)))
            (setf (extension-status extension) :disabled))))
    (changed)
    (nreverse problems)))

(defun enable-extension (name)
  "Switch on the extension NAME because the user asked, and keep the
choice for the next time yogi starts. Return true, or NIL and the
reason."
  (multiple-value-bind (ok reason) (start-extension name)
    (when ok
      (setf (extension-override name) :enabled)
      (save-extension-state))
    (values ok reason)))

(defun disable-extension (name)
  "Switch off the extension NAME because the user asked, and keep the
choice for the next time yogi starts. Return true, or NIL and the
reason."
  (multiple-value-bind (ok reason) (stop-extension name)
    (when ok
      (setf (extension-override name) :disabled)
      (save-extension-state))
    (values ok reason)))


;;; Where the code is

(defun find-icon (directory)
  "Return the path of the picture in the data directory of DIRECTORY,
icon.svg or icon.png, or NIL when there is none."
  (find-if #'probe-file
           (mapcar (lambda (name) (join-path directory name))
                   '("data/icon.svg" "data/icon.png"))))

(defun core-extension-directory (extension)
  "Return the directory of the files of the core extension EXTENSION, in
the source of yogi, as it is installed, or NIL when there is none."
  (ignore-errors
   (string-right-trim
    "/"
    (namestring
     (asdf:system-relative-pathname
      :yogi (format nil "code/extensions/~A/"
                    (lower (extension-name extension))))))))

(defun extension-icon-file (extension)
  "Return the path of a file that holds the picture of EXTENSION, or NIL
when it has none. It is the file that the extension gave as its icon, or
else data/icon.svg or data/icon.png in its directory, which for a core
extension is its directory in the source of yogi."
  (let ((icon (extension-icon extension)))
    (if (and (stringp icon) (probe-file icon))
        icon
        (let ((directory (or (extension-directory extension)
                             (core-extension-directory extension))))
          (and directory (find-icon directory))))))

(defun find-readme (directory)
  "Return the path of the readme in DIRECTORY, README.md or README, or
NIL when there is none."
  (find-if #'probe-file
           (mapcar (lambda (name) (join-path directory name))
                   '("README.md" "readme.md" "README.org" "README"))))

(defun extension-readme-file (extension)
  "Return the path of a file that holds the readme of EXTENSION, or NIL
when it has none. The readme that an extension says it has, as text, is
written to a file of the data directory, so that it can be opened and
read like any other. Otherwise it is the readme in its directory, which
for a core extension is its directory in the source of yogi."
  (let ((text (extension-readme extension)))
    (if (and text (plusp (length text)))
        (let ((file (join-path (data-directory)
                               (format nil "readmes/~A.md"
                                       (lower (extension-name
                                               extension))))))
          (ensure-directories-exist (sb-ext:parse-native-namestring file))
          (write-text-file file text)
          file)
        (let ((directory (or (extension-directory extension)
                             (core-extension-directory extension))))
          (and directory (find-readme directory))))))

(defun expand-home (path)
  "Return PATH with a ~ at its start, for the home directory, written
out, and no slash at its end."
  (string-right-trim
   "/"
   (if (and (plusp (length path))
            (char= (char path 0) #\~)
            (or (= (length path) 1) (char= (char path 1) #\/)))
       (concatenate 'string (home-directory) (subseq path 1))
       path)))

(defun directory-exists-p (path)
  "True when PATH is a directory."
  (handler-case (= (logand (psx:stat-mode (psx:stat path)) psx:s-ifmt)
                   psx:s-ifdir)
    (error () nil)))

(defun extension-directory (extension)
  "Return the directory the code of EXTENSION is in, or NIL for a core
extension, which is in yogi."
  (ecase (extension-origin extension)
    (:core nil)
    (:path (extension-path extension))
    (:repo (join-path (extensions-directory)
                      (lower (extension-name extension))))))

(defun system-name (extension)
  "Return the name of the ASDF system that holds EXTENSION: the one that
was given, else yogi/extensions/NAME/extension for a core extension and
yogi-NAME for another."
  (or (extension-system extension)
      (format nil (if (extension-core-p extension)
                      "yogi/extensions/~A/extension"
                      "yogi-~A")
              (lower (extension-name extension)))))

(defun add-to-registry (directory)
  "Have ASDF look for systems in DIRECTORY."
  (let ((registry (find-symbol "*CENTRAL-REGISTRY*" :asdf)))
    (when registry
      (pushnew (uiop:ensure-directory-pathname
                (sb-ext:parse-native-namestring directory))
               (symbol-value registry)
               :test #'equal))))

(defun forget-systems (name)
  "Make ASDF forget the system NAME and the systems under it, NAME/..., so
that what it knows of them from before, where they were and that they were
loaded, does not stand in the way of loading them from where they are now."
  (let ((prefix (format nil "~A/" name)))
    (dolist (system (uiop:symbol-call :asdf :registered-systems*))
      (let ((found (uiop:symbol-call :asdf :component-name system)))
        (when (or (string= found name)
                  (and (> (length found) (length prefix))
                       (string= prefix found :end2 (length prefix))))
          (uiop:symbol-call :asdf :clear-system found))))))

(defun synthesize-system (extension directory)
  "Give EXTENSION a system when its DIRECTORY has no system file for it,
as a package inferred system with the directory as its root, the way a
module is found by its file name: extension.lisp in the directory is the
system NAME/extension, where NAME is the name of the system of the
extension, and a file of it that another uses is NAME/path/to/file. The
system file is written to the cache, since it can be made again, and the
cache is where ASDF is told to look, and what ASDF knew of the system
before is forgotten, as it may have been loaded from somewhere else. Do
nothing when the directory has a system file of its own, or has no
extension.lisp. Return true when a system was made."
  (let ((name (system-name extension)))
    (when (and (not (find #\/ name))
               (probe-file (join-path directory "extension.lisp"))
               (not (probe-file (join-path directory
                                           (format nil "~A.asd" name)))))
      (let* ((systems (join-path (cache-directory) "extensions"))
             (file (join-path systems (format nil "~A.asd" name)))
             (root (namestring
                    (uiop:ensure-directory-pathname
                     (sb-ext:parse-native-namestring directory)))))
        (ensure-directories-exist (sb-ext:parse-native-namestring file))
        (write-text-file
         file
         (format nil "(asdf:defsystem ~S~%  :class :package-inferred-system~
                      ~%  :pathname ~S~%  :depends-on (~S))~%"
                 name root (format nil "~A/extension" name)))
        (add-to-registry systems)
        (forget-systems name)
        t))))

(defun load-extension (extension)
  "Load the code of EXTENSION, unless it said what it is already.
Return NIL when it is loaded, else the reason it is not. An extension
whose directory is not there becomes :MISSING."
  (let ((directory (extension-directory extension)))
    (cond ((extension-defined extension) nil)
          ((and directory (not (directory-exists-p directory)))
           (setf (extension-status extension) :missing)
           (format nil "it is not installed; fetch it with install-extension ~
                        ~@[from ~A~]" (extension-repo extension)))
          (t
           (handler-case
               (progn
                 (when directory
                   (add-to-registry directory)
                   (synthesize-system extension directory))
                 (uiop:symbol-call :asdf :load-system
                                   (system-name extension))
                 (unless (extension-defined extension)
                   (format nil "~A loaded, and did not define ~A"
                           (system-name extension)
                           (lower (extension-name extension)))))
             (error (condition)
               (princ-to-string condition)))))))

(defun run-config (extension)
  "Do what the config says to do once EXTENSION is on."
  (when (extension-config extension)
    (handler-case (funcall (extension-config extension))
      (error (condition)
        (said "Extension ~A: its config failed: ~A"
              (lower (extension-name extension)) condition)))))

(defun use-extension-1 (name config &key (enabled t) repo ref path system)
  "Do what USE-EXTENSION says: note where the extension NAME comes from,
load its code, switch it on when it is to be, and call CONFIG, a function
with no arguments, after. Return the extension."
  (let ((extension (ensure-extension name)))
    (setf (extension-origin extension) (cond (path :path)
                                             (repo :repo)
                                             (t (extension-origin extension)))
          (extension-path extension) (and path (expand-home path))
          (extension-repo extension) repo
          (extension-ref extension) ref
          (extension-system extension) system
          (extension-default extension) enabled
          (extension-config extension) config)
    (let ((reason (load-extension extension)))
      (cond (reason
             (fail extension "~A" reason))
            ((wanted-p extension)
             (when (start-extension name)
               (run-config extension)))
            ((eq (extension-status extension) :available)
             (setf (extension-status extension) :disabled))))
    (changed)
    extension))

(defun load-core-extensions ()
  "Load the code of each of the core extensions, so that they are there
for the config to configure or switch off, and for START-EXTENSIONS to
switch on after it. Return the extensions."
  (loop :for name :in *core-extensions*
        :for extension := (ensure-extension name)
        :for reason := (load-extension extension)
        :do (when reason
              (fail extension "~A" reason))
        :collect extension))

(defmacro use-extension (name &rest options)
  "Use the extension NAME, a keyword, in the config file. OPTIONS are
:ENABLED, false to have it installed and not switched on, :REPO, the
repository to fetch it from, :REF, the tag or commit to keep it at,
:PATH, a directory that holds it, :SYSTEM, the name of its ASDF system,
and :CONFIG, after which come the forms to run once it is on. Using an
extension again does nothing to one that is on, and runs its config
again. Return the extension."
  (let* ((config (member :config options))
         (keys (ldiff options config)))
    `(use-extension-1 ,name (lambda () ,@(rest config)) ,@keys)))


;;; Fetching and removing

(defun run-git (&rest arguments)
  "Run git with ARGUMENTS. Return NIL when it worked, else what it said."
  (handler-case
      (let* ((errors (make-string-output-stream))
             (process (sb-ext:run-program "git" arguments :search t
                                                          :input nil
                                                          :output nil
                                                          :error errors)))
        (unless (zerop (sb-ext:process-exit-code process))
          (let ((text (string-trim '(#\Newline #\Space)
                                   (get-output-stream-string errors))))
            (if (plusp (length text)) text "git did not work"))))
    (error (condition)
      (princ-to-string condition))))

(defun fetch (extension)
  "Clone the repository of EXTENSION into its directory, and check out
its ref if it has one. Return NIL when it worked, else the reason."
  (let ((directory (extension-directory extension)))
    (ensure-directories-exist
     (sb-ext:parse-native-namestring (concatenate 'string
                                                  (extensions-directory)
                                                  "/")))
    (or (run-git "clone" "--" (extension-repo extension) directory)
        (and (extension-ref extension)
             (run-git "-C" directory "checkout" (extension-ref extension))))))

(defun install-extension (name)
  "Fetch the extension NAME from the repository the config gave for it,
load it, and switch it on if it is to be. Return true, or NIL and the
reason."
  (let ((extension (find-extension name)))
    (cond ((null extension)
           (values nil (format nil "No extension is called ~A."
                               (lower name))))
          ((not (extension-repo extension))
           (refused "~A has no repository to fetch it from." (lower name)))
          ((directory-exists-p (extension-directory extension))
           (refused "~A is installed already." (lower name)))
          (t
           (let ((reason (fetch extension)))
             (if reason
                 (refused "Could not fetch ~A: ~A" (lower name) reason)
                 (progn
                   (setf (extension-status extension) :available
                         (extension-problem extension) nil)
                   (let ((reason (load-extension extension)))
                     (cond (reason (fail extension "~A" reason))
                           ((wanted-p extension)
                            (multiple-value-bind (ok why)
                                (start-extension name)
                              (when ok (run-config extension))
                              (values ok why)))
                           (t
                            (setf (extension-status extension) :disabled)
                            (changed)
                            (values t nil)))))))))))

(defun uninstall-extension (name)
  "Remove the extension NAME: switch it off, put the directory that was
fetched for it in the trash, and forget it. An extension that is on a
path of the user is only forgotten, and its files are left. A core
extension is not removed. Return true, or NIL and the reason."
  (let ((extension (find-extension name)))
    (cond ((null extension)
           (values nil (format nil "No extension is called ~A."
                               (lower name))))
          ((extension-core-p extension)
           (refused "~A comes with yogi, so it can only be disabled."
                    (lower name)))
          (t
           (multiple-value-bind (ok reason) (stop-extension name)
             (if (not ok)
                 (values nil reason)
                 (let ((directory (extension-directory extension)))
                   (multiple-value-bind (done failed)
                       (if (and (eq (extension-origin extension) :repo)
                                (directory-exists-p directory))
                           (perform :trash (list directory))
                           (values '() '()))
                     (declare (ignore done))
                     (if failed
                         (refused "Could not remove ~A: ~A" (lower name)
                                  (cdr (first failed)))
                         (progn
                           (setf *extensions*
                                 (remove extension *extensions*))
                           (setf (extension-override name) nil)
                           (save-extension-state)
                           (said "Extension ~A removed" (lower name))
                           (changed)
                           (values t nil)))))))))))
