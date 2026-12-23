(defpackage :yogi/workbench/extensions
  (:use :cl)
  (:import-from :yogi/core/extension
                #:disable-extension
                #:enable-extension
                #:extension-core-p
                #:extension-name
                #:extension-origin
                #:extension-status
                #:extension-title
                #:extension-version
                #:extension-names
                #:find-extension
                #:install-extension
                #:uninstall-extension)
  (:import-from :yogi/core/buffer
                #:log-message
                #:the-messages-buffer)
  (:import-from :yogi/core/keymap
                #:define-command
                #:run-command)
  (:import-from :yogi/workbench/window
                #:alert
                #:frame-active
                #:say)
  (:import-from :yogi/workbench/echelon
                #:ask-text)
  (:export #:extension-line
           #:extension-choices
           #:parse-extension-name)
  (:documentation "The commands that list the extensions and switch them
on and off, fetch them and remove them, whatever draws the window.

The commands ask for the name of the extension in the entry under the
pane, with the names that fit written in the question."))

(in-package :yogi/workbench/extensions)

;;; Code:

(defun extension-line (extension)
  "Return a line about EXTENSION for the list: its name, whether it is on,
where it comes from, its version and its title."
  (format nil "~14A ~9A ~5A ~8A ~A"
          (string-downcase (symbol-name (extension-name extension)))
          (string-downcase (symbol-name (extension-status extension)))
          (string-downcase (symbol-name (extension-origin extension)))
          (or (extension-version extension) "")
          (or (extension-title extension) "")))

(defun extension-choices (verb)
  "Return the names of the extensions that the command VERB, :ENABLE,
:DISABLE, :INSTALL or :UNINSTALL, can be given: the ones that are not on,
the ones that are, the ones that are to be fetched, and the ones that
do not come with yogi."
  (remove-if-not
   (lambda (name)
     (let ((extension (find-extension name)))
       (ecase verb
         (:enable (member (extension-status extension)
                          '(:available :disabled :failed)))
         (:disable (eq (extension-status extension) :enabled))
         (:install (eq (extension-status extension) :missing))
         (:uninstall (not (extension-core-p extension))))))
   (extension-names)))

(defun parse-extension-name (text)
  "Return the name, a keyword, that TEXT, as it was typed, stands for, or
NIL when it is empty."
  (let ((name (string-trim " :" text)))
    (and (plusp (length name))
         (intern (string-upcase name) :keyword))))

(defun ask-extension (frame verb question function done)
  "Ask QUESTION in the active pane of FRAME, with the names that VERB, as
EXTENSION-CHOICES has it, fits written after it, and call FUNCTION, one
of the functions of the core that give true or the reason, with the name
typed. When it worked, say DONE, with the name; else say the reason."
  (let ((names (extension-choices verb)))
    (if (null names)
        (say frame (format nil "No extension to ~(~A~)." verb))
        (ask-text (frame-active frame)
                  (format nil "~A (~{~(~A~)~^, ~}):" question names)
                  (lambda (text)
                    (let ((name (parse-extension-name text)))
                      (when name
                        (multiple-value-bind (ok reason)
                            (funcall function name)
                          (if ok
                              (say frame (format nil done
                                                 (string-downcase
                                                  (symbol-name name))))
                              (alert frame reason))))))))))

(define-command :list-extensions (frame)
  "Write the extensions, and whether each is on, in the messages, and show
them."
  (let ((names (extension-names)))
    (log-message (the-messages-buffer)
                 (format nil "Extensions:~{~%  ~A~}"
                         (mapcar (lambda (name)
                                   (extension-line (find-extension name)))
                                 names)))
    (run-command :show-messages frame)))

(define-command :enable-extension (frame)
  "Switch on an extension, and keep it on from now on."
  (ask-extension frame :enable "Enable extension" #'enable-extension
                 "Extension ~A enabled"))

(define-command :disable-extension (frame)
  "Switch off an extension, and keep it off from now on."
  (ask-extension frame :disable "Disable extension" #'disable-extension
                 "Extension ~A disabled"))

(define-command :install-extension (frame)
  "Fetch an extension that the config names a repository for, from it."
  (ask-extension frame :install "Install extension" #'install-extension
                 "Extension ~A installed"))

(define-command :uninstall-extension (frame)
  "Remove an extension that does not come with yogi."
  (ask-extension frame :uninstall "Uninstall extension"
                 #'uninstall-extension "Extension ~A removed"))
