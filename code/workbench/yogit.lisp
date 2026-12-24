(defpackage :yogi/workbench/yogit
  (:use :cl)
  (:import-from :yogi/core/basket
                #:directory-p
                #:notify-basket)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/keymap
                #:define-command)
  (:import-from :yogi/core/process
                #:start-job)
  (:import-from :yogi/core/rail
                #:find-rail-basket
                #:set-project-root)
  (:import-from :yogi/core/yogit
                #:clone-repository
                #:initialize-repository
                #:repository-root
                #:yogit-basket-directory)
  (:import-from :yogi/workbench/echelon
                #:ask-bar-text
                #:ask-path)
  (:import-from :yogi/workbench/window
                #:alert
                #:frame-active
                #:frame-rail
                #:say)
  (:export #:yogit-basket-of)
  (:documentation "The commands of Yogit, which is source control: what
the buttons of its view and of its page do. The work itself, which is git
being run and what it printed being read, is in YOGI/CORE/YOGIT.

Cloning asks for the address of a repository, and then, when the setting
:CLONE-ASK-DIRECTORY is true, for the directory to clone into, which is
otherwise the one that Yogit looks at. Git runs on a thread of its own,
so the window goes on, and cannot ask for a password, so it signs in with
the ssh-agent or the credential helpers it has. What goes wrong is said as
an alert. The clone becomes the root of Scribe, and Yogit stays where it
is."))

(in-package :yogi/workbench/yogit)

;;; Code:

(define-setting :clone-ask-directory nil
  :type 'boolean :kind :config
  :documentation "True to ask for the directory to clone a repository
into. Otherwise it is cloned into the directory that Yogit looks at, which
is the root of Scribe, or the directory of the active pane when Scribe has
none.")

(defun yogit-basket-of (frame)
  "Return the basket of Yogit of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "yogit"))

(defun yogit-directory (frame)
  "Return the directory that Yogit of FRAME looks at, or NIL."
  (let ((basket (yogit-basket-of frame)))
    (and basket (yogit-basket-directory basket))))

(define-command :initialize-repository (frame)
  "Make a Git repository of the directory that Yogit looks at: the root of
Scribe, or the directory of the active pane when Scribe has none. Say what
came of it."
  (let* ((basket (yogit-basket-of frame))
         (directory (and basket (yogit-basket-directory basket))))
    (cond ((null directory)
           (say frame "There is no directory to make a repository of"))
          ((repository-root directory)
           (say frame (format nil "~A is in a repository already"
                              directory)))
          (t
           (multiple-value-bind (done problem)
               (initialize-repository directory)
             (cond (done
                    (notify-basket basket)
                    (say frame (format nil "Initialized a repository in ~A"
                                       done)))
                   (t
                    (alert frame (format nil "Could not initialize: ~A"
                                         problem)))))))))

(defun cloned (frame path)
  "Take PATH, a repository that was cloned, as the root of Scribe of
FRAME, make Yogit look again, and say so."
  (let ((scribe (find-rail-basket (frame-rail frame) "scribe"))
        (basket (yogit-basket-of frame)))
    (when scribe
      (set-project-root scribe path))
    (when basket
      (notify-basket basket))
    (say frame (format nil "Cloned into ~A" path))))

(defun start-clone (frame url directory)
  "Clone the repository at URL into DIRECTORY on a thread of its own, and
say when it is done, as an alert when it was not."
  (say frame (format nil "Cloning ~A..." url))
  (start-job (lambda (job)
               (declare (ignore job))
               (multiple-value-list (clone-repository url directory)))
             :name "clone"
             :on-done (lambda (result)
                        (destructuring-bind (path &optional problem) result
                          (if path
                              (cloned frame path)
                              (alert frame
                                     (format nil "Could not clone: ~A"
                                             problem)))))
             :on-error (lambda (condition)
                         (alert frame (format nil "Could not clone: ~A"
                                              condition)))))

(defun clone-into (frame url)
  "Go on with a clone of the repository at URL: ask for the directory when
the setting :CLONE-ASK-DIRECTORY is true, or take the one that Yogit looks
at, and start it."
  (let ((url (string-trim " " url))
        (directory (yogit-directory frame)))
    (cond ((zerop (length url))
           (alert frame "There is no address to clone"))
          ((setting :clone-ask-directory)
           (ask-path (frame-active frame) "Clone into:"
                     (if directory
                         (concatenate 'string directory "/")
                         "/")
                     (lambda (path)
                       (if (directory-p path)
                           (start-clone frame url path)
                           (alert frame (format nil "~A is not a directory"
                                                path))))))
          ((null directory)
           (alert frame "There is no directory to clone into"))
          (t (start-clone frame url directory)))))

(define-command :clone-repository (frame)
  "Ask for the address of a Git repository and clone it, into the
directory that Yogit looks at, or into one that is asked for when the
setting :CLONE-ASK-DIRECTORY is true. The clone becomes the root of
Scribe."
  (ask-bar-text (frame-active frame) "Clone repository (URL):"
                (lambda (url) (clone-into frame url))))
