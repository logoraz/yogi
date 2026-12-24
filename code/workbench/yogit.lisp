(defpackage :yogi/workbench/yogit
  (:use :cl)
  (:import-from :yogi/core/basket
                #:directory-p
                #:item-buttons
                #:item-operation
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
                #:change-group
                #:change-item
                #:change-item-change
                #:change-item-root
                #:change-path
                #:clone-repository
                #:discard-change
                #:stage-change
                #:unstage-change
                #:initialize-repository
                #:repository-root
                #:yogit-basket-directory)
  (:import-from :yogi/workbench/echelon
                #:ask-bar-text
                #:ask-choice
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


;;; The changes

(defun do-change (frame item verb function)
  "Call FUNCTION, one of STAGE-CHANGE, UNSTAGE-CHANGE and DISCARD-CHANGE,
on the change of ITEM, and make Yogit look again. Say what was done, VERB
being its past tense, or, as an alert, what git said when it could not
be done."
  (let ((change (change-item-change item)))
    (multiple-value-bind (done problem)
        (funcall function (change-item-root item) change)
      (let ((basket (yogit-basket-of frame)))
        (when basket
          (notify-basket basket)))
      (if done
          (say frame (format nil "~A ~A" verb (change-path change)))
          (alert frame (format nil "Could not do that: ~A" problem))))))

(defun ask-discard (frame item)
  "Ask whether to give up the change of ITEM for good, and do it if the
answer is yes."
  (ask-choice (frame-active frame)
              (format nil "Discard the changes to ~A for good?"
                      (change-path (change-item-change item)))
              '("Yes" "No")
              (lambda (answer)
                (if (string-equal answer "yes")
                    (do-change frame item "Discarded" #'discard-change)
                    (say frame "Not discarded")))))

(defun change-action (operation item)
  "Return the action that does OPERATION to ITEM, a change, which
:STAGE, :UNSTAGE and :DISCARD say, or NIL when the group of the change has
no such operation: only a staged change can be unstaged, and only one that
is not can be staged or discarded."
  (let ((group (change-group (change-item-change item))))
    (ecase operation
      (:stage
       (and (not (eq group :staged))
            (list :call (lambda (frame)
                          (do-change frame item "Staged" #'stage-change)))))
      (:unstage
       (and (eq group :staged)
            (list :call (lambda (frame)
                          (do-change frame item "Unstaged"
                            #'unstage-change)))))
      (:discard
       (and (not (eq group :staged))
            (list :call (lambda (frame) (ask-discard frame item))))))))

(defmethod item-operation ((item change-item) operation)
  (change-action operation item))

(defmethod item-buttons ((item change-item))
  (loop :for (operation icon tooltip) :in
        '((:discard "yogi-discard-symbolic" "Discard Changes")
          (:unstage "yogi-unstage-symbolic" "Unstage Changes")
          (:stage "yogi-stage-symbolic" "Stage Changes"))
        :for action := (change-action operation item)
        :when action
          :collect (list icon tooltip action nil)))
