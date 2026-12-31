(defpackage :yogi/workbench/yogit
  (:use :cl)
  (:import-from :yogi/core/basket
                #:directory-p
                #:item-buttons
                #:item-children
                #:item-operation
                #:item-path
                #:notify-basket)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/keymap
                #:define-command)
  (:import-from :yogi/core/process
                #:job-post
                #:start-job)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/core/commits
                #:commit-item)
  (:import-from :yogi/core/yogit
                #:change-group
                #:fetch-repository
                #:pull-repository
                #:push-repository
                #:push-tags
                #:tag-and-push
                #:change-item
                #:change-item-change
                #:change-item-root
                #:blank-p
                #:change-path
                #:clone-repository
                #:commit-and-share
                #:discard-change
                #:discard-changes
                #:group-item
                #:group-item-group
                #:stage-all
                #:stage-change
                #:stage-changes
                #:staged-changes-p
                #:unstage-change
                #:unstage-changes
                #:initialize-repository
                #:repository-changes
                #:repository-root
                #:yogit-basket-changes
                #:yogit-basket-graph
                #:yogit-section-busy
                #:yogit-basket-directory
                #:yogit-basket-repository
                #:last-commit-message
                #:yogit-section
                #:yogit-section-amending
                #:yogit-section-kind
                #:yogit-section-message
                #:sync-repository)
  (:import-from :yogi/workbench/prompt
                #:ask-minibuffer-text
                #:ask-choice
                #:ask-path)
  (:import-from :yogi/workbench/frame
                #:alert
                #:rail-focus-field
                #:*action-basket*
                #:say
                #:frame-active
                #:frame-rail)
  (:import-from :yogi/core/scribe-basket
                #:set-project-root)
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
  (ask-minibuffer-text (frame-active frame) "Clone repository (URL):"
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

(defun change-action (operation item)
  "Return the action that does OPERATION to ITEM, a change, which
:STAGE, :UNSTAGE and :DISCARD say, or NIL when the group of the change has
no such operation: only a staged change can be unstaged, and only one that
is not can be staged or discarded. A file that a commit changed has none."
  (let ((group (change-group (change-item-change item))))
    (when (eq group :commit)
      (return-from change-action nil))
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
            (list :call
                  (lambda (frame)
                    (do-change frame item "Discarded"
                      #'discard-change))))))))

(defmethod item-operation ((item change-item) operation)
  (change-action operation item))

(defmethod item-buttons ((item change-item))
  (append
   (let ((path (item-path item)))
     (and (probe-file path)
          (list (list "yogi-open-file-symbolic" "Open File"
                      (list :open path) nil))))
   (loop :for (operation icon tooltip) :in
         '((:stage "yogi-stage-symbolic" "Stage Changes")
           (:unstage "yogi-unstage-symbolic" "Unstage Changes")
           (:discard "yogi-discard-symbolic" "Discard Changes"))
         :for action := (change-action operation item)
         :when action
           :collect (list icon tooltip action nil))))

(defun do-group (frame item verb function)
  "Call FUNCTION, one of STAGE-CHANGES, UNSTAGE-CHANGES and
DISCARD-CHANGES, on every change of the group ITEM, and make Yogit look
again. Say what was done, VERB being its past tense, or, as an alert, what
git said when it could not be done."
  (let* ((members (item-children item))
         (changes (mapcar #'change-item-change members)))
    (multiple-value-bind (done problem)
        (funcall function (change-item-root (first members)) changes)
      (let ((basket (yogit-basket-of frame)))
        (when basket
          (notify-basket basket)))
      (if done
          (say frame (format nil "~A ~D change~:P" verb (length changes)))
          (alert frame (format nil "Could not do that: ~A" problem))))))

(defun ask-discard-group (frame item)
  "Ask whether to give up every change of the group ITEM for good, and do
it if the answer is yes."
  (ask-choice (frame-active frame)
              (format nil "Discard all ~D ~A for good?"
                      (length (item-children item))
                      (if (eq (group-item-group item) :untracked)
                          "untracked files"
                          "changes"))
              '("Yes" "No")
              (lambda (answer)
                (if (string-equal answer "yes")
                    (do-group frame item "Discarded" #'discard-changes)
                    (say frame "Not discarded")))))

(defun group-action (operation item)
  "Return the action that does OPERATION, :STAGE, :UNSTAGE or :DISCARD, to
every change of the group ITEM, or NIL when the group has no such
operation: the staged group can only be unstaged, and the others can be
staged or discarded."
  (let ((staged (eq (group-item-group item) :staged)))
    (ecase operation
      (:stage
       (and (not staged)
            (list :call (lambda (frame)
                          (do-group frame item "Staged"
                            #'stage-changes)))))
      (:unstage
       (and staged
            (list :call (lambda (frame)
                          (do-group frame item "Unstaged"
                            #'unstage-changes)))))
      (:discard
       (and (not staged)
            (list :call (lambda (frame)
                          (ask-discard-group frame item))))))))

(defmethod item-operation ((item group-item) operation)
  (group-action operation item))

(defmethod item-buttons ((item group-item))
  (loop :for (operation icon tooltip) :in
        '((:stage "yogi-stage-symbolic" "Stage All Changes")
          (:unstage "yogi-unstage-symbolic" "Unstage All Changes")
          (:discard "yogi-discard-symbolic" "Discard All Changes"))
        :for action := (group-action operation item)
        :when action
          :collect (list icon tooltip action nil)))


;;; The graph

(defun set-busy (basket kind busy)
  "Make the section of BASKET that KIND, :CHANGES or :GRAPH, says show that
work is going on when BUSY is true, and not when it is not, and have it
drawn again."
  (when basket
    (let ((section (if (eq kind :changes)
                       (yogit-basket-changes basket)
                       (yogit-basket-graph basket))))
      (when section
        (setf (yogit-section-busy section) busy)
        (notify-basket basket)))))

(defun share-kind ()
  "Return the section that the line that moves is drawn in for work that
was asked for from a menu: :CHANGES when the menu is that of the section of
changes, and else :GRAPH."
  (if (and (typep *action-basket* 'yogit-section)
           (eq (yogit-section-kind *action-basket*) :changes))
      :changes
      :graph))

(defun start-share (frame what function &optional (kind (share-kind)))
  "Run FUNCTION, one of FETCH-REPOSITORY, PULL-REPOSITORY and
PUSH-REPOSITORY, on the repository that Yogit of FRAME looks at, on a
thread of its own as it can take long. WHAT, as Fetching, says what it
does while it runs, and the section KIND, :GRAPH or :CHANGES, which is
that of the menu it was asked from unless it is given, shows a line
that moves meanwhile. Make Yogit look again when it is done, and say so, or
tell what went wrong as an alert."
  (let* ((basket (yogit-basket-of frame))
         (root (and basket (yogit-basket-repository basket))))
    (cond
      ((null root)
       (alert frame "There is no repository"))
      (t
       (say frame (format nil "~A..." what))
       (set-busy basket kind t)
       (flet ((finish (done problem)
                (set-busy basket kind nil)
                (if done
                    (say frame (format nil "~A done" what))
                    (alert frame (format nil "~A failed: ~A" what
                                         problem)))))
         (start-job (lambda (job)
                      (declare (ignore job))
                      (multiple-value-list (funcall function root)))
                    :name "share"
                    :on-done (lambda (result)
                               (destructuring-bind (done &optional problem)
                                   result
                                 (finish done problem)))
                    :on-error (lambda (condition)
                                (finish nil condition))))))))

(define-command :graph-fetch (frame)
  "Bring in what every remote of the repository has, and look at the
graph again."
  (start-share frame "Fetching" #'fetch-repository))

(define-command :graph-pull (frame)
  "Bring in what the branch is behind by, and merge it, and look at the
graph again."
  (start-share frame "Pulling" #'pull-repository))

(define-command :graph-push (frame)
  "Send the commits of the branch to where it goes, and look at the graph
again."
  (start-share frame "Pushing" #'push-repository))

(define-command :graph-force-push (frame)
  "After asking, replace what the remote has of the branch with the
commits of it, as long as nobody else has put anything on it that was
not brought in, and look at the graph again."
  (let ((kind (share-kind)))
    (ask-choice (frame-active frame)
                "Force push, replacing the commits of the remote branch?"
                '("Yes" "No")
                (lambda (answer)
                  (if (string-equal answer "yes")
                      (start-share frame "Force pushing"
                                   (lambda (root)
                                     (push-repository root :force t))
                                   kind)
                      (say frame "Not pushed"))))))

(define-command :graph-push-tags (frame)
  "Send the tags that the remote of the branch does not have, and look at
the graph again."
  (start-share frame "Pushing tags" #'push-tags))

(define-command :graph-tag (frame)
  "Ask for the name of a tag, and for the words that go with it, make the
tag on the commit that is checked out, an annotated one, or a plain one
when no words are given, and send it to the remote that the branch goes
to, and look at the graph again."
  (let ((kind (share-kind)))
    (ask-minibuffer-text
     (frame-active frame) "Tag name:"
     (lambda (name)
       (let ((name (string-trim '(#\Space #\Newline) name)))
         (if (zerop (length name))
             (say frame "No tag was made")
             (ask-minibuffer-text
              (frame-active frame)
              (format nil "Annotation for ~A:" name)
              (lambda (message)
                (start-share frame (format nil "Tagging ~A" name)
                             (lambda (root)
                               (tag-and-push
                                root name
                                (string-trim '(#\Space #\Newline)
                                             message)))
                             kind)))))))))

(defmethod item-operation ((item commit-item) operation)
  (case operation
    (:fetch (list :command :graph-fetch))
    (:pull (list :command :graph-pull))
    (:push (list :command :graph-push))
    (:current (list :keep :current))))


;;; The commit box

(defparameter *commit-modes*
  '((:commit . "Committed")
    (:amend . "Amended the last commit")
    (:push . "Committed and pushed")
    (:sync . "Committed and synced"))
  "What is said when each way to commit was done: the mode, and the
words.")

(defun commit-done (frame section status problem mode)
  "Tell the result of a commit of MODE: STATUS is :DONE, :COMMITTED, or
NIL, and PROBLEM is what went wrong. The box is emptied once there is
a commit, and Yogit looks again."
  (let ((basket (yogit-basket-of frame)))
    (when status
      (setf (yogit-section-message section) ""
            (yogit-section-amending section) nil))
    (when basket
      (set-busy basket :changes nil))
    (case status
      (:done (say frame (cdr (assoc mode *commit-modes*))))
      (:committed
       (alert frame (format nil "Committed, but not the rest: ~A" problem)))
      (t (alert frame (format nil "Could not commit: ~A" problem))))))

(defun start-commit (frame section root mode)
  "Commit the repository at ROOT in the way MODE says, with the message
of SECTION, on a thread of its own, as a hook, a push or a pull can take
long. Yogit looks again as soon as the commit is made, while the rest goes
on, and its section shows a line that moves until then."
  (let ((message (yogit-section-message section))
        (basket (yogit-basket-of frame)))
    (say frame "Committing...")
    (set-busy basket :changes t)
    (start-job (lambda (job)
                 (multiple-value-list
                  (commit-and-share
                   root message mode
                   :after-commit (lambda () (job-post job :committed)))))
               :name "commit"
               :on-result (lambda (piece)
                            (declare (ignore piece))
                            (setf (yogit-section-message section) ""
                                  (yogit-section-amending section) nil)
                            (when basket
                              (notify-basket basket)))
               :on-done (lambda (result)
                          (destructuring-bind (status &optional problem)
                              result
                            (commit-done frame section status problem
                                         mode)))
               :on-error (lambda (condition)
                           (set-busy basket :changes nil)
                           (alert frame (format nil "Could not commit: ~A"
                                                condition))))))

(defun begin-amend (frame basket section root)
  "Put the message of the last commit of the repository at ROOT in the box
of SECTION, to change it, as VS Code brings it up to amend, and give the
box the focus. The button amends until the commit is made."
  (let ((message (last-commit-message root)))
    (cond ((null message)
           (alert frame "There is no commit to amend"))
          (t
           (setf (yogit-section-message section) message
                 (yogit-section-amending section) t)
           (notify-basket basket)
           (rail-focus-field frame "yogit" :message)
           (say frame "Change the message, and amend")))))

(defun commit-with (frame mode)
  "Commit as the box of Yogit says, in the way MODE says: :COMMIT, :AMEND,
:PUSH or :SYNC. A message is needed, except to amend, and something has
to be staged, except to amend; when nothing is, but there are changes,
ask whether to stage them all."
  (let* ((basket (yogit-basket-of frame))
         (section (and basket (yogit-basket-changes basket)))
         (root (and basket (yogit-basket-repository basket))))
    (cond
      ((null root)
       (alert frame "There is no repository to commit in"))
      ((and (eq mode :amend)
            (not (yogit-section-amending section))
            (blank-p (yogit-section-message section)))
       (begin-amend frame basket section root))
      ((and (not (eq mode :amend))
            (blank-p (yogit-section-message section)))
       (alert frame "Write a message to commit with"))
      ((or (eq mode :amend) (staged-changes-p root))
       (start-commit frame section root mode))
      ((null (repository-changes root))
       (alert frame "There is nothing to commit"))
      (t
       (ask-choice (frame-active frame)
                   "Nothing is staged. Stage all changes and commit?"
                   '("Yes" "No")
                   (lambda (answer)
                     (cond ((not (string-equal answer "yes"))
                            (say frame "Not committed"))
                           (t
                            (multiple-value-bind (done problem)
                                (stage-all root)
                              (if done
                                  (start-commit frame section root mode)
                                  (alert frame
                                         (format nil "Could not stage: ~A"
                                                 problem))))))))))))

(define-command :commit (frame)
  "Commit what is staged with the message in the box of Yogit."
  (commit-with frame :commit))

(define-command :sync-changes (frame)
  "Bring in what the branch is behind by, and send what it is ahead by."
  (start-share frame "Syncing" #'sync-repository :changes))

(define-command :commit-amend (frame)
  "Make the last commit again with what is staged. With a message in the
box of Yogit it is the new one; without, the box gets the message of the
last commit to change, and amending is then done by the button."
  (commit-with frame :amend))

(define-command :commit-push (frame)
  "Commit what is staged with the message in the box of Yogit, and push."
  (commit-with frame :push))

(define-command :commit-sync (frame)
  "Commit what is staged with the message in the box of Yogit, and sync:
pull, and push."
  (commit-with frame :sync))
