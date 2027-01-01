(defpackage :yogi/core/buffers-basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-actions
                #:basket-badge
                #:basket-act
                #:basket-items
                #:basket-members
                #:basket-pinned-count
                #:basket-raising-p
                #:basket-shares-room-p
                #:basket-note
                #:basket-refresh
                #:basket-title
                #:item
                #:item-action
                #:item-active-p
                #:item-buttons
                #:item-detail
                #:item-key
                #:item-open-p
                #:item-operation
                #:item-peek
                #:nested-basket
                #:notify-basket
                #:path-under-p
                #:project-name
                #:project-root
                #:subsection-item
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-entries
                #:buffer-kind
                #:buffer-display-name
                #:buffer-label
                #:buffer-name
                #:recent-buffers
                #:text-buffer-path
                #:watch-buffers)
  (:import-from :yogi/core/context
                #:active-context
                #:context-name
                #:context-owns-p
                #:contexts
                #:contexts-list)
  (:import-from :yogi/core/dired
                #:directory-buffer
                #:directory-location)
  (:import-from :yogi/core/projects
                #:watch-pins
                #:pinned-projects
                #:project-pinned-p
                #:unpin-project)
  (:export #:buffer-group-kind
           #:buffer-subsection-key
           #:buffer-item-buffer
           #:buffer-origin
           #:buffer-item
           #:listed-buffers
           #:buffer-group
           #:buffer-subsection
           #:buffers-basket
           #:watch-members
           #:sync-groups
           #:buffer-group-buffers)
  (:documentation "The open buffers as a basket: in a section for the
general ones, one for the projects that have something open, and one for the
contexts."))

(in-package :yogi/core/buffers-basket)


;;; Code:

(defparameter *entry-titles*
  '(("places" . "Dired") ("search" . "Search") ("buffers" . "Buffers")
    ("scribe" . "Scribe") ("yogit" . "Yogit")
    ("extensions" . "Extensions"))
  "How the views of the rail are called, by their names.")

(defun buffer-origin (buffer)
  "Return the title of the view of the rail that showed BUFFER first, or
NIL when none did."
  (let ((name (first (buffer-entries buffer))))
    (and name (or (cdr (assoc name *entry-titles* :test #'string=))
                  name))))

;;; Buffers

(defclass buffer-item (item)
  ((buffer :initarg :buffer :reader buffer-item-buffer))
  (:documentation "An open buffer. Choosing it shows it, and passing over
it looks at it."))

(defmethod item-key ((item buffer-item))
  (buffer-name (buffer-item-buffer item)))

(defmethod item-detail ((item buffer-item))
  (let* ((buffer (buffer-item-buffer item))
         (origin (buffer-origin buffer)))
    (if origin
        (format nil "~A (~A)" (buffer-label buffer) origin)
        (buffer-label buffer))))

(defmethod item-action ((item buffer-item))
  (list :buffer (buffer-item-buffer item)))

(defmethod item-peek ((item buffer-item))
  (list :peek (buffer-item-buffer item)))

(defun listed-buffers ()
  "Return the open buffers that the list of buffers shows: all but the
special ones, which no pane shows."
  (remove :special *buffers* :key #'buffer-kind))

;;; The buffers are grouped: the general ones, those of the projects, a
;;; subsection for each project that has something open, and those of the
;;; contexts, a subsection for each context. A buffer is in a project when
;;; its file or directory is under the root of one, and in a context when it
;;; is under the roots of one; so it may be in a project and in contexts,
;;; and is general when it is in no project.

(defclass buffer-group (basket)
  ((kind :initarg :kind :reader buffer-group-kind
         :documentation ":GENERAL, :PROJECTS or :CONTEXTS.")
   (owner :initarg :owner :reader buffer-group-owner
          :documentation "The basket of the buffers that has this group."))
  (:documentation "A section of the list of buffers: the buffers that
belong to no project, or the projects, or the contexts."))

(defclass buffer-subsection (subsection-item)
  ((owner :initarg :owner :reader buffer-subsection-owner)
   (kind :initarg :kind :reader buffer-subsection-kind
         :documentation ":PROJECT or :CONTEXT.")
   (key :initarg :key :reader buffer-subsection-key
        :documentation "The root of the project, or the name of the
context.")
   (buffers :initarg :buffers :reader buffer-subsection-buffers))
  (:documentation "A project, or a context, as a heading over its buffers,
with how many there are. The project that is open and the context that is
active are marked and open."))

(defclass scoped-buffer-item (buffer-item)
  ((scope :initarg :scope :reader scoped-buffer-item-scope))
  (:documentation "A buffer under a project or a context, which may be
under others too, so that its key says which."))

(defclass buffers-basket (nested-basket)
  ((root-function :initarg :root-function :initform (constantly nil)
                  :reader buffers-basket-root-function
                  :documentation "A function with no arguments that returns
the root of the project that is open, or NIL.")
   (general :initform '() :accessor buffers-basket-general
            :documentation "The general buffers, as of the last time they
changed.")
   (projects :initform '() :accessor buffers-basket-projects
             :documentation "The buffers of each project, as (ROOT .
BUFFERS), the one that is open first.")
   (context-buffers :initform '() :accessor buffers-basket-context-buffers
                    :documentation "The buffers of each context, as (NAME .
BUFFERS), in the order of the contexts.")
   (roots :initform (make-hash-table :test 'equal)
          :reader buffers-basket-roots
          :documentation "The root found for each directory that a file is
in, or :NONE, so that the disk is looked at once for each.")
   (contexts :initarg :contexts :initform nil
             :reader buffers-basket-contexts
             :documentation "The basket of the contexts, or NIL.")
   (member-watchers :initform '() :accessor buffers-basket-member-watchers
                    :documentation "The functions to call when the groups
are others, which they never are, since there are three."))
  (:default-initargs :title "Buffer List")
  (:documentation "The open buffers, in a section for the general ones, one
for the projects that have something open, and one for the contexts. It is
made again whenever the buffers change."))

(defmethod basket-shares-room-p ((basket buffers-basket))
  t)

(defmethod basket-raising-p ((basket buffers-basket))
  t)

(defmethod basket-pinned-count ((basket buffers-basket))
  "Only the general buffers stay on top."
  1)

(defun watch-members (basket function)
  "Have FUNCTION, with no arguments, called whenever the groups of the
buffers basket BASKET are others than they were, and not when only their
buffers change."
  (push function (buffers-basket-member-watchers basket))
  basket)

(defun buffer-place (buffer)
  "Return the file or the directory that BUFFER is of, or NIL when it is
of none."
  (typecase buffer
    (directory-buffer (directory-location buffer))
    (t (and (eq (buffer-kind buffer) :text) (text-buffer-path buffer)))))

(defun buffer-project-root (basket buffer)
  "Return the root of the project that BUFFER belongs to, a directory, or
NIL when it belongs to none. Only a text that is a file, or a directory,
does: to the open project when it is under it, else to the pinned project
that holds it, else to the project that holds it."
  (let ((path (buffer-place buffer)))
    (when path
      (let* ((current (funcall (buffers-basket-root-function basket)))
             (pinned (find-if (lambda (root) (path-under-p path root))
                              (sort (copy-list (pinned-projects)) #'>
                                    :key #'length))))
        (cond
          ((and current (path-under-p path current))
           current)
          (pinned pinned)
          (t
           (let* ((cache (buffers-basket-roots basket))
                  (directory (if (typep buffer 'directory-buffer)
                                 path
                                 (directory-namestring path)))
                  (found (gethash directory cache)))
             (unless found
               (setf found (or (ignore-errors (project-root path)) :none)
                     (gethash directory cache) found))
             (and (not (eq found :none)) found))))))))

(defun sync-groups (basket)
  "Work out what the groups of BASKET hold again from the buffers: the
general ones, those of each project, the open one first, then the pinned
ones, which are there with no buffers too, and the others in the order they
were, and those of each context."
  (let ((general '())
        (projects '())
        (current (funcall (buffers-basket-root-function basket)))
        (known (mapcar #'car (buffers-basket-projects basket)))
        (pinned (pinned-projects))
        (contexts (and (buffers-basket-contexts basket)
                       (contexts-list (buffers-basket-contexts basket))))
        (listed (recent-buffers (listed-buffers))))
    (dolist (buffer listed)
      (let ((root (buffer-project-root basket buffer)))
        (if root
            (let ((entry (assoc root projects :test #'equal)))
              (if entry
                  (push buffer (cdr entry))
                  (push (list root buffer) projects)))
            (push buffer general))))
    ;; The pinned projects are all there, with or without buffers.
    (dolist (root pinned)
      (unless (assoc root projects :test #'equal)
        (push (list root) projects)))
    (flet ((position-of (entry)
             (let ((pin (position (car entry) pinned :test #'equal)))
               (if pin
                   pin
                   (+ (length pinned)
                      (or (position (car entry) known :test #'equal)
                          (length known)))))))
      (setf projects (stable-sort
                      (mapcar (lambda (entry)
                                (cons (car entry) (reverse (cdr entry))))
                              (nreverse projects))
                      #'<
                      :key (lambda (entry)
                             (if (equal (car entry) current)
                                 -1
                                 (position-of entry))))))
    (setf (buffers-basket-general basket) (nreverse general)
          (buffers-basket-projects basket) projects
          (buffers-basket-context-buffers basket)
          (mapcar (lambda (context)
                    (cons (context-name context)
                          (remove-if-not
                           (lambda (buffer)
                             (let ((place (buffer-place buffer)))
                               (and place (context-owns-p context place))))
                           listed)))
                  contexts))
    (basket-members basket)))

(defun make-buffer-groups (basket)
  "Return the three sections of BASKET: general, projects and contexts."
  (mapcar (lambda (kind title)
            (make-instance 'buffer-group :kind kind :owner basket
                                         :title title))
          '(:general :projects :contexts)
          '("General" "Projects" "Contexts")))

(defmethod initialize-instance :after ((basket buffers-basket) &key)
  (setf (basket-members basket) (make-buffer-groups basket))
  (sync-groups basket)
  (when (buffers-basket-contexts basket)
    (watch-basket (buffers-basket-contexts basket)
                  (lambda ()
                    (sync-groups basket)
                    (notify-basket basket))))
  (watch-pins (lambda ()
                (sync-groups basket)
                (notify-basket basket)))
  (watch-buffers (lambda ()
                   (sync-groups basket)
                   (notify-basket basket))))

(defmethod basket-refresh ((basket buffers-basket))
  (clrhash (buffers-basket-roots basket))
  (sync-groups basket)
  (notify-basket basket))

(defgeneric buffer-group-buffers (group)
  (:documentation "Return the buffers that GROUP, a section of the list of
buffers or a project or a context in it, shows, the one viewed last first.")
  (:method ((group buffer-group))
    (let ((owner (buffer-group-owner group)))
      (ecase (buffer-group-kind group)
        (:general (buffers-basket-general owner))
        (:projects (remove-duplicates
                    (loop :for (nil . buffers)
                            :in (buffers-basket-projects owner)
                          :append buffers)
                    :from-end t))
        (:contexts (remove-duplicates
                    (loop :for (nil . buffers)
                            :in (buffers-basket-context-buffers owner)
                          :append buffers)
                    :from-end t)))))
  (:method ((group buffer-subsection))
    (buffer-subsection-buffers group)))

(defmethod item-key ((item scoped-buffer-item))
  (format nil "~A:~A" (scoped-buffer-item-scope item)
          (buffer-name (buffer-item-buffer item))))

(defun make-buffer-item (buffer &optional scope)
  "Return the item for BUFFER, under the project or context SCOPE when it
is given."
  (apply #'make-instance (if scope 'scoped-buffer-item 'buffer-item)
         :buffer buffer
         :name (buffer-display-name buffer)
         :path (buffer-name buffer)
         :icon "yogi-file-symbolic"
         (and scope (list :scope scope))))

(defun buffer-subsections (group)
  "Return the subsections of GROUP, a section of projects or of contexts,
one for each project that has a buffer, and for each context."
  (let* ((owner (buffer-group-owner group))
         (projects (eq (buffer-group-kind group) :projects)))
    (mapcar (lambda (entry)
              (let ((scope (format nil "~A:~A" (if projects "project"
                                                   "context")
                                   (car entry))))
                (make-instance
                 'buffer-subsection
                 :name (if projects
                           (project-name (car entry))
                           (car entry))
                 :path (car entry)
                 :owner owner
                 :kind (if projects :project :context)
                 :key (car entry)
                 :buffers (cdr entry)
                 :members (mapcar (lambda (buffer)
                                    (make-buffer-item buffer scope))
                                  (cdr entry)))))
            (if projects
                (buffers-basket-projects owner)
                (buffers-basket-context-buffers owner)))))

(defmethod basket-items ((group buffer-group))
  (if (eq (buffer-group-kind group) :general)
      (mapcar #'make-buffer-item (buffer-group-buffers group))
      (buffer-subsections group)))

(defmethod basket-note ((group buffer-group))
  (case (buffer-group-kind group)
    (:general nil)
    (t (basket-title group))))

(defmethod item-key ((item buffer-subsection))
  (format nil "~(~A~):~A" (buffer-subsection-kind item)
          (buffer-subsection-key item)))

(defmethod item-active-p ((item buffer-subsection))
  (let ((owner (buffer-subsection-owner item)))
    (ecase (buffer-subsection-kind item)
      (:project (equal (buffer-subsection-key item)
                       (funcall (buffers-basket-root-function owner))))
      (:context (let ((contexts (buffers-basket-contexts owner)))
                  (and contexts
                       (let ((active (active-context contexts)))
                         (and active
                              (equal (context-name active)
                                     (buffer-subsection-key item))))))))))

(defmethod item-open-p ((item buffer-subsection))
  (and (or (eq (buffer-subsection-kind item) :project)
           (item-active-p item)
           (buffer-subsection-buffers item))
       t))

(defmethod item-buttons ((item buffer-subsection))
  `(("window-close-symbolic" "Close Buffers" (:close-buffers ,item))))

(defun default-buffer-p (buffer)
  "True when BUFFER is one that is there from the start and is not one the
user opened: the directory, the messages, the splash, the scribe and the
scratch."
  (or (member (buffer-kind buffer) '(:directory :messages :splash :scribe))
      (and (eq (buffer-kind buffer) :text)
           (null (text-buffer-path buffer))
           (string= (buffer-name buffer) "*scratch*"))))

(defmethod basket-badge ((group buffer-group))
  "The number of the general buffers, drawn blue when some of them are not
the ones that are there from the start, and the number of the projects,
always drawn blue; the contexts count in their subsections."
  (case (buffer-group-kind group)
    (:general
     (let ((buffers (buffer-group-buffers group)))
       (values (length buffers)
               (and (notevery #'default-buffer-p buffers) t))))
    (:projects
     (values (length (buffers-basket-projects (buffer-group-owner group)))
             t))))

(defmethod basket-actions ((group buffer-group))
  `(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("Close Buffers" (:close-buffers ,group)))))))

(defmethod basket-act ((group buffer-group) key &rest arguments)
  (case key
    (:refresh (basket-refresh (buffer-group-owner group)))
    (:unpin (let ((item (first arguments)))
              (when (and (typep item 'buffer-subsection)
                         (eq (buffer-subsection-kind item) :project))
                (unpin-project (buffer-subsection-key item)))))))

(defmethod item-operation ((item buffer-subsection) operation)
  "The keys of the sidebar on a project: to open it, and to take it off the
pinned ones when it is pinned."
  (when (eq (buffer-subsection-kind item) :project)
    (case operation
      (:current (list :pinned-project (buffer-subsection-key item)))
      (:discard (and (project-pinned-p (buffer-subsection-key item))
                     (list :basket :unpin))))))
