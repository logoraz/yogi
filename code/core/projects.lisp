(defpackage :yogi/core/projects
  (:use :cl)
  (:import-from :yogi/core/files
                #:normalize-path)
  (:import-from :yogi/core/basket
                #:directory-p
                #:item
                #:item-action
                #:item-active-p
                #:item-buttons
                #:item-key
                #:item-operation
                #:item-path
                #:item-peek
                #:project-name)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:export #:watch-pins
           #:pinned-projects
           #:project-pinned-p
           #:pin-project
           #:unpin-project
           #:step-pinned-project
           #:project-pin-item
           #:pin-items)
  (:documentation "The settings of the project that is open, the recent
ones, and the pinned projects, which stay in Scribe and in the list of
buffers until they are taken off."))

(in-package :yogi/core/projects)


;;; Code:

(define-setting :project-root nil
  :type '(or null string)
  :documentation "The directory of the project that was open when yogi
was left, which the tree shows again at the next start.")

(define-setting :restore-project t
  :type 'boolean :kind :config
  :documentation "True to open the project that was open when yogi was
left, in Scribe, at the next start. Otherwise yogi starts with none.")

(define-setting :show-scribe-page t
  :type 'boolean :kind :config
  :documentation "True to show the Scribe page when Scribe is chosen on
the rail. Otherwise it shows the scratch buffer.")

(define-setting :recent-projects '()
  :type 'list
  :documentation "The directories of the projects that were open, the last
one first, which the Scribe page lists.")

(define-setting :pinned-projects '()
  :type 'list
  :documentation "The directories of the projects that are pinned, in the
order they were pinned in, which stay in Scribe and in the list of buffers
until they are taken off, and are there again at the next start.")

(define-setting :basket-section-open nil
  :type 'boolean
  :documentation "True when the Basket section at the bottom of the Scribe
view is open while a project is.")


;;; Pinned projects

(defvar *pin-watchers* '()
  "The functions that are called when the pinned projects change.")

(defun watch-pins (function)
  "Have FUNCTION, with no arguments, called whenever a project is pinned
or taken off."
  (push function *pin-watchers*))

(defun notify-pins ()
  "Tell those who watch the pinned projects that they changed."
  (dolist (watcher (reverse *pin-watchers*))
    (funcall watcher)))

(defun pinned-projects ()
  "Return the directories of the pinned projects, in the order they were
pinned in, leaving out those that are not there any more."
  (remove-if-not #'directory-p (setting :pinned-projects)))

(defun project-pinned-p (root)
  "True when the directory ROOT is a pinned project."
  (and root
       (member (normalize-path root) (setting :pinned-projects)
               :test #'string=)
       t))

(defun pin-project (root)
  "Pin the directory ROOT as a project, after those that are pinned, and
keep it for the next run. Return true when it was not pinned yet."
  (let ((root (normalize-path root)))
    (unless (project-pinned-p root)
      (setf (setting :pinned-projects)
            (append (setting :pinned-projects) (list root)))
      (notify-pins)
      t)))

(defun unpin-project (root)
  "Take the directory ROOT off the pinned projects. Return true when it
was pinned."
  (let ((root (normalize-path root)))
    (when (project-pinned-p root)
      (setf (setting :pinned-projects)
            (remove root (setting :pinned-projects) :test #'string=))
      (notify-pins)
      t)))

(defun step-pinned-project (current step)
  "Return the pinned project STEP places on from the directory CURRENT in
the ring of the pinned projects, or NIL when there are none. When CURRENT
is not pinned, STEP 1 gives the first and STEP -1 the last."
  (let* ((list (pinned-projects))
         (count (length list))
         (at (and current
                  (position (normalize-path current) list
                            :test #'string=))))
    (when (plusp count)
      (nth (mod (if at (+ at step) (if (plusp step) 0 -1)) count)
           list))))

(defclass project-pin-item (item)
  ((current :initarg :current :initform nil :reader item-active-p
            :documentation "True for the project that is open."))
  (:documentation "A pinned project, in the Projects subsection of Scribe:
its name and nothing else. One click opens it, and a button that is seen
while the row is passed over takes it off."))

(defmethod item-key ((item project-pin-item))
  (concatenate 'string "pin:" (item-path item)))

(defmethod item-action ((item project-pin-item))
  (list :pinned-project (item-path item)))

(defmethod item-peek ((item project-pin-item))
  nil)

(defmethod item-buttons ((item project-pin-item))
  '(("window-close-symbolic" "Remove Project" (:basket :unpin))))

(defmethod item-operation ((item project-pin-item) operation)
  (when (eq operation :discard)
    (list :basket :unpin)))

(defun pin-items (root)
  "Return the items of the pinned projects, the one at ROOT, the project
that is open, marked."
  (mapcar (lambda (path)
            (make-instance 'project-pin-item
                           :name (project-name path)
                           :path path
                           :icon "folder-symbolic"
                           :current (equal path root)))
          (pinned-projects)))
