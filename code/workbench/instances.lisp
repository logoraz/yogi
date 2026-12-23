(defpackage :yogi/workbench/instances
  (:use :cl)
  (:export #:instance
           #:instance-id
           #:instance-group
           #:instance-title
           #:instance-payload
           #:instance-set
           #:make-instance-set
           #:instance-set-instances
           #:instance-set-current
           #:instance-set-shown
           #:add-instance
           #:remove-instance
           #:select-instance
           #:instance-groups)
  (:documentation "The several of a kind that a tab of the dock holds, as
VS Code holds several terminals: a list of instances, each with a title
and a group, of which one is current, and some are shown, side by side
when one was split. The list is drawn on the right of
the tab, a group at a time, with a button to add one and one to close
each.

An instance is titled with a prefix and a number, as in \"mREPL 2\". The
number counts the instances that the set has made, so that a title is not
used again after its instance is closed. What an instance is, a page of a
toolkit, is its payload, which the set does not look at."))

(in-package :yogi/workbench/instances)

;;; Code:

(defstruct (instance (:constructor new-instance) (:copier nil))
  "One of the instances of a set: its ID, in the order they were made,
the GROUP it is listed under, its TITLE, and its PAYLOAD."
  id group title payload)

(defstruct (instance-set (:copier nil))
  "The instances of a tab: INSTANCES, in the order they were made, the
CURRENT one, the SHOWN ones, left to right, which include it, and COUNT,
the number that the next instance is made with."
  (instances '())
  (current nil)
  (shown '())
  (count 0))

(defun add-instance (set group prefix payload &key split)
  "Add an instance to SET, listed under GROUP, titled with PREFIX and the
next number, and holding PAYLOAD. It becomes the current one, shown alone,
or after the ones that are shown when SPLIT is true. Return it."
  (let* ((number (incf (instance-set-count set)))
         (instance (new-instance :id number :group group
                                 :title (format nil "~A ~D" prefix number)
                                 :payload payload)))
    (setf (instance-set-instances set)
          (append (instance-set-instances set) (list instance))
          (instance-set-current set) instance
          (instance-set-shown set)
          (if split
              (append (instance-set-shown set) (list instance))
              (list instance)))
    instance))

(defun select-instance (set instance)
  "Make INSTANCE the current one of SET, if it is one of them. Return
true when it is."
  (when (member instance (instance-set-instances set))
    (setf (instance-set-current set) instance)
    (unless (member instance (instance-set-shown set))
      (setf (instance-set-shown set) (list instance)))
    t))

(defun remove-instance (set instance)
  "Take INSTANCE out of SET. When it was the current one, the one after it
becomes current, or the one before when it was the last, or none when it
was the only one; one that is shown beside it is preferred. Return the
current instance."
  (let* ((all (instance-set-instances set))
         (position (position instance all)))
    (when position
      (setf (instance-set-instances set) (remove instance all))
      (when (eq instance (instance-set-current set))
        (let ((rest (instance-set-instances set)))
          (setf (instance-set-current set)
                (and rest
                     (nth (min position (1- (length rest))) rest)))
          (let ((beside (remove instance (instance-set-shown set))))
            (when beside
              (setf (instance-set-current set) (first beside))))))
      (setf (instance-set-shown set)
            (remove instance (instance-set-shown set)))
      (when (and (null (instance-set-shown set)) (instance-set-current set))
        (setf (instance-set-shown set) (list (instance-set-current set)))))
    (instance-set-current set)))

(defun instance-groups (set)
  "Return the instances of SET as a list of groups, each a list of the name
of the group and its instances, the groups in the order that they first
had an instance and the instances in the order they were made."
  (let ((groups '()))
    (dolist (instance (instance-set-instances set))
      (let ((entry (assoc (instance-group instance) groups
                          :test #'string=)))
        (if entry
            (push instance (cdr entry))
            (push (list (instance-group instance) instance) groups))))
    (mapcar (lambda (entry)
              (cons (car entry) (reverse (cdr entry))))
            (nreverse groups))))
