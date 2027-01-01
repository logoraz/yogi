;;; Copyright (c) Erik P Almaraz
;;; context.lisp: contexts, sets of directories to work among.

(defpackage :yogi/core/context
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/basket
                #:base-name
                #:basket
                #:basket-act
                #:basket-actions
                #:basket-items
                #:basket-note
                #:basket-refresh
                #:item
                #:item-active-p
                #:item-buttons
                #:item-key
                #:item-open-p
                #:item-path
                #:notify-basket
                #:path-under-p
                #:subsection-item
                #:subsection-item-members)
  (:import-from :yogi/core/files
                #:data-directory
                #:normalize-path)
  (:export #:context
           #:context-name
           #:context-kind
           #:context-roots
           #:context-state
           #:context-owns-p
           #:keep-context-state
           #:valid-state
           #:contexts
           #:contexts-active
           #:contexts-list
           #:contexts-file
           #:contexts-default
           #:current-context
           #:default-context-p
           #:default-context-name
           #:named-context
           #:context-scope
           #:dired-context-items
           #:default-context-item
           #:context-item
           #:context-item-context
           #:context-root-item
           #:context-root-item-context
           #:contexts-file-name
           #:find-context
           #:active-context
           #:add-context
           #:delete-context
           #:rename-context
           #:context-add-root
           #:context-remove-root
           #:activate-context
           #:step-context
           #:save-contexts
           #:load-contexts)
  (:documentation "Contexts: a name for the set of directories one works
among, as the places of one task. A context of the kind :DIRED is a set
that the user declares by adding directories to it; one of the kind
:PROJECT has the root of one project, which Scribe shows when it is
switched to. One context is the active one, which the user switches, and
the contexts are kept in the data directory, in a file written whole at
each change, so that a bad file never keeps yogi from starting."))

(in-package :yogi/core/context)

;;; Code:

(defclass context ()
  ((name :initarg :name :accessor context-name
         :documentation "What the context is called, which no other has.")
   (kind :initarg :kind :initform :dired :reader context-kind
         :documentation ":DIRED for a set of directories, :PROJECT for the
root of a project, and :DEFAULT for the general Dired.")
   (roots :initarg :roots :initform '() :accessor context-roots
          :documentation "The directories of the context, as paths.")
   (state :initarg :state :initform nil :accessor context-state
          :documentation "What the context was when it was left, or NIL:
a list with :FILES, the files it had open, :PANES, what each pane showed,
as (:FILE PATH) or (:DIRECTORY PATH), and :ACTIVE, the place of the pane
that had the keys."))
  (:documentation "A set of directories that go together, with the buffers
and the layout of the panes it had when it was left."))

(defclass contexts (basket)
  ((default :initform (make-instance 'context :name "Dired"
                                             :kind :default)
            :reader contexts-default
            :documentation "The context that is there when no other is
switched to: the general Dired, which has no directories of its own. It
keeps what it had open, as the others do, but is not in the list.")
   (file :initarg :file :initform nil :reader contexts-file
         :documentation "Where the contexts are kept, or NIL to keep them
in memory only.")
   (list :initform '() :accessor contexts-list
         :documentation "The contexts, in the order they were made.")
   (active :initform nil :accessor contexts-active
           :documentation "The name of the context that is switched to,
or NIL when there is none."))
  (:default-initargs :title "Contexts")
  (:documentation "The contexts there are, and which is the active one."))

(defun contexts-file-name ()
  "Return the name of the file that holds the contexts."
  (concatenate 'string (data-directory) "/contexts.sexp"))

(defun find-context (basket name)
  "Return the context of BASKET called NAME, or NIL."
  (find name (contexts-list basket) :key #'context-name :test #'string=))

(defun default-context-name ()
  "Return the name of the general Dired, the context that is there when
none is switched to."
  "Dired")

(defun default-context-p (context)
  "True when CONTEXT is the general Dired, the context that is there when
none is switched to."
  (eq (context-kind context) :default))

(defun current-context (basket)
  "Return the context of BASKET that is there now: the active one, or the
general Dired when none is."
  (or (active-context basket) (contexts-default basket)))

(defun context-scope (context)
  "Return the name that the buffers opened while CONTEXT was there are
noted under, in the stack of the view of the places."
  (format nil "places/~A" (context-name context)))

(defun named-context (basket name)
  "Return the context of BASKET called NAME, the general Dired included,
or NIL."
  (if (string= name (default-context-name))
      (contexts-default basket)
      (find-context basket name)))

(defun context-owns-p (context path)
  "True when the file or directory PATH is in one of the directories of
CONTEXT."
  (and (find path (context-roots context) :test #'path-under-p) t))

(defun valid-state (state)
  "Return STATE when it has the shape that a context keeps, a list of
:FILES as strings, :PANES as (:FILE PATH) or (:DIRECTORY PATH), and
:ACTIVE as a place in the panes, else NIL, so that a state that was
changed by hand is let go and not trusted."
  (and (listp state)
       (evenp (length state))
       (let ((files (getf state :files))
             (panes (getf state :panes))
             (active (getf state :active 0)))
         (and (listp files)
              (every #'stringp files)
              (listp panes)
              (every (lambda (pane)
                       (and (consp pane)
                            (member (first pane) '(:file :directory))
                            (stringp (second pane))))
                     panes)
              (integerp active)
              (<= 0 active (max 0 (1- (length panes))))
              state))))

(defun keep-context-state (basket context state)
  "Keep STATE as what CONTEXT, of BASKET, was when it was left, and save
the contexts. Return STATE."
  (setf (context-state context) (valid-state state))
  (save-contexts basket)
  (context-state context))

(defun active-context (basket)
  "Return the context of BASKET that is switched to, or NIL."
  (and (contexts-active basket)
       (find-context basket (contexts-active basket))))

;;; Keeping them

(defun save-contexts (basket)
  "Write the contexts of BASKET to its file, making the directory if need
be. The old file stays whole until the new one is complete. Nothing is
done for a basket with no file. Return BASKET."
  (let ((file (contexts-file basket)))
    (when file
      (let ((part (concatenate 'string file ".part")))
        (ensure-directories-exist (sb-ext:parse-native-namestring file))
        (with-open-file (out (sb-ext:parse-native-namestring part)
                             :direction :output :if-exists :supersede
                             :external-format :utf-8)
          (with-standard-io-syntax
            (setf *print-readably* nil)
            (format out "(:yogi-contexts~% :version 1~% :active ~S~% ~
:default-state ~S~% :contexts~% ("
                    (contexts-active basket)
                    (context-state (contexts-default basket)))
            (loop :for first := t :then nil
                  :for context :in (contexts-list basket)
                  :do (unless first
                        (format out "~%  "))
                      (format out "(:name ~S :kind ~S :roots ~S~@[ ~
:state ~S~])"
                              (context-name context)
                              (context-kind context)
                              (context-roots context)
                              (context-state context)))
            (format out "))~%")))
        (psx:rename part file))))
  basket)

(defun read-contexts (data)
  "Return the contexts that DATA, as read from a file, describes, and the
name of the active one as the second value, and what the general Dired
kept as the third. Signal an error if it is not
the contents of a file of contexts."
  (unless (and (consp data)
               (eq (first data) :yogi-contexts)
               (eql (getf (rest data) :version) 1))
    (error "Not a file of contexts."))
  (values
   (mapcar (lambda (plist)
             (let ((name (getf plist :name))
                   (kind (getf plist :kind))
                   (roots (getf plist :roots)))
               (check-type name string)
               (check-type kind (member :dired :project))
               (check-type roots list)
               (dolist (root roots)
                 (check-type root string))
               (make-instance 'context :name name :kind kind
                                       :roots roots
                                       :state (valid-state
                                               (getf plist :state)))))
           (getf (rest data) :contexts))
   (getf (rest data) :active)
   (valid-state (getf (rest data) :default-state))))

(defun load-contexts (file)
  "Return the contexts basket that keeps what it holds in FILE and holds
what FILE holds. A file that is missing, or holds no contexts, gives a
basket with none."
  (let ((basket (make-instance 'contexts :file file)))
    (ignore-errors
     (with-open-file (in (sb-ext:parse-native-namestring file)
                         :external-format :utf-8
                         :if-does-not-exist nil)
       (when in
         (multiple-value-bind (list active default-state)
             (read-contexts (with-standard-io-syntax
                              (let ((*read-eval* nil))
                                (read in))))
           (setf (contexts-list basket) list
                 (context-state (contexts-default basket)) default-state
                 (contexts-active basket)
                 (and (stringp active)
                      (find-context basket active)
                      active))))))
    basket))

;;; Changing them

(defun add-context (basket name &key (kind :dired) roots)
  "Make the context called NAME, of KIND, over the directories ROOTS, in
BASKET, unless there is one called that, which is returned instead. Save
the contexts, and tell those who watch BASKET."
  (or (named-context basket name)
      (let ((context (make-instance
                      'context :name name :kind kind
                               :roots (mapcar #'normalize-path roots))))
        (setf (contexts-list basket)
              (append (contexts-list basket) (list context)))
        (save-contexts basket)
        (notify-basket basket)
        context)))

(defun delete-context (basket context)
  "Take CONTEXT out of BASKET. It stops being the active one if it was."
  (setf (contexts-list basket) (remove context (contexts-list basket)))
  (when (equal (contexts-active basket) (context-name context))
    (setf (contexts-active basket) nil))
  (save-contexts basket)
  (notify-basket basket)
  basket)

(defun rename-context (basket context name)
  "Call CONTEXT, of BASKET, NAME, unless another has that name. Return
true when it was renamed."
  (unless (or (named-context basket name) (default-context-p context))
    (when (equal (contexts-active basket) (context-name context))
      (setf (contexts-active basket) name))
    (setf (context-name context) name)
    (save-contexts basket)
    (notify-basket basket)
    t))

(defun context-add-root (basket context path)
  "Put the directory PATH among the directories of CONTEXT, of BASKET,
unless it is there. A context of a project keeps its one root. Return true
when it was added."
  (let ((path (normalize-path path)))
    (unless (or (member path (context-roots context) :test #'string=)
                (eq (context-kind context) :project))
      (setf (context-roots context)
            (append (context-roots context) (list path)))
      (save-contexts basket)
      (notify-basket basket)
      t)))

(defun context-remove-root (basket context path)
  "Take the directory PATH out of CONTEXT, of BASKET."
  (setf (context-roots context)
        (remove path (context-roots context) :test #'string=))
  (save-contexts basket)
  (notify-basket basket)
  context)

(defun activate-context (basket context)
  "Make CONTEXT, of BASKET, the active one, which is kept. The general
Dired is the one that is there when none is active. Return it."
  (setf (contexts-active basket)
        (if (default-context-p context) nil (context-name context)))
  (save-contexts basket)
  (notify-basket basket)
  context)

(defun step-context (basket step)
  "Return the context STEP places after the one that is there in the ring
of BASKET, which is the general Dired and then each context, in the order
they were made, or NIL when there are no contexts to go to."
  (let ((list (contexts-list basket)))
    (when list
      (let* ((ring (cons (contexts-default basket) list))
             (at (position (current-context basket) ring)))
        (nth (mod (+ (or at 0) step) (length ring)) ring)))))

;;; Drawing them

(defclass context-root-item (item)
  ((context :initarg :context :reader context-root-item-context))
  (:documentation "A directory of a context, as the context lists it: a
place that has a button to take it out."))

(defmethod item-key ((item context-root-item))
  (format nil "~A:~A" (context-name (context-root-item-context item))
          (item-path item)))

(defmethod item-buttons ((item context-root-item))
  '(("window-close-symbolic" "Remove from Context"
     (:basket :remove-root))))

(defclass context-item (subsection-item)
  ((context :initarg :context :reader context-item-context)
   (owner :initarg :owner :reader context-item-owner))
  (:documentation "A context, as a heading over its directories, with how
many there are. The active one is marked and open."))

(defmethod item-key ((item context-item))
  (format nil "context:~A" (context-name (context-item-context item))))

(defmethod item-active-p ((item context-item))
  (equal (contexts-active (context-item-owner item))
         (context-name (context-item-context item))))

(defmethod item-open-p ((item context-item))
  (item-active-p item))

(defmethod item-buttons ((item context-item))
  (unless (item-active-p item)
    `(("yogi-context-symbolic" "Switch to Context"
       (:switch-context ,(context-item-context item))))))

(defmethod basket-items ((basket contexts))
  (mapcar (lambda (context)
            (make-instance
             'context-item
             :name (context-name context)
             :path (context-name context)
             :context context
             :owner basket
             :members (mapcar (lambda (root)
                                (make-instance 'context-root-item
                                               :name (base-name root)
                                               :path root
                                               :context context
                                               :icon "folder-symbolic"))
                              (context-roots context))))
          (contexts-list basket)))

(defclass default-context-item (context-item) ()
  (:documentation "The general Dired, as a context in the list: a heading
with no directories, marked while it is the one that is there."))

(defmethod item-key ((item default-context-item))
  "context-default")

(defmethod item-active-p ((item default-context-item))
  (default-context-p (current-context (context-item-owner item))))

(defmethod item-buttons ((item default-context-item))
  (unless (item-active-p item)
    `(("yogi-context-symbolic" "Switch to Dired"
       (:switch-context ,(context-item-context item))))))

(defun dired-context-items (basket)
  "Return the items of the contexts of BASKET as the basket of the places
lists them: the general Dired first, the others after it. There are none
while there is no context but the general Dired."
  (when (contexts-list basket)
    (cons (make-instance 'default-context-item
                         :name (context-name (contexts-default basket))
                         :path (context-name (contexts-default basket))
                         :context (contexts-default basket)
                         :owner basket
                         :members '())
          (basket-items basket))))

(defmethod basket-note ((basket contexts))
  "Contexts")

(defmethod basket-actions ((basket contexts))
  '(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("New Context..." (:command :context-new))
             ("New Project Context" (:command :context-new-project))
             ("Add Directory to Context" (:command :context-add)))))))

(defmethod basket-act ((basket contexts) key &rest arguments)
  (let ((item (first arguments)))
    (case key
      (:refresh (basket-refresh basket))
      (:remove-root
       (when (typep item 'context-root-item)
         (context-remove-root basket (context-root-item-context item)
                              (item-path item)))))))
