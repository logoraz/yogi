;;; Copyright (c) Erik P Almaraz
;;; dired-basket.lisp: the two sections of the view of the places.

(defpackage :yogi/core/dired-basket
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-act
                #:basket-actions
                #:basket-badge
                #:basket-collapsible-p
                #:basket-items
                #:basket-room-role
                #:basket-shape
                #:basket-title
                #:item-badge-active-p
                #:item-buttons
                #:item-count
                #:item-name
                #:item-path
                #:make-subsection
                #:notify-basket
                #:subsection-item
                #:subsection-item-members
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:buffer-display-name
                #:buffer-kind
                #:buffer-name
                #:watch-buffers)
  (:import-from :yogi/core/buffers-basket
                #:buffer-item
                #:listed-buffers)
  (:import-from :yogi/core/context
                #:context-item
                #:context-root-item
                #:contexts
                #:contexts-list
                #:context-scope
                #:current-context
                #:dired-context-items)
  (:import-from :yogi/core/scribe-basket
                #:entry-files
                #:file-buffer-items)
  (:export #:basket-owners
           #:place-section-item
           #:place-section-owner
           #:route-action
           #:owner-routing-basket
           #:quick-access
           #:quick-access-members
           #:dired-basket
           #:dired-basket-files)
  (:documentation "The view of the places, as two sections, as Scribe has
them: QUICK ACCESS, with the favorites, the bookmarks and the drives, in
that order, and BASKET, with the files that are open in the context that
is there, and the contexts, the general Dired among them."))

(in-package :yogi/core/dired-basket)


;;; Code:

;;; Subsections that are baskets

(defun route-action (name action)
  "Return ACTION, as a button or a menu of a heading of a subsection has
it, so that it reaches the basket called NAME: an action of the basket,
(:BASKET KEY . ARGUMENTS), becomes (:BASKET :SECTION NAME KEY . ARGUMENTS),
in a menu as well, and others stay as they are."
  (cond ((and (consp action) (eq (first action) :basket))
         (list* :basket :section name (rest action)))
        ((and (consp action) (eq (first action) :menu))
         (list :menu (mapcar (lambda (entry)
                               (route-entry name entry))
                             (second action))))
        (t action)))

(defun route-entry (name entry)
  "Return ENTRY, one of a menu, as ROUTE-ACTION says, for the basket
called NAME."
  (cond ((atom entry) entry)
        ((and (consp (second entry)) (eq (first (second entry)) :submenu))
         (list (first entry)
               (list :submenu (mapcar (lambda (sub) (route-entry name sub))
                                      (second (second entry))))))
        (t (list (first entry) (route-action name (second entry))))))

(defclass place-section-item (subsection-item)
  ((owner :initarg :owner :reader place-section-owner
          :documentation "The basket whose items are under the heading,
which the buttons of the heading and the rows under it are for.")
   (count :initarg :count :initform nil :reader place-section-count
          :documentation "How many there are to show in the bubble, or NIL
for the number of items under the heading."))
  (:documentation "A subsection that is a basket of its own: a heading
with the buttons of that basket, and its items under it."))

(defmethod item-count ((item place-section-item))
  (or (place-section-count item)
      (length (subsection-item-members item))))

(defmethod item-badge-active-p ((item place-section-item))
  (let ((owner (place-section-owner item)))
    (multiple-value-bind (count active)
        (if owner (basket-badge owner) nil)
      (if count
          active
          (plusp (item-count item))))))

(defmethod item-buttons ((item place-section-item))
  (let ((owner (place-section-owner item)))
    (and owner
         (loop :for (icon tooltip action group) :in (basket-actions owner)
               :unless (equal action '(:basket :refresh))
                 :collect (list icon tooltip
                                (route-action (basket-title owner) action)
                                group)))))


;;; Baskets whose actions go to the baskets under their headings

(defclass owner-routing-basket (basket)
  ((owners :initarg :owners :initform '() :reader basket-owners
           :documentation "The baskets whose items are in it."))
  (:documentation "A basket of subsections that are baskets, which does
what an action is for by handing it to the one that it is for."))

(defgeneric item-owner (basket item)
  (:documentation "Return the basket that ITEM, of BASKET, belongs to, or
NIL.")
  (:method ((basket owner-routing-basket) item)
    (if (typep item 'place-section-item)
        (place-section-owner item)
        (find-if (lambda (owner)
                   (find (item-path item) (basket-items owner)
                         :key #'item-path :test #'equal))
                 (basket-owners basket)))))

(defmethod basket-act ((basket owner-routing-basket) key &rest arguments)
  (if (eq key :section)
      (destructuring-bind (&optional item name real &rest more) arguments
        (let ((owner (find name (basket-owners basket)
                           :key #'basket-title :test #'equal)))
          (when owner
            (apply #'basket-act owner real item more))))
      (let ((owner (and (first arguments)
                        (item-owner basket (first arguments)))))
        (when owner
          (apply #'basket-act owner key arguments)))))

(defmethod initialize-instance :after ((basket owner-routing-basket) &key)
  (dolist (owner (basket-owners basket))
    (watch-basket owner (lambda () (notify-basket basket)))))

(defmethod basket-shape ((basket owner-routing-basket))
  :tree)

(defmethod basket-collapsible-p ((basket owner-routing-basket))
  t)


;;; QUICK ACCESS

(defclass quick-access (owner-routing-basket) ()
  (:default-initargs :title "QUICK ACCESS")
  (:documentation "The favorites, the bookmarks and the drives, each a
subsection, always in that order."))

(defun quick-access-members (places)
  "Return the baskets of PLACES, a list of baskets, that QUICK-ACCESS is
made of, in the order that it has them: the favorites, the bookmarks and
the drives."
  (loop :for type :in '(yogi/core/basket:favorites
                        yogi/core/basket:bookmarks
                        yogi/core/basket:drives)
        :for found := (find-if (lambda (basket) (typep basket type))
                               places)
        :when found :collect found))

(defmethod basket-items ((basket quick-access))
  (mapcar (lambda (owner)
            (make-instance 'place-section-item
                           :name (basket-title owner)
                           :path (basket-title owner)
                           :owner owner
                           :members (basket-items owner)))
          (basket-owners basket)))

(defmethod basket-room-role ((basket quick-access))
  :main)

(defmethod basket-actions ((basket quick-access))
  '(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("Edit Order" (:basket :edit))
             ("Done Editing" (:basket :done)))))))

(defmethod basket-act ((basket quick-access) key &rest arguments)
  "Refresh, and start or end moving the items about, for all the
subsections at once; anything else goes to the one it is for."
  (if (member key '(:refresh :edit :done))
      (dolist (owner (basket-owners basket))
        (apply #'basket-act owner key arguments))
      (call-next-method)))


;;; BASKET

(defclass dired-basket (owner-routing-basket)
  ((contexts :initarg :contexts :reader dired-basket-contexts)
   (root-function :initarg :root-function :initform (constantly nil)
                  :reader dired-basket-root-function
                  :documentation "A function with no arguments that returns
the root of the project that is open in Scribe, or NIL, which the folders
of the files are shown from.")
   (seen :initform '() :accessor dired-basket-seen
         :documentation "The files that were listed last, to tell the
basket changed only when they are others, not when one is viewed."))
  (:default-initargs :title "BASKET")
  (:documentation "The files that are open in the context that is there,
and the contexts. With no context but the general Dired, which is the
default context, it lists all the files that were opened."))

(defun dired-basket-files (basket)
  "Return the open buffers of files that were opened while the context
that is there in BASKET was, in the order they were opened in."
  (entry-files (context-scope
                (current-context (dired-basket-contexts basket)))))

(defun directory-buffer-items ()
  "Return the items of the directory buffers there are, each called by
the last part of the place it is at."
  (loop :for buffer :in (listed-buffers)
        :when (eq (buffer-kind buffer) :directory)
          :collect (make-instance 'buffer-item
                                  :buffer buffer
                                  :name (buffer-display-name buffer)
                                  :path (buffer-name buffer)
                                  :icon "yogi-folder-symbolic")))

(defmethod basket-items ((basket dired-basket))
  (let* ((contexts (dired-basket-contexts basket))
         (files (dired-basket-files basket))
         (subsections
           (list (make-subsection
                  "Buffers"
                  (append (directory-buffer-items)
                          (file-buffer-items
                           files
                           (funcall (dired-basket-root-function basket))))
                  :badge-active (and files t))
                 (make-instance 'place-section-item
                                :name "Contexts" :path "Contexts"
                                :owner contexts
                                :count (length (contexts-list contexts))
                                :members (dired-context-items contexts)))))
    subsections))

(defmethod item-owner ((basket dired-basket) item)
  (if (or (typep item 'context-item) (typep item 'context-root-item))
      (dired-basket-contexts basket)
      (call-next-method)))

(defmethod initialize-instance :after ((basket dired-basket) &key)
  (setf (dired-basket-seen basket) (dired-basket-files basket))
  (watch-buffers (lambda ()
                   (let ((files (dired-basket-files basket)))
                     (unless (equal files (dired-basket-seen basket))
                       (setf (dired-basket-seen basket) files)
                       (notify-basket basket))))))
