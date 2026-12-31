(defpackage :yogi/core/basket-buffer
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-keymap
                #:special-buffer)
  (:import-from :yogi/core/basket
                #:basket
                #:places-basket)
  (:import-from :yogi/core/yogit
                #:yogit-basket)
  (:import-from :yogi/core/buffers-basket
                #:buffers-basket)
  (:import-from :yogi/core/extensions-basket
                #:extensions-basket)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket)
  (:import-from :yogi/core/search-basket
                #:search-basket)
  (:export #:basket-buffer
           #:basket-buffer-basket
           #:places-basket-buffer
           #:scribe-basket-buffer
           #:buffers-basket-buffer
           #:yogit-basket-buffer
           #:extensions-basket-buffer
           #:search-basket-buffer
           #:basket-buffer-for)
  (:documentation "The special buffer of each basket: what the keys of
a basket work on while its list has the focus. Each kind of basket has a
class of its own, with a keymap of its own, and all of them inherit the
keys that every basket has from :BASKET, which inherits those of every
special buffer from :SPECIAL. What a key does is a method of a generic
for the class, so that a basket does what it means by Return, next or
leave without a key of its own."))

(in-package :yogi/core/basket-buffer)

;;; Code:

(defclass basket-buffer (special-buffer)
  ((basket :initarg :basket :reader basket-buffer-basket
           :documentation "The basket this buffer is of."))
  (:documentation "The special buffer of a basket, which the keys of the
basket work on. No pane shows it."))

(defmethod buffer-keymap ((buffer basket-buffer))
  :basket)

(defclass places-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of the places: favorites, drives,
bookmarks and contexts."))

(defclass scribe-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of the Scribe basket: the tree of
the project, its file buffers and the start."))

(defclass buffers-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of the list of the open buffers."))

(defclass yogit-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of Yogit: the changes and the
graph."))

(defclass extensions-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of the list of the extensions."))

(defclass search-basket-buffer (basket-buffer) ()
  (:documentation "The special buffer of what a search found."))

(defmethod buffer-keymap ((buffer places-basket-buffer))
  :places-basket)

(defmethod buffer-keymap ((buffer scribe-basket-buffer))
  :scribe-basket)

(defmethod buffer-keymap ((buffer buffers-basket-buffer))
  :buffers-basket)

(defmethod buffer-keymap ((buffer yogit-basket-buffer))
  :yogit-basket)

(defmethod buffer-keymap ((buffer extensions-basket-buffer))
  :extensions-basket)

(defmethod buffer-keymap ((buffer search-basket-buffer))
  :search-basket)

(defvar *basket-buffers* (make-hash-table :test #'eq :weakness :key)
  "The special buffer of each basket, by the basket.")

(defgeneric basket-buffer-class (basket)
  (:documentation "Return the name of the class of the special buffer of
BASKET.")
  (:method ((basket basket))
    'basket-buffer)
  (:method ((basket places-basket))
    'places-basket-buffer)
  (:method ((basket scribe-basket))
    'scribe-basket-buffer)
  (:method ((basket buffers-basket))
    'buffers-basket-buffer)
  (:method ((basket yogit-basket))
    'yogit-basket-buffer)
  (:method ((basket extensions-basket))
    'extensions-basket-buffer)
  (:method ((basket search-basket))
    'search-basket-buffer))

(defun basket-buffer-for (basket)
  "Return the special buffer of BASKET, which is made the first time it is
asked for."
  (or (gethash basket *basket-buffers*)
      (setf (gethash basket *basket-buffers*)
            (make-instance (basket-buffer-class basket)
                           :name (format nil "*~(~A~)*"
                                         (class-name (class-of basket)))
                           :basket basket))))
