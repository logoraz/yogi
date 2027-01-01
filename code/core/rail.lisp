(defpackage :yogi/core/rail
  (:use :cl)
  (:import-from :yogi/core/basket
                #:basket
                #:places-basket
                #:notify-basket
                #:watch-basket)
  (:import-from :yogi/core/context
                #:contexts)
  (:import-from :yogi/core/dired-basket
                #:dired-basket
                #:quick-access
                #:quick-access-members)
  (:import-from :yogi/core/search-basket
                #:search-basket)
  (:import-from :yogi/core/yogit
                #:yogit-basket)
  (:import-from :yogi/core/extensions-basket
                #:extensions-basket)
  (:import-from :yogi/core/scribe-basket
                #:scribe-basket-root
                #:entry-files-basket
                #:scribe-basket)
  (:import-from :yogi/core/buffers-basket
                #:buffers-basket
                #:sync-groups)
  (:export #:rail-entry
           #:rail-entry-name
           #:rail-entry-icon
           #:rail-entry-title
           #:rail-entry-basket
           #:make-rail-entries
           #:find-rail-basket)
  (:documentation "The rail of the sidebar: one entry for each view, with
the basket it shows, which is made for one window with the state of what it
shows."))

(in-package :yogi/core/rail)


;;; Code:

;;; The rail

(defstruct (rail-entry (:copier nil))
  "A view of the rail: its NAME, which the sidebar calls it by, its ICON,
its TITLE, for the tooltip, and the BASKET that it shows."
  (name "" :type string :read-only t)
  (icon "" :type string :read-only t)
  (title "" :type string :read-only t)
  (basket nil :read-only t))

(defun insert-before (member members new)
  "Return the list MEMBERS with NEW put in before MEMBER, or at the end
when MEMBER is not in it."
  (let ((place (position member members)))
    (if place
        (append (subseq members 0 place) (list new) (nthcdr place members))
        (append members (list new)))))

(defun make-rail-entries (places &key directory-function)
  "Return the views of the rail of one window, from the top down, as
RAIL-ENTRYs: the places, which are the baskets PLACES, nested, a search,
the buffers, Scribe, Yogit and the extensions. DIRECTORY-FUNCTION, a
function with no arguments, tells the search and Yogit what directory the
active pane is in when Scribe has no root."
  (let* ((scribe (make-instance 'scribe-basket))
         (contexts (or (find-if (lambda (basket) (typep basket 'contexts))
                                places)
                       (make-instance 'contexts)))
         (buffers (make-instance 'buffers-basket
                                 :root-function
                                 (lambda () (scribe-basket-root scribe))
                                 :contexts contexts)))
   (watch-basket scribe (lambda ()
                          (sync-groups buffers)
                          (notify-basket buffers)))
   (flet ((entry (name icon title basket)
           (make-rail-entry :name name :icon icon :title title
                            :basket basket)))
    (list (entry "places" "yogi-folder-symbolic" "Dired"
                 (make-instance
                  'places-basket
                  :title "Dired"
                  :members
                  (list (make-instance 'quick-access
                                       :owners (quick-access-members
                                                places))
                        (make-instance 'dired-basket
                                       :owners (list contexts)
                                       :contexts contexts
                                       :root-function
                                       (lambda ()
                                         (scribe-basket-root scribe))))))
          (entry "search" "yogi-search-symbolic" "Search"
                 (make-instance 'search-basket
                                :root-function
                                (lambda () (scribe-basket-root scribe))
                                :directory-function directory-function))
          (entry "buffers" "yogi-buffers-symbolic" "Buffers"
                 buffers)
          (entry "scribe" "yogi-lambda-symbolic" "Scribe" scribe)
          (entry "yogit" "yogi-branch-symbolic" "Yogit (Source Control)"
                 (make-instance
                  'yogit-basket
                  :directory-function
                  (lambda ()
                    (or (scribe-basket-root scribe)
                        (and directory-function
                             (funcall directory-function))))))
          (entry "extensions" "yogi-extensions-symbolic" "Extensions"
                 (make-instance 'extensions-basket))))))

(defun find-rail-basket (entries name)
  "Return the basket of the view called NAME in ENTRIES, or NIL."
  (let ((entry (find name entries :key #'rail-entry-name :test #'string=)))
    (and entry (rail-entry-basket entry))))
