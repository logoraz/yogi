(defpackage :yogi/workbench/yogit
  (:use :cl)
  (:import-from :yogi/core/basket
                #:notify-basket)
  (:import-from :yogi/core/keymap
                #:define-command)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/core/yogit
                #:initialize-repository
                #:repository-root
                #:yogit-basket-directory)
  (:import-from :yogi/workbench/window
                #:frame-rail
                #:say)
  (:export #:yogit-basket-of)
  (:documentation "The commands of Yogit, which is source control: what
the buttons of its view and of its page do. The work itself, which is git
being run and what it printed being read, is in YOGI/CORE/YOGIT."))

(in-package :yogi/workbench/yogit)

;;; Code:

(defun yogit-basket-of (frame)
  "Return the basket of Yogit of the window FRAME, or NIL."
  (find-rail-basket (frame-rail frame) "yogit"))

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
                    (say frame (format nil "Could not initialize: ~A"
                                       problem)))))))))
