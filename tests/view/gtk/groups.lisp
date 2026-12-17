(defpackage :yogi/tests/view/gtk/groups
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/buffer
                #:make-directory-buffer
                #:make-messages-buffer
                #:make-search-buffer
                #:make-text-buffer
                #:the-welcome-buffer)
  (:import-from :yogi/core/keymap
                #:lookup-key)
  (:import-from :yogi/view/gtk/buffer-view
                #:buffer-group)
  (:import-from :yogi/view/gtk/shelf-view)
  (:documentation "Tests for the groups of the rail, in
YOGI/VIEW/GTK/BUFFER-VIEW."))

(in-package :yogi/tests/view/gtk/groups)

(in-suite view-suite)


;;; Code:

(test buffers-belong-to-the-group-of-their-kind
  "A directory is Favorites, a text, the messages and the welcome page
are Project, a search is Search, and a pane with no buffer shows its
directory, so it is Favorites."
  (is (string= "favorites" (buffer-group nil)))
  (is (string= "favorites"
               (buffer-group (make-directory-buffer "d" nil))))
  (is (string= "project"
               (buffer-group (make-text-buffer "/tmp/a.lisp"))))
  (is (string= "project" (buffer-group (make-messages-buffer))))
  (is (string= "project" (buffer-group (the-welcome-buffer))))
  (is (string= "search"
               (buffer-group (make-search-buffer "/tmp")))))

(test shelf-lists-have-emacs-keys
  "n and C-n go down a list of the sidebar, p and C-p go up, and Escape
and C-g leave it."
  (loop :for (keys command) :in '(("n" :shelf-next) ("C-n" :shelf-next)
                                  ("p" :shelf-previous)
                                  ("C-p" :shelf-previous)
                                  ("Escape" :shelf-leave)
                                  ("C-g" :shelf-leave))
        :do (is (eq command (lookup-key :shelf-list (list keys))))))
