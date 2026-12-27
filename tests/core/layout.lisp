(defpackage :yogi-tests/core/layout
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/layout
                #:ensure-yogi-directories
                #:extension-state-file
                #:extensions-directory
                #:log-directory
                #:yogi-directories)
  (:documentation "Tests for YOGI/CORE/LAYOUT."))

(in-package :yogi-tests/core/layout)

;;; Code:

(in-suite core-suite)

(defmacro with-homes ((root) &body body)
  "Run BODY with the four XDG variables pointing under ROOT, a new
directory that holds a config directory and nothing else."
  `(with-temp-tree (,root '(("config" . ())))
     (with-environment ("XDG_CONFIG_HOME" (tree-path ,root "config"))
       (with-environment ("XDG_DATA_HOME" (tree-path ,root "data"))
         (with-environment ("XDG_STATE_HOME" (tree-path ,root "state"))
           (with-environment ("XDG_CACHE_HOME" (tree-path ,root "cache"))
             ,@body))))))

(defun directory-there-p (path)
  "True when PATH is a directory that exists."
  (and (probe-file (concatenate 'string path "/")) t))

(test places
  "Each kind of file has a place under the directory it belongs to."
  (with-homes (root)
    (is (string= (tree-path root "data" "yogi" "extensions")
                 (extensions-directory)))
    (is (string= (tree-path root "state" "yogi" "logs")
                 (log-directory)))
    (is (string= (tree-path root "state" "yogi" "extensions.sexp")
                 (extension-state-file)))))

(test directories-are-made
  "The directories are made, once, and the config directory is not
touched."
  (with-homes (root)
    (is (null (ensure-yogi-directories)))
    (dolist (directory (yogi-directories))
      (is (directory-there-p directory)))
    (is (null (ensure-yogi-directories)))
    (is (null (directory (concatenate 'string (tree-path root "config")
                                      "/*.*"))))
    (is (not (directory-there-p (tree-path root "config" "yogi"))))))

(test directories-that-fail
  "A directory that cannot be made is reported, and the others are made."
  (with-temp-tree (root '(("config" . ()) ("blocker" . "a file")))
    (with-environment ("XDG_DATA_HOME" (tree-path root "blocker"))
      (with-environment ("XDG_STATE_HOME" (tree-path root "state"))
        (with-environment ("XDG_CACHE_HOME" (tree-path root "cache"))
          (let ((failed (ensure-yogi-directories)))
            (is (< 0 (length failed)))
            (is (directory-there-p (log-directory)))
            (is (directory-there-p (tree-path root "cache" "yogi")))))))))
