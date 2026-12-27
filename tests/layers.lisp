(defpackage :yogi-tests/layers
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:documentation "Tests for the layers of Yogi: with the system built from
the packages, what a file may import is only kept by these."))

(in-package :yogi-tests/layers)

(in-suite core-suite)

(defparameter *toolkit-packages*
  '("GTK" "GDK" "ADW" "GIO" "GLIB" "GOBJECT" "PANGO" "CAIRO")
  "Packages of the toolkit, which only the files of the window may use.")

(defparameter *special-packages*
  '(("yogi" . "yogi.lisp")
    ("yogi-agent" . "agent/agent.lisp")
    ("yogi-user" . "workbench/user.lisp"))
  "Packages that are not named by the path of their file, with the path.")

(defun code-directory ()
  "Return the directory of the code of Yogi."
  (merge-pathnames "code/" (asdf:system-source-directory "yogi")))

(defun code-files ()
  "Return the files of the code of Yogi."
  (directory (merge-pathnames "**/*.lisp" (code-directory))))

(defun relative-name (file)
  "Return the path of FILE under the code directory, with its type."
  (namestring (uiop:enough-pathname file (code-directory))))

(defun package-form (file)
  "Return the first DEFPACKAGE form of FILE."
  (with-open-file (in file)
    (let ((*read-eval* nil)
          (*package* (find-package :cl-user)))
      (loop for form = (read in nil in)
            until (eq form in)
            when (and (consp form)
                      (member (symbol-name (first form))
                              '("DEFPACKAGE" "DEFINE-PACKAGE")
                              :test #'string=))
              return form))))

(defun option-arguments (form name)
  "Return the arguments of every option NAME of the package FORM."
  (loop for option in (cddr form)
        when (and (consp option) (string= name (symbol-name (first option))))
          append (rest option)))

(defun package-name-of (form)
  "Return the name of the package FORM defines, in lower case."
  (string-downcase (string (second form))))

(defun imported-packages (form)
  "Return the names of the packages the package FORM takes from."
  (mapcar #'string-upcase
          (append (option-arguments form "USE")
                  (option-arguments form "MIX")
                  (mapcar (lambda (option)
                            (if (consp option) (first option) option))
                          (option-arguments form "IMPORT-FROM"))
                  (mapcar #'second
                          (option-arguments form "LOCAL-NICKNAMES")))))

(defun layer (file)
  "Return the layer of FILE: :CORE, :WORKBENCH, :LIBRARY, :AGENT, :UI or
:ROOT."
  (let ((name (relative-name file)))
    (cond ((uiop:string-prefix-p "core/" name) :core)
          ((uiop:string-prefix-p "workbench/" name) :workbench)
          ((uiop:string-prefix-p "library/" name) :library)
          ((uiop:string-prefix-p "agent/" name) :agent)
          ((uiop:string-prefix-p "ui/" name) :ui)
          (t :root))))

(defun expected-package (file)
  "Return the name the package of FILE has to have."
  (let ((name (relative-name file)))
    (or (car (rassoc name *special-packages* :test #'string=))
        (concatenate 'string "yogi/" (subseq name 0 (- (length name) 5))))))

(defun imports-of (file)
  "Return the packages the first package form of FILE takes from."
  (imported-packages (package-form file)))

(defun offenders (layers forbidden)
  "Return the pairs of a file in LAYERS and a package it takes from that
FORBIDDEN, a function of the name of a package, tells."
  (loop for file in (code-files)
        when (member (layer file) layers)
          append (loop for package in (imports-of file)
                       when (funcall forbidden package)
                         collect (list (relative-name file) package))))

(defun toolkit-package-p (name)
  "Tell if the package NAME belongs to the toolkit or to the window."
  (or (member name *toolkit-packages* :test #'string=)
      (uiop:string-prefix-p "YOGI/UI/" name)))

(test every-file-has-a-package-named-by-its-path
  (is (null (loop for file in (code-files)
                  for form = (package-form file)
                  unless (and form
                              (string= (expected-package file)
                                       (package-name-of form)))
                    collect (relative-name file)))))

(test no-file-outside-the-window-takes-from-the-toolkit
  (is (null (offenders '(:core :workbench :library :agent)
                       #'toolkit-package-p))))

(test no-file-outside-the-window-names-the-toolkit
  (is (null (loop for file in (code-files)
                  when (member (layer file)
                               '(:core :workbench :library :agent))
                    append (with-open-file (in file)
                             (loop for line = (read-line in nil)
                                   while line
                                   when (search "gtk:" line :test #'char-equal)
                                     collect (relative-name file)))))))

(test the-core-takes-nothing-from-the-workbench
  (is (null (offenders '(:core)
                       (lambda (name)
                         (uiop:string-prefix-p "YOGI/WORKBENCH/" name))))))

(test every-package-of-the-code-is-loaded
  (is (null (loop for file in (code-files)
                  unless (find-package
                             (string-upcase (expected-package file)))
                    collect (relative-name file)))))
