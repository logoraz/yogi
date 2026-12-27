;;;; Print the map of the files of Yogi: for each file under code/, the
;;;; files it takes from and the files that take from it, read from its
;;;; first DEFPACKAGE form. A file nothing takes from is marked, as only the
;;;; roots of yogi.asd and the entry point should be.
;;;;
;;;;   sbcl --script scripts/file-map.lisp

(defpackage :yogi-file-map
  (:use :cl)
  (:documentation "Print the map of the files of Yogi."))

(in-package :yogi-file-map)

(defun code-directory ()
  "Return the code directory, next to the directory of this script."
  (merge-pathnames "../code/" (make-pathname :name nil :type nil
                                             :defaults *load-truename*)))

(defun package-form (file)
  "Return the first DEFPACKAGE form of FILE."
  (with-open-file (in file)
    (let ((*read-eval* nil)
          (*package* (find-package :cl-user)))
      (loop for form = (read in nil in)
            until (eq form in)
            when (and (consp form)
                      (string= "DEFPACKAGE" (symbol-name (first form))))
              return form))))

(defun takes-from (form)
  "Return the names of the packages of Yogi the package FORM takes from."
  (let ((names '()))
    (dolist (option (cddr form))
      (when (consp option)
        (let ((kind (symbol-name (first option))))
          (cond ((string= kind "IMPORT-FROM")
                 (push (second option) names))
                ((member kind '("USE" "MIX") :test #'string=)
                 (setf names (append (rest option) names)))))))
    (remove-duplicates
     (remove-if-not (lambda (name) (eql 0 (search "yogi" name)))
                    (mapcar (lambda (name) (string-downcase (string name)))
                            names))
     :test #'string=)))

(defun main ()
  "Print the map."
  (let* ((directory (code-directory))
         (entries '())
         (users (make-hash-table :test #'equal)))
    (dolist (file (directory (merge-pathnames "**/*.lisp" directory)))
      (let ((form (package-form file)))
        (when form
          (let ((name (string-downcase (string (second form))))
                (from (takes-from form)))
            (push (list name (enough-namestring file (truename directory))
                        from)
                  entries)
            (dolist (other from)
              (pushnew name (gethash other users) :test #'string=))))))
    (dolist (entry (sort entries #'string< :key #'first))
      (destructuring-bind (name path from) entry
        (format t "~A  (~A)~%" name path)
        (format t "  takes from: ~{~A~^ ~}~%" (sort (copy-list from)
                                                   #'string<))
        (let ((by (gethash name users)))
          (format t "  taken by:   ~:[NOTHING~;~:*~{~A~^ ~}~]~%"
                  (sort (copy-list by) #'string<)))))))

(main)
