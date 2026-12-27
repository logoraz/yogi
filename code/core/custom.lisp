(defpackage :yogi/core/custom
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/undo
                #:record-undo)
  (:import-from :yogi/core/files
                #:state-directory)
  (:export #:define-setting
           #:setting
           #:check-setting
           #:reset-setting
           #:reset-settings
           #:setting-names
           #:setting-default
           #:setting-documentation
           #:setting-kind
           #:state-file
           #:save-state
           #:load-state
           #:customs-file
           #:customize
           #:load-customs
           #:reset-customs
           #:save-customs)
  (:documentation "Everything that can be set, in one place.

A setting has a name, a default, a type and a kind. The kind says who
changes it. A :STATE setting is how yogi was left, such as whether the
sidebar is shown, and yogi keeps it from one run to the next in the file
that STATE-FILE names. A :CONFIG setting is the user's to choose, and is
not written by yogi; the file of the user is to read those, later.

Each part of yogi defines the settings it has with DEFINE-SETTING, and
asks for them with SETTING, so that what a settings page can show, and
reset, is whatever has been defined."))

(in-package :yogi/core/custom)

;;; Code:

(defstruct (definition (:copier nil))
  "What is known of one setting: its NAME, a keyword, its DEFAULT, the
TYPE its value has, its KIND, :STATE or :CONFIG, and a DOCUMENTATION
that says what it is for."
  (name nil :read-only t)
  (default nil :read-only t)
  (type t :read-only t)
  (kind :state :read-only t)
  (documentation "" :read-only t))

(defvar *definitions* (make-hash-table :test #'eq)
  "The definitions of the settings, by name.")

(defvar *names* '()
  "The names of the settings, in the order they were first defined.")

(defvar *values* (make-hash-table :test #'eq)
  "The values that differ from the default, by name.")

(defun define-setting (name default &key (type t) (kind :state)
                                      (documentation ""))
  "Define the setting NAME, a keyword, with DEFAULT as its value until it
is set. TYPE is a type specifier that every value must have, and KIND is
:STATE or :CONFIG. Defining a name again replaces its definition and
keeps its value. Return NAME."
  (check-type name keyword)
  (check-type kind (member :state :config))
  (unless (typep default type)
    (error "The default ~S of ~S is not of type ~S." default name type))
  (let ((old (gethash name *definitions*)))
    (record-undo (lambda ()
                   (cond (old
                          (setf (gethash name *definitions*) old))
                         (t
                          (remhash name *definitions*)
                          (remhash name *values*)
                          (setf *names* (remove name *names*)))))))
  (unless (gethash name *definitions*)
    (setf *names* (append *names* (list name))))
  (setf (gethash name *definitions*)
        (make-definition :name name :default default :type type
                         :kind kind :documentation documentation))
  name)

(defun find-definition (name)
  "Return the definition of the setting NAME. Signal an error when there
is no such setting."
  (or (gethash name *definitions*)
      (error "No setting is called ~S." name)))

(defun setting (name)
  "Return the value of the setting NAME, which is its default until it is
set. Signal an error when there is no such setting."
  (let ((definition (find-definition name)))
    (multiple-value-bind (value found) (gethash name *values*)
      (if found
          value
          (definition-default definition)))))

(defun check-setting (name value)
  "Return VALUE when it is a value the setting NAME can have. Signal an
error when there is no such setting, or VALUE is not of its type."
  (let ((definition (find-definition name)))
    (unless (typep value (definition-type definition))
      (error "~S is not a value of the setting ~S, which is of type ~S."
             value name (definition-type definition)))
    value))

(defun (setf setting) (value name)
  "Set the setting NAME to VALUE. Signal an error when there is no such
setting, or VALUE is not of its type."
  (check-setting name value)
  (setf (gethash name *values*) value))

(defun setting-default (name)
  "Return the default of the setting NAME."
  (definition-default (find-definition name)))

(defun setting-documentation (name)
  "Return what the setting NAME is for, as text."
  (definition-documentation (find-definition name)))

(defun setting-kind (name)
  "Return the kind of the setting NAME, :STATE or :CONFIG."
  (definition-kind (find-definition name)))

(defun setting-names (&optional kind)
  "Return the names of the settings, in the order they were defined, or
only those of KIND, :STATE or :CONFIG, when it is given."
  (remove-if-not (lambda (name)
                   (or (null kind) (eq kind (setting-kind name))))
                 *names*))

(defun reset-setting (name)
  "Put the setting NAME back to its default, and return the default."
  (find-definition name)
  (remhash name *values*)
  (setting name))

(defun reset-settings (&optional kind)
  "Put every setting back to its default, or only those of KIND, :STATE
or :CONFIG, when it is given."
  (dolist (name (setting-names kind))
    (remhash name *values*)))


;;; The File

(defun state-file ()
  "Return the name of the file that holds the state."
  (concatenate 'string (state-directory) "/state.sexp"))

(defun save-state (&optional (file (state-file)))
  "Write the :STATE settings to FILE, making the directory if need be.
The old file stays whole until the new one is complete. Return FILE."
  (let ((part (concatenate 'string file ".part")))
    (ensure-directories-exist (sb-ext:parse-native-namestring file))
    (with-open-file (out (sb-ext:parse-native-namestring part)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (with-standard-io-syntax
        (setf *print-readably* nil)
        (format out "(:yogi-state~% :version 1~% :settings (")
        (let ((first t))
          (dolist (name (setting-names :state))
            (format out "~:[~%             ~;~]~S ~S"
                    first name (setting name))
            (setf first nil)))
        (format out "))~%")))
    (psx:rename part file))
  file)

(defun load-state (&optional (file (state-file)))
  "Set the :STATE settings from FILE, and return true. Return NIL, and
leave every setting as it was, when there is no such file or it holds no
state. A value that does not suit its setting, or a setting that is not
defined, is left out, so a bad file never keeps yogi from starting."
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring file)
                          :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (let ((data (with-standard-io-syntax
                        (let ((*read-eval* nil))
                          (read in)))))
            (unless (and (consp data)
                         (eq (first data) :yogi-state)
                         (eql (getf (rest data) :version) 1))
              (error "Not a state."))
            (loop :for (name value) :on (getf (rest data) :settings)
                    :by #'cddr
                  :do (let ((definition (gethash name *definitions*)))
                        (when (and definition
                                   (eq (definition-kind definition)
                                       :state)
                                   (typep value (definition-type
                                                 definition)))
                          (setf (gethash name *values*) value))))
            t)))
    (error () nil)))


;;; The Settings Chosen in the Window

(defvar *customs* '()
  "What was chosen in the window, as a list of a name of a setting and its
value, each after the other, which is what the file of the customs holds.
It is kept apart from the values of the settings, since the config of the
user is read after the customs and its values win, and must not be written
as if they had been chosen.")

(defun customs-file ()
  "Return the name of the file that holds the settings chosen in the
window, which is under the state directory."
  (concatenate 'string (state-directory) "/customs.sexp"))

(defun save-customs (&optional (file (customs-file)))
  "Write the settings that were chosen in the window to FILE, making the
directory if need be. The old file stays whole until the new one is
complete. Return FILE."
  (let ((part (concatenate 'string file ".part")))
    (ensure-directories-exist (sb-ext:parse-native-namestring file))
    (with-open-file (out (sb-ext:parse-native-namestring part)
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
      (with-standard-io-syntax
        (setf *print-readably* nil)
        (format out "(:yogi-customs~% :version 1~% :settings (")
        (loop :for (name value) :on *customs* :by #'cddr
              :for first := t :then nil
              :do (format out "~:[~%             ~;~]~S ~S"
                          first name value))
        (format out "))~%")))
    (psx:rename part file))
  file)

(defun customize (name value &optional (file (customs-file)))
  "Set the setting NAME to VALUE, as it is chosen in the window, and keep
it in FILE, the file of the customs, so that it is set when yogi starts
again. Signal an error, and change nothing, when there is no such setting
or VALUE is not of its type. Return VALUE."
  (check-setting name value)
  (setf (setting name) value)
  (setf (getf *customs* name) value)
  (save-customs file)
  value)

(defun reset-customs ()
  "Forget what was chosen in the window, without changing the file."
  (setf *customs* '()))

(defun load-customs (&optional (file (customs-file)))
  "Set the settings from FILE, the file of the customs, and return true.
Return NIL, and change nothing, when there is no such file or it holds no
customs. A value that does not suit its setting, or a setting that is not
defined, is left out, so a bad file never keeps yogi from starting. The
config of the user is read after this, and wins."
  (handler-case
      (with-open-file (in (sb-ext:parse-native-namestring file)
                          :external-format :utf-8 :if-does-not-exist nil)
        (when in
          (let ((data (with-standard-io-syntax
                        (let ((*read-eval* nil))
                          (read in)))))
            (unless (and (consp data)
                         (eq (first data) :yogi-customs)
                         (eql (getf (rest data) :version) 1))
              (error "Not customs."))
            (reset-customs)
            (loop :for (name value) :on (getf (rest data) :settings)
                    :by #'cddr
                  :do (let ((definition (gethash name *definitions*)))
                        (when (and definition
                                   (typep value (definition-type
                                                 definition)))
                          (setf (setting name) value
                                (getf *customs* name) value))))
            t)))
    (error () nil)))
