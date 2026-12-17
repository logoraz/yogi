(defpackage :yogi/tests/core/custom
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/custom
                #:define-setting
                #:load-state
                #:reset-setting
                #:reset-settings
                #:save-state
                #:setting
                #:setting-default
                #:setting-kind
                #:setting-names
                #:state-file)
  (:documentation "Tests for YOGI/CORE/CUSTOM."))

(in-package :yogi/tests/core/custom)

;;; Code:

(in-suite core-suite)


;;; Code:

(define-setting :test-flag t
  :type 'boolean
  :documentation "A state setting for the tests.")

(define-setting :test-count 3
  :type '(integer 0 9)
  :documentation "Another state setting for the tests.")

(define-setting :test-choice :list
  :type '(member :list :grid)
  :kind :config
  :documentation "A setting of the user for the tests.")

(defun write-text (file text)
  "Write TEXT to FILE, replacing what was there."
  (with-open-file (out file :direction :output :if-exists :supersede)
    (write-string text out)))

(test setting-value
  "A setting is its default until it is set, and goes back when reset."
  (reset-settings)
  (is (eq t (setting :test-flag)))
  (is (eql 3 (setting-default :test-count)))
  (setf (setting :test-count) 7)
  (is (eql 7 (setting :test-count)))
  (is (eql 3 (reset-setting :test-count)))
  (is (eql 3 (setting :test-count))))

(test setting-checks
  "A value of the wrong type, or an unknown name, is an error."
  (signals error (setf (setting :test-count) 10))
  (signals error (setf (setting :test-flag) :yes))
  (signals error (setting :no-such-setting))
  (signals error (reset-setting :no-such-setting))
  (signals error (define-setting :test-bad 1 :type 'string)))

(test setting-names
  "The names come in the order of definition, and by kind."
  (let ((all (setting-names))
        (state (setting-names :state)))
    (is (< (position :test-flag all) (position :test-count all)))
    (is (member :test-flag state))
    (is (not (member :test-choice state)))
    (is (member :test-choice (setting-names :config)))
    (is (eq :config (setting-kind :test-choice)))))

(test reset-settings
  "Resetting a kind leaves the settings of the other kind as they are."
  (setf (setting :test-count) 5
        (setting :test-choice) :grid)
  (reset-settings :state)
  (is (eql 3 (setting :test-count)))
  (is (eq :grid (setting :test-choice)))
  (reset-settings)
  (is (eq :list (setting :test-choice))))

(test state-file
  "The state is kept under the state directory."
  (with-environment ("XDG_STATE_HOME" "/tmp/xdg-state")
    (is (string= "/tmp/xdg-state/yogi/state.sexp" (state-file)))))

(test state-round-trip
  "State that is saved comes back, and a setting of the user does not."
  (with-temp-tree (root '())
    (let ((file (tree-path root "yogi/state.sexp")))
      (reset-settings)
      (setf (setting :test-flag) nil
            (setting :test-count) 8
            (setting :test-choice) :grid)
      (save-state file)
      (reset-settings)
      (is (load-state file))
      (is (null (setting :test-flag)))
      (is (eql 8 (setting :test-count)))
      (is (eq :list (setting :test-choice)))
      (reset-settings))))

(test state-load-is-forgiving
  "A missing, damaged or foreign file changes nothing; bad values are
left out."
  (with-temp-tree (root '())
    (let ((file (tree-path root "state.sexp")))
      (reset-settings)
      (is (null (load-state file)))
      (write-text file "(:yogi-state :version 1 :settings (")
      (is (null (load-state file)))
      (write-text file "(:other :version 1)")
      (is (null (load-state file)))
      (write-text file (format nil "(:yogi-state :version 1 :settings~
 (:test-count 99 :test-flag nil :no-such-one 1 :test-choice :grid))"))
      (is (load-state file))
      (is (eql 3 (setting :test-count)))
      (is (null (setting :test-flag)))
      (is (eq :list (setting :test-choice)))
      (reset-settings))))
