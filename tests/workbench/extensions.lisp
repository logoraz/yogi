(defpackage :yogi-tests/workbench/extensions
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/extension
                #:*extensions*
                #:define-extension
                #:find-extension
                #:start-extension
                #:stop-extension)
  (:import-from :yogi/workbench/extensions
                #:extension-choices
                #:extension-line
                #:parse-extension-name)
  (:documentation "Tests for YOGI/WORKBENCH/EXTENSIONS."))

(in-package :yogi-tests/workbench/extensions)

;;; Code:

(in-suite workbench-suite)

(test one-line
  "A line says the name, whether it is on, where it comes from, the
version and the title."
  (let ((*extensions* '()))
    (define-extension :ext-line :title "Line" :version "1.2")
    (is (string= "ext-line       available core  1.2      Line"
                 (extension-line (find-extension :ext-line))))))

(test what-fits
  "Each command is offered the extensions it can be given."
  (let ((*extensions* '()))
    (define-extension :ext-one)
    (define-extension :ext-two)
    (start-extension :ext-two)
    (is (equal '(:ext-one) (extension-choices :enable)))
    (is (equal '(:ext-two) (extension-choices :disable)))
    (is (null (extension-choices :install)))
    (is (null (extension-choices :uninstall)))
    (stop-extension :ext-two)
    (is (equal '(:ext-one :ext-two) (extension-choices :enable)))))

(test typed-names
  "A name is read from what was typed, with or without a colon."
  (is (eq :terminal (parse-extension-name " Terminal ")))
  (is (eq :terminal (parse-extension-name ":terminal")))
  (is (null (parse-extension-name "  "))))
