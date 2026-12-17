(defpackage :yogi/tests/view/gtk/config
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:find-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:parse-keys)
  (:import-from :yogi/core/buffer
                #:make-text-buffer)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p
                #:buffer-mode
                #:mode-label)
  (:import-from :yogi/view/gtk/config
                #:config-file
                #:config-summary
                #:load-config)
  (:import-from :yogi/view/theme
                #:current-theme
                #:use-theme)
  (:documentation "Tests for YOGI/VIEW/GTK/CONFIG."))

(in-package :yogi/tests/view/gtk/config)

(in-suite view-suite)


;;; Code:

(defmacro with-config ((text) &body body)
  "Run BODY with a config file that holds TEXT, and put what it did to
the keys and the theme back afterwards, and drop the messages the
loader logged, so they do not show up in a running yogi."
  `(with-temp-tree (root (list (cons "yogi"
                                     (list (cons "config.lisp" ,text)))))
     (with-environment ("XDG_CONFIG_HOME" root)
       (unwind-protect (progn ,@body)
         (let ((messages (find-buffer "*messages*")))
           (when messages
             (unregister-buffer messages)))
         (use-theme :nord)
         (yogi/core/keymap:unbind-key :frame "s-j")
         (yogi/core/keymap:unbind-key :frame "s-k")
         (remhash :test-config yogi/view/theme::*themes*)))))

(test config-file-is-under-the-config-directory
  "The file is config.lisp in the directory of yogi."
  (with-temp-tree (root '())
    (with-environment ("XDG_CONFIG_HOME" root)
      (is (string= (tree-path root "yogi" "config.lisp")
                   (config-file))))))

(test no-config-file-is-no-problem
  "Without a file nothing is loaded, and nothing is said."
  (with-temp-tree (root '())
    (with-environment ("XDG_CONFIG_HOME" root)
      (is (equal '(nil nil) (multiple-value-list (load-config))))
      (is (null (config-summary nil '()))))))

(test config-binds-keys-and-chooses-a-theme
  "The file is read in YOGI-USER, where DEFINE-KEY and DEFINE-THEME are."
  (with-config ("(define-key \"s-j\" :split-pane)
(define-theme test-config :colors (:accent \"#123456\") :enable t)")
    (multiple-value-bind (loaded problems) (load-config)
      (is (eq t loaded))
      (is (null problems))
      (is (eq :split-pane (lookup-key :frame (parse-keys "s-j"))))
      (is (eq :test-config (current-theme)))
      (is (string= "Config loaded" (config-summary loaded problems))))))

(test config-error-stops-the-file-and-is-said
  "What came before an error stays, what follows is not read, and the
error is returned, not signalled."
  (with-config ("(define-key \"s-j\" :split-pane)
(define-key \"s-k\" :no-such-command)
(define-key \"s-m\" :split-pane)")
    (multiple-value-bind (loaded problems) (load-config)
      (is (eq t loaded))
      (is (= 1 (length problems)))
      (is (search "no-such-command" (string-downcase (first problems))))
      (is (eq :split-pane (lookup-key :frame (parse-keys "s-j"))))
      (is (null (lookup-key :frame (parse-keys "s-k"))))
      (is (null (lookup-key :frame (parse-keys "s-m"))))
      (is (search "Config: " (config-summary loaded problems))))))

(test config-warning-is-collected
  "A warning does not stop the file, and is one of the problems."
  (with-config ("(warn \"careful\")
(define-key \"s-j\" :split-pane)")
    (multiple-value-bind (loaded problems) (load-config)
      (declare (ignore loaded))
      (is (equal '("warning: careful") problems))
      (is (eq :split-pane (lookup-key :frame (parse-keys "s-j")))))))

(test config-that-cannot-be-read-is-a-problem
  "Text that is not Lisp is an error that is said."
  (with-config ("(define-key \"s-j\"")
    (multiple-value-bind (loaded problems) (load-config)
      (is (eq t loaded))
      (is (= 1 (length problems))))))

(test the-config-file-is-in-the-config-mode
  "The config file is in the Config mode, which is built on Lisp, and
another Lisp file is in the Lisp mode."
  (with-config ("")
    (let ((config (make-text-buffer (config-file))))
      (is (string= "Config" (mode-label (buffer-mode config))))
      (is (buffer-in-mode-p config :lisp))
      (is (buffer-in-mode-p config :config))
      (is (not (buffer-in-mode-p (make-text-buffer "/tmp/a.lisp")
                                 :config))))))
