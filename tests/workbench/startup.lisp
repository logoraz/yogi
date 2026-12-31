(defpackage :yogi-tests/workbench/startup
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:find-buffer
                #:make-text-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:parse-keys)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p
                #:buffer-mode
                #:mode-label)
  (:import-from :yogi/workbench/startup
                #:*long-place*
                #:commands-text-p
                #:config-file
                #:config-summary
                #:expand-query
                #:favorite-items
                #:favorite-text
                #:history-lanes
                #:load-config
                #:minibuffer-commands
                #:minibuffer-order
                #:minibuffer-query
                #:place-text)
  (:import-from :yogi/workbench/faces
                #:current-theme
                #:use-theme)
  (:import-from :yogi/core/files
                #:home-directory
                #:join-path)
  (:import-from :yogi/core/history
                #:history-outline
                #:make-history
                #:node-value
                #:step-back
                #:visit)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-ejectable-p
                #:basket-items
                #:make-item)
  (:documentation "Tests for YOGI/WORKBENCH/STARTUP."))

(in-package :yogi-tests/workbench/startup)


(in-suite workbench-suite)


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
         (use-theme :nord-graphite)
         (yogi/core/keymap:unbind-key :frame "s-j")
         (yogi/core/keymap:unbind-key :frame "s-k")
         (remhash :test-config yogi/workbench/faces::*themes*)))))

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

(test config-uses-an-extension
  "USE-EXTENSION is in YOGI-USER, so the config can switch an extension
on and give it a config of its own."
  (let ((yogi/core/extension:*extensions* '())
        (yogi/core/extension:*overrides* '()))
    (yogi/core/extension:define-extension :config-ext)
    (with-config ("(use-extension :config-ext
  :config (define-key \"s-j\" :split-pane))")
      (multiple-value-bind (loaded problems) (load-config)
        (is (eq t loaded))
        (is (null problems))
        (is (eq :enabled (yogi/core/extension:extension-status
                          (yogi/core/extension:find-extension
                           :config-ext))))
        (is (eq :split-pane (lookup-key :frame (parse-keys "s-j"))))
        (yogi/core/extension:stop-extension :config-ext)))))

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


;;; Lookup

(test place-text
  "A short place is written in full, a long one with ~ for the home
directory, and nothing else is changed."
  (let ((home (home-directory))
        (*long-place* 0))
    (is (string= "~" (place-text home)))
    (is (string= "~/Work/yogi" (place-text (join-path home "Work/yogi"))))
    (is (string= "/etc" (place-text "/etc")))
    (is (string= "/" (place-text "/")))
    (is (string= (concatenate 'string home "x")
                 (place-text (concatenate 'string home "x")))))
  (let ((*long-place* 1000)
        (path (join-path (home-directory) "Work/yogi")))
    (is (string= path (place-text path)))))

(test history-lanes
  "Places visited one after the other share a lane, and a branch taken
after going back is set in."
  (let ((history (make-history "/a")))
    (visit history "/b")
    (visit history "/c")
    (step-back history)
    (visit history "/d")
    (let* ((outline (history-outline history))
           (lanes (history-lanes outline)))
      (is (equal '(("/a" . 0) ("/b" . 0) ("/c" . 0) ("/d" . 1))
                 (mapcar (lambda (item)
                           (cons (node-value (cdr item))
                                 (gethash (cdr item) lanes)))
                         outline))))))

(test expand-query
  "A ~ at the start of the query is the home directory."
  (let ((home (home-directory)))
    (is (string= home (expand-query "~")))
    (is (string= (concatenate 'string home "/Work") (expand-query "~/Work")))
    (is (string= "~x" (expand-query "~x")))
    (is (string= "a~" (expand-query "a~")))))

(test palette-text
  "Text that starts with > asks for a command, and what follows asks for
which."
  (is (commands-text-p ">"))
  (is (commands-text-p ">mark"))
  (is (not (commands-text-p "")))
  (is (not (commands-text-p "/tmp>")))
  (is (string= "" (minibuffer-query ">")))
  (is (string= "split pane" (minibuffer-query ">  split pane "))))

(test palette-lists-commands-for-views-and-frames
  "The palette has the commands of views and frames, and none that keys
mean only while something is being done, or that a list of its own
takes."
  (let ((names (minibuffer-commands)))
    (is (member :split-pane names))
    (is (member :toggle-view-mode names))
    (is (not (member :complete-minibuffer names)))
    (is (not (member :cancel-prompt names)))
    (is (not (member :basket-next names)))
    (is (not (member :minibuffer-create names)))
    (is (equal names (sort (copy-list names) #'string<)))))

(test palette-order-puts-most-used-commands-first
  "Commands run most often come first, the later one first among equals,
and the others keep their order."
  (flet ((counts (&rest pairs)
           (lambda (name) (or (getf pairs name) 0))))
    (is (equal '(:a :c :b :d)
               (minibuffer-order '(:a :b :c :d) '(:c :b :a)
                              (counts :a 3 :b 1 :c 1))))
    (is (equal '(:c :a :b :d)
               (minibuffer-order '(:a :b :c :d) '(:c :a)
                              (counts :a 1 :c 1))))
    (is (equal '(:a :b) (minibuffer-order '(:a :b) '(:x) (counts :x 9))))
    (is (equal '(:a :b) (minibuffer-order '(:a :b) '() (counts))))))

(defclass fake-basket (basket)
  ((items :initarg :items :reader fake-items)
   (drive-p :initarg :drive-p :initform nil :reader fake-drive-p))
  (:documentation "A basket with fixed items, for tests."))

(defmethod basket-items ((basket fake-basket))
  (fake-items basket))

(defmethod basket-ejectable-p ((basket fake-basket))
  (fake-drive-p basket))

(test favorite-items-skip-drives
  "Favorites are the items of the baskets that are not drives."
  (let* ((home (make-item :name "Home" :path "/h" :icon "i"))
         (disk (make-item :name "Disk" :path "/d" :icon "i"))
         (baskets (list (make-instance 'fake-basket :items (list home))
                        (make-instance 'fake-basket :items (list disk)
                                                    :drive-p t))))
    (is (equal (list home) (favorite-items baskets)))))

(test favorite-text-has-name-and-path
  "A favorite is matched by its name and by its path."
  (is (string= "Home /h"
               (favorite-text (make-item :name "Home" :path "/h"
                                         :icon "i")))))
