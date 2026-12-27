(defpackage :yogi-tests/workbench/dock
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/buffer
                #:the-messages-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:command-context
                #:command-keys)
  (:import-from :yogi/core/undo
                #:call-with-undo-log
                #:make-undo-log
                #:undo-log-run)
  (:import-from :yogi/workbench/dock
                #:*dock-tabs*
                #:*dock-watchers*
                #:define-dock-tab
                #:dock-tab-buffer-function
                #:dock-focused-p
                #:dock-tab-names
                #:focus-dock
                #:dock-tab-note
                #:dock-tab-title
                #:dock-visible-p
                #:find-dock-tab
                #:hide-dock
                #:remove-dock-tab
                #:show-dock)
  (:documentation "Tests for YOGI/WORKBENCH/DOCK."))

(in-package :yogi-tests/workbench/dock)

;;; Code:

(in-suite workbench-suite)

(test the-tabs-of-yogi
  "The dock has Output, Messages, MREPL and Terminal, in that order, and
Messages shows the messages."
  (is (equal '(:output :messages :mrepl :terminal)
             (dock-tab-names)))
  (is (string= "MREPL" (dock-tab-title (find-dock-tab :mrepl))))
  (is (eq (the-messages-buffer)
          (funcall (dock-tab-buffer-function
                    (find-dock-tab :messages)))))
  (is (stringp (dock-tab-note (find-dock-tab :terminal)))))

(test a-tab-is-added-and-goes
  "A tab is added at the end, and what the undo log keeps takes it off
again."
  (let ((*dock-tabs* *dock-tabs*)
        (*dock-watchers* '())
        (log (make-undo-log))
        (calls 0))
    (push (lambda () (incf calls)) *dock-watchers*)
    (call-with-undo-log
     log (lambda () (define-dock-tab :locutus "Locutus" :note "Here")))
    (is (eq :locutus (first (last (dock-tab-names)))))
    (is (= 1 calls))
    (undo-log-run log)
    (is (null (find-dock-tab :locutus)))
    (is (= 2 calls))))

(test a-tab-defined-again-keeps-its-place
  "A tab that has the name of one there is takes its place, and the undo
log puts the old one back."
  (let ((*dock-tabs* *dock-tabs*)
        (*dock-watchers* '())
        (log (make-undo-log))
        (names (dock-tab-names))
        (old (find-dock-tab :terminal)))
    (call-with-undo-log
     log (lambda () (define-dock-tab :terminal "Shell" :note "Ready")))
    (is (equal names (dock-tab-names)))
    (is (string= "Shell" (dock-tab-title (find-dock-tab :terminal))))
    (undo-log-run log)
    (is (eq old (find-dock-tab :terminal)))
    (is (equal names (dock-tab-names)))))

(test a-tab-is-taken-off
  "A tab is taken off, once, and the undo log puts the tabs back."
  (let ((*dock-tabs* *dock-tabs*)
        (*dock-watchers* '())
        (log (make-undo-log))
        (names (dock-tab-names)))
    (is (null (remove-dock-tab :nothing)))
    (call-with-undo-log log (lambda () (is (remove-dock-tab :mrepl))))
    (is (null (find-dock-tab :mrepl)))
    (is (null (remove-dock-tab :mrepl)))
    (undo-log-run log)
    (is (equal names (dock-tab-names)))))

(test the-settings
  "The dock starts hidden, on Output."
  (is (null (setting :dock-visible)))
  (is (= 240 (setting :dock-height)))
  (is (eq :output (setting :dock-tab))))

(test a-window-with-no-dock
  "What is not a window that draws a dock has none to show or hide."
  (is (null (dock-visible-p :frame)))
  (is (null (show-dock :frame :output)))
  (is (null (hide-dock :frame))))

(test the-command
  "The command that shows the dock is for the window, and has a key."
  (is (eq :frame (command-context :toggle-dock)))
  (is (equal "C-`" (command-keys :toggle-dock))))

(test focusing-the-dock
  "C-x l gives the focus to the dock, C-x o goes round, and a window with
no dock does not have the focus there."
  (is (equal "C-x l" (command-keys :focus-dock)))
  (is (equal "C-x o" (command-keys :cycle-focus)))
  (is (equal "C-x w" (command-keys :focus-pane))
  (is (equal "C-x b" (command-keys :focus-sidebar))))
  (is (null (dock-focused-p :frame)))
  (is (null (focus-dock :frame))))
