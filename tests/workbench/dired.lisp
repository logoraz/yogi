(defpackage :yogi-tests/workbench/dired
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/files
                #:make-entry)
  (:import-from :yogi/core/keymap
                #:lookup-key)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane-said
                #:fake-pane-typed
                #:make-fake-pane)
  (:import-from :yogi/workbench/pane
                #:pane-peer
                #:pane-prompt)
  (:import-from :yogi/workbench/dired
                #:ask-make-directory
                #:commit-inline-edit
                #:describe-entries
                #:entry-icon-name
                #:entry-mtime-text
                #:entry-size-text
                #:result-text
                #:transfer-target)
  (:documentation "Tests for YOGI/WORKBENCH/DIRED, the parts that need no
display."))

(in-package :yogi-tests/workbench/dired)


(in-suite workbench-suite)


;;; Code:

(test describe-entries
  "One entry is called by name, more by how many there are."
  (let ((a (make-entry :name "a.txt" :path "/x/a.txt"))
        (b (make-entry :name "b.txt" :path "/x/b.txt")))
    (is (string= "a.txt" (describe-entries (list a))))
    (is (string= "2 items" (describe-entries (list a b))))))

(test result-text
  "The result says how many were done, and the first thing that failed."
  (is (string= "Copied 3 items" (result-text "Copied" '(1 2 3) '())))
  (is (string= "Copied 1 item" (result-text "Copied" '(1) '())))
  (is (string= "Moved 1 item; 2 failed, b.txt: Already exists"
               (result-text "Moved" '("/x/a.txt")
                            '(("/x/b.txt" . "Already exists")
                              ("/x/c.txt" . "No such file"))))))


;;; Listing

(test icon-names
  "Each kind of entry has an icon."
  (is (string= "folder-symbolic"
               (entry-icon-name (make-entry :name "d" :kind :directory))))
  (is (string= "text-x-generic-symbolic"
               (entry-icon-name (make-entry :name "f" :kind :file))))
  (is (string= "dialog-question-symbolic"
               (entry-icon-name (make-entry :name "o" :kind :other)))))

(test size-text
  "A directory shows no size."
  (is (string= "" (entry-size-text
                   (make-entry :name "d" :kind :directory :size 4096))))
  (is (string= "1.5 kB" (entry-size-text
                         (make-entry :name "f" :size 1500)))))

(test mtime-text
  "The time of a change is shown with minutes."
  (is (= 16 (length (entry-mtime-text
                     (make-entry :name "f" :mtime 3900000000))))))

(test without-inline-edit-the-bottom-asks
  "A window that cannot edit in the listing asks for a new name at the
bottom, with the directory to start."
  (let ((view (make-fake-pane :location "/tmp")))
    (ask-make-directory view)
    (is (not (null (pane-prompt view))))
    (is (string= "/tmp/" (fake-pane-typed view)))))

(test an-empty-inline-name-does-nothing
  "An empty name typed in the listing makes and renames nothing."
  (let ((view (make-fake-pane :location "/tmp")))
    (commit-inline-edit view :make-file nil "  ")
    (is (string= "Nothing made" (first (fake-pane-said view))))
    (commit-inline-edit view :make-directory nil "/tmp/")
    (is (string= "Nothing made" (first (fake-pane-said view))))))

(test transfers-go-to-the-other-pane-when-it-shows-another-place
  "With two panes that show different directories, entries go to the
other one without asking. With one pane, or two that show the same
directory, the place is asked."
  (let ((view (make-fake-pane :location "/tmp"))
        (other (make-fake-pane :location "/usr")))
    (is (null (transfer-target view)))
    (setf (pane-peer view) other
          (pane-peer other) view)
    (is (string= "/usr" (transfer-target view)))
    (is (string= "/tmp" (transfer-target other)))
    (setf (pane-peer other) nil
          (pane-peer view) (make-fake-pane :location "/tmp/"))
    (is (null (transfer-target view)))))

(test j-and-l-ask-where-to-move-and-copy
  "J and L move and copy to a place that is asked, and R and C go to the
other pane when it shows one."
  (is (eq :move-to (lookup-key :dired (list "j"))))
  (is (eq :copy-to (lookup-key :dired (list "l"))))
  (is (eq :move (lookup-key :dired (list "R"))))
  (is (eq :copy (lookup-key :dired (list "C")))))

(test c-n-and-c-f-are-for-rows-and-entries
  "C-n and C-p go by lines, which in a grid are rows, and C-f and C-b go
by entries, which in a grid are across a row."
  (is (eq :next-line (lookup-key :dired (list "C-n"))))
  (is (eq :previous-line (lookup-key :dired (list "C-p"))))
  (is (eq :next-entry (lookup-key :dired (list "C-f"))))
  (is (eq :first-entry (lookup-key :dired (list "M-<"))))
  (is (eq :last-entry (lookup-key :dired (list "M->"))))
  (is (eq :previous-entry (lookup-key :dired (list "C-b")))))

(test c-x-o-moves-the-focus-and-tab-goes-to-the-other-pane
  "C-x o goes round the sidebar and the panes, and Tab is still for the
other pane only."
  (is (eq :cycle-focus (lookup-key :frame (list "C-x" "o"))))
  (is (eq :other-pane (lookup-key :frame (list "Tab")))))

(test d-flags-and-x-executes
  "d flags an entry for deletion and x does what the flags ask, as in
Emacs dired."
  (is (eq :flag-delete (lookup-key :dired (list "d"))))
  (is (eq :execute-flags (lookup-key :dired (list "x")))))

(test s-is-the-prefix-of-the-sort-keys
  "S followed by n, r, m, d or a lists the directory by name, reversed,
by marks, by deletion flags or by moved and copied entries, and S S goes
between the two orders by name."
  (loop :for (key command) :in '(("s" :toggle-name-order)
                                 ("n" :sort-by-name)
                                 ("r" :sort-by-name-reverse)
                                 ("m" :sort-by-marks)
                                 ("d" :sort-by-flags)
                                 ("a" :sort-by-arrivals))
        :do (is (eq command (lookup-key :dired (list "s" key))))))
