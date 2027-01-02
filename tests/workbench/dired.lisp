(defpackage :yogi-tests/workbench/dired
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/files
                #:entry-path
                #:make-entry)
  (:import-from :yogi/core/dired
                #:directory-marks
                #:make-directory-buffer)
  (:import-from :yogi/core/keymap
                #:*command-name*
                #:lookup-key
                #:run-command)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane-said
                #:fake-pane-typed
                #:fake-pane
                #:make-fake-pane)
  (:import-from :yogi/workbench/pane
                #:entry-at-point
                #:pane-columns
                #:directory-buffers
                #:directory-owner
                #:drop-directory
                #:note-directory
                #:pane-directory
                #:pane-entries
                #:pane-list-location
                #:pane-mode
                #:pane-peer
                #:pane-prompt
                #:refresh-marks)
  (:import-from :yogi/workbench/buffer
                #:buffer-closable-p)
  (:import-from :yogi/workbench/dired
                #:ask-make-directory
                #:commit-inline-edit
                #:describe-entries
                #:entry-icon-name
                #:entry-mtime-text
                #:end-runs-for-operation
                #:entry-size-text
                #:follow-mark-run
                #:result-text
                #:start-mark-rectangle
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


;;; Marks that follow the point

(defclass marking-pane (fake-pane)
  ((place :initform 0 :accessor marking-pane-place)
   (columns :initform 1 :accessor marking-pane-columns))
  (:documentation "A fake pane with a point in a list of entries, and
how many entries it has across."))

(defmethod entry-at-point ((view marking-pane))
  (aref (pane-entries view) (marking-pane-place view)))

(defmethod pane-columns ((view marking-pane))
  (marking-pane-columns view))

(defmethod refresh-marks ((view marking-pane))
  nil)

(defun make-marking-pane (count &key (columns 1) (mode :list))
  "Return a fake pane that lists COUNT entries named 0, 1 and so on, with
COLUMNS across, shown as MODE."
  (let ((view (make-instance 'marking-pane
                             :directory (make-directory-buffer
                                         :location "/tmp")
                             :mode mode)))
    (setf (pane-entries view)
          (coerce (loop :for n :below count
                        :collect (make-entry
                                  :name (format nil "~D" n)
                                  :path (format nil "/locutus/~D" n)))
                  'vector)
          (pane-list-location view) "/tmp"
          (marking-pane-columns view) columns)
    view))

(defun move-to (view place)
  "Put the point of VIEW on PLACE, and let the marks follow."
  (setf (marking-pane-place view) place)
  (follow-mark-run view))

(defun marked-places (view)
  "Return the places of the entries of VIEW that are marked, in order."
  (loop :for entry :across (pane-entries view)
        :for place :from 0
        :when (member (entry-path entry)
                      (directory-marks (pane-directory view))
                      :test #'string=)
          :collect place))

(test c-space-marks-as-the-point-moves-until-an-operation
  "C-SPC marks the entry at the point, then each entry the point moves to,
going down or up, and goes on until an operation on the marks is run."
  (let ((view (make-marking-pane 6)))
    (setf (marking-pane-place view) 1)
    (run-command :mark-run view)
    (is (equal '(1) (marked-places view)))
    (move-to view 2)
    (move-to view 3)
    (move-to view 2)
    (move-to view 1)
    (move-to view 0)
    (is (equal '(0 1 2 3) (marked-places view)))
    (move-to view 5)
    (is (equal '(0 1 2 3 4 5) (marked-places view)))
    (let ((*command-name* :flag-delete))
      (end-runs-for-operation))
    (move-to view 3)
    (is (equal '(0 1 2 3 4 5) (marked-places view)))))

(test an-operation-ends-the-run
  "A command that works on the marks ends the run, and one that only
moves does not."
  (dolist (name '(:mark :flag-delete :unmark-all :trash :copy :move
                  :rename :delete :invert-marks))
    (let ((view (make-marking-pane 6)))
      (setf (marking-pane-place view) 1)
      (run-command :mark-run view)
      (let ((*command-name* name))
        (end-runs-for-operation))
      (move-to view 4)
      (is (equal '(1) (marked-places view)) "~S" name)))
  (let ((view (make-marking-pane 6)))
    (setf (marking-pane-place view) 1)
    (run-command :mark-run view)
    (let ((*command-name* :next-line))
      (end-runs-for-operation))
    (move-to view 3)
    (is (equal '(1 2 3) (marked-places view)))))

(test a-jump-marks-everything-between
  "After C-SPC, M-> marks from the entry to the last one, and M-< from it
to the first, as the region does."
  (let ((view (make-marking-pane 6)))
    (setf (marking-pane-place view) 2)
    (run-command :mark-run view)
    (move-to view 5)
    (is (equal '(2 3 4 5) (marked-places view)))
    (move-to view 0)
    (is (equal '(0 1 2 3 4 5) (marked-places view)))))

(test a-rectangle-marks-the-cells-between-where-it-began-and-the-point
  "C-x SPC in a grid marks the rectangle from the cell it began at to the
point, and it shrinks as the point comes back."
  (let ((view (make-marking-pane 8 :columns 3 :mode :grid)))
    (setf (marking-pane-place view) 1)
    (start-mark-rectangle view)
    (is (equal '(1) (marked-places view)))
    (move-to view 5)
    (is (equal '(1 2 4 5) (marked-places view)))
    (move-to view 3)
    (is (equal '(0 1 3 4) (marked-places view)))
    (move-to view 1)
    (is (equal '(1) (marked-places view)))))

(test a-rectangle-keeps-the-marks-there-were-before-it
  "The marks that were there before a rectangle was begun stay."
  (let ((view (make-marking-pane 6 :columns 3 :mode :grid)))
    (setf (marking-pane-place view) 5)
    (run-command :mark-run view)
    (run-command :mark-run view)
    (setf (marking-pane-place view) 0)
    (start-mark-rectangle view)
    (move-to view 1)
    (is (equal '(0 1 5) (marked-places view)))))

(test a-rectangle-needs-the-grid
  "In a list C-x SPC says so, and marks nothing."
  (let ((view (make-marking-pane 4)))
    (start-mark-rectangle view)
    (is (null (marked-places view)))
    (is (equal "Rectangle marks need the grid"
               (first (fake-pane-said view))))))

(test c-g-takes-the-marks-off-and-ends-the-run
  "C-g ends a run and unmarks everything, and with neither it gives the
key back."
  (is (eq :clear-marks (lookup-key :dired (list "C-g"))))
  (is (eq :mark-run (lookup-key :dired (list "C-SPC"))))
  (let ((view (make-marking-pane 4)))
    (is (not (run-command :clear-marks view)))
    (run-command :mark-run view)
    (move-to view 1)
    (move-to view 2)
    (is (equal '(0 1 2) (marked-places view)))
    (is (run-command :clear-marks view))
    (is (null (marked-places view)))
    (move-to view 3)
    (is (null (marked-places view)))))

(test a-pane-can-have-several-directory-buffers
  "A pane with a second directory buffer keeps both, in order, and
closes one to browse the one before it, and the last is never dropped."
  (let* ((view (make-fake-pane))
         (first (pane-directory view))
         (second (make-directory-buffer :location "/tmp")))
    (is (equal (list first) (directory-buffers view)))
    (is (not (buffer-closable-p first)))
    (note-directory view second)
    (setf (pane-directory view) second)
    (is (equal (list first second) (directory-buffers view)))
    (is (eq view (directory-owner second)))
    (is (buffer-closable-p second))
    (is (eq first (drop-directory view second)))
    (is (eq first (pane-directory view)))
    (is (equal (list first) (directory-buffers view)))
    (is (not (directory-owner second)))
    (is (eq first (drop-directory view first)))
    (is (equal (list first) (directory-buffers view)))))
