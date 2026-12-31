(defpackage :yogi-tests/workbench/landing
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-events
                #:make-fake-pane)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-entries
                #:buffer-kind
                #:make-text-buffer
                #:register-buffer
                #:the-messages-buffer
                #:the-scratch-buffer
                #:the-scribe-buffer
                #:the-buffers-buffer
                #:the-extensions-buffer
                #:the-search-buffer
                #:the-yogit-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:run-command)
  (:import-from :yogi/core/rail
                #:find-rail-basket
                #:make-rail-entries)
  (:import-from :yogi/workbench/buffer
                #:close-text-buffer
                #:show-buffer)
  (:import-from :yogi/workbench/landing
                #:enter-rail-view
                #:rail-view-of
                #:step-rail)
  (:import-from :yogi/workbench/pane
                #:pane-frame
                #:pane-back
                #:pane-buffer
                #:pane-directory)
  (:import-from :yogi/workbench/frame
                #:frame
                #:close-view
                #:rail-current
                #:rail-focus
                #:rail-show
                #:split-frame
                #:swap-views
                #:frame-active
                #:frame-rail
                #:frame-views)
  (:import-from :yogi/core/scribe-basket
                #:set-project-root
                #:scribe-basket-root)
  (:import-from :yogi/core/projects
                #:pinned-projects)
  (:documentation "Tests for YOGI/WORKBENCH/LANDING."))

(in-package :yogi-tests/workbench/landing)

;;; Code:

(in-suite workbench-suite)

(defclass fake-frame (frame)
  ((current :initarg :current :initform nil :accessor fake-frame-current)
   (shown :initform nil :accessor fake-frame-shown))
  (:documentation "A frame whose sidebar is a name, with no widgets."))

(defmethod rail-current ((frame fake-frame))
  (fake-frame-current frame))

(defmethod rail-show ((frame fake-frame) name)
  (setf (fake-frame-shown frame) name)
  t)

(defmethod rail-focus ((frame fake-frame) name)
  (declare (ignore name))
  t)

(defclass landing-pane (fake-pane) ()
  (:documentation "A fake pane that keeps the buffer it is shown."))

(defmethod show-buffer ((view landing-pane) buffer &key focus)
  (declare (ignore focus))
  (setf (pane-buffer view) buffer))

(defun frame-on (buffer)
  "Return a fake frame whose active pane browses a directory and shows
BUFFER, or the directory when BUFFER is NIL."
  (let* ((directory (make-directory-buffer :location "/tmp"))
         (pane (make-instance 'landing-pane :directory directory
                                            :buffer (or buffer directory)))
         (frame (make-instance 'fake-frame)))
    (setf (frame-active frame) pane
          (frame-rail frame) (make-rail-entries '()))
    frame))

(defun rail-stepped (current step)
  "Return the view that STEP views from CURRENT, the view the sidebar
shows, is shown on a fake frame."
  (let ((frame (frame-on nil)))
    (setf (fake-frame-current frame) current)
    (step-rail frame step)
    (fake-frame-shown frame)))

(test the-rail-goes-round
  "A step along the rail goes to the next view, round the ends, and from
no view it goes to the first one forward and the last one back."
  (is (equal "buffers" (rail-stepped "search" 1)))
  (is (equal "search" (rail-stepped "buffers" -1)))
  (is (equal "places" (rail-stepped "extensions" 1)))
  (is (equal "extensions" (rail-stepped "places" -1)))
  (is (equal "places" (rail-stepped nil 1)))
  (is (equal "extensions" (rail-stepped nil -1))))

(test the-rail-has-keys
  "C-x v and a letter jump to a view of the rail, and C-Tab and C-S-Tab
go round it."
  (loop :for (keys command)
          :in '((("C-x" "v" "d") :jump-places)
                (("C-x" "v" "s") :jump-search)
                (("C-x" "v" "b") :jump-buffers)
                (("C-x" "v" "p") :jump-scribe)
                (("C-x" "v" "g") :jump-yogit)
                (("C-x" "v" "e") :jump-extensions)
                (("C-x" "v" "v") :show-view-page)
                (("C-Tab") :next-rail-view)
                (("C-S-Tab") :previous-rail-view))
        :do (is (eq command (lookup-key :frame keys)))))

(test views-own-their-buffers
  "A directory goes with Dired, the page of Search with Search, the page
of Buffers with Buffers, the Scribe page and the scratch buffer with
Scribe, and a file or the messages with no view."
  (is (equal "places" (rail-view-of (pane-directory (make-fake-pane)))))
  (is (equal "search" (rail-view-of (the-search-buffer))))
  (is (equal "buffers" (rail-view-of (the-buffers-buffer))))
  (is (null (rail-view-of (the-messages-buffer))))
  (is (equal "scribe" (rail-view-of (the-scribe-buffer))))
  (is (equal "scribe" (rail-view-of (the-scratch-buffer))))
  (is (equal "yogit" (rail-view-of (the-yogit-buffer))))
  (is (equal "extensions" (rail-view-of (the-extensions-buffer))))
  (is (null (rail-view-of (make-text-buffer "/nonexistent/locutus.txt")))))

(defun entered-page (buffer name)
  "Return what the active pane shows after the page of the view NAME is
asked for, when it showed BUFFER, or its directory when BUFFER is NIL."
  (let ((frame (frame-on buffer)))
    (enter-rail-view frame name :page t)
    (pane-buffer (frame-active frame))))

(defun entered (buffer name)
  "Return what the active pane shows after the view NAME is entered,
when it showed BUFFER, or its directory when BUFFER is NIL."
  (let ((frame (frame-on buffer)))
    (enter-rail-view frame name)
    (pane-buffer (frame-active frame))))

(test the-page-of-a-view-is-shown-over-a-file
  "The page of a view is shown in the pane whatever it shows, which is
kept for the view that was left."
  (let ((file (make-text-buffer "/nonexistent/locutus.txt")))
    (is (eq (the-extensions-buffer) (entered-page file "extensions")))
    (is (eq (the-search-buffer) (entered-page file "search")))
    (is (eq (the-scribe-buffer) (entered-page file "scribe")))))

(test entering-a-view-shows-its-landing-buffer
  "A pane on a buffer that a view owns shows the landing buffer of the
view that is entered, and the directory for Dired."
  (is (eq (the-scribe-buffer) (entered nil "scribe")))
  (is (eq (the-yogit-buffer) (entered nil "yogit")))
  (is (eq (the-extensions-buffer) (entered nil "extensions")))
  (is (eq (the-buffers-buffer) (entered nil "buffers")))
  (is (eq (the-search-buffer) (entered nil "search")))
  (is (eq (the-buffers-buffer) (entered (the-scribe-buffer) "buffers")))
  (let ((frame (frame-on (the-scribe-buffer))))
    (enter-rail-view frame "places")
    (is (eq (pane-directory (frame-active frame))
            (pane-buffer (frame-active frame))))))

(test entering-a-view-leaves-a-file-to-the-view-it-is-of
  "A file does not follow to the views that are entered: each shows its
landing buffer, and the file is brought back by the view it was shown in."
  (let* ((file (make-text-buffer "/nonexistent/locutus.txt"))
         (*buffers* (list file)))
    (dolist (name '("search" "buffers" "scribe" "yogit" "extensions"))
      (is (not (eq file (entered file name)))))
    (let ((frame (frame-on file)))
      (enter-rail-view frame "scribe")
      (is (not (eq file (pane-buffer (frame-active frame)))))
      (enter-rail-view frame "places")
      (is (eq file (pane-buffer (frame-active frame)))))))

(test entering-dired-replaces-a-file
  "Dired shows its directory over a file that is edited."
  (let* ((file (make-text-buffer "/nonexistent/locutus.txt"))
         (frame (frame-on file)))
    (enter-rail-view frame "places")
    (is (eq (pane-directory (frame-active frame))
            (pane-buffer (frame-active frame))))))

(test scribe-lands-on-the-scratch-buffer-when-its-page-is-off
  "With the setting :SHOW-SCRIBE-PAGE off, entering Scribe shows the scratch
buffer."
  (let ((old (setting :show-scribe-page)))
    (unwind-protect
         (progn
           (setf (setting :show-scribe-page) nil)
           (is (eq (the-scratch-buffer) (entered nil "scribe"))))
      (setf (setting :show-scribe-page) old))))

(test a-view-remembers-the-file-it-showed
  "A view brings back the file it showed when it was left, while it is
open, and its landing buffer when none was, or it was closed; and a view
that showed none has none to bring back."
  (let* ((one (make-text-buffer "/nonexistent/locutus.txt"))
         (two (make-text-buffer "/nonexistent/borg.txt"))
         (*buffers* (list one two))
         (frame (frame-on nil))
         (view (frame-active frame)))
    (enter-rail-view frame "scribe")
    (is (eq (the-scribe-buffer) (pane-buffer view)))
    (setf (pane-buffer view) one)
    (enter-rail-view frame "yogit")
    (is (eq (the-yogit-buffer) (pane-buffer view)))
    (setf (pane-buffer view) two)
    (enter-rail-view frame "scribe")
    (is (eq one (pane-buffer view)))
    (enter-rail-view frame "yogit")
    (is (eq two (pane-buffer view)))
    (enter-rail-view frame "scribe")
    (setf *buffers* (list two))
    (enter-rail-view frame "yogit")
    (enter-rail-view frame "scribe")
    (is (eq (the-scribe-buffer) (pane-buffer view)))))

(test a-file-shown-by-a-view-is-in-its-stack
  "A file shown while a view is entered is noted for that view, and not
for the view that was left."
  (let* ((one (make-text-buffer "/nonexistent/locutus.txt"))
         (*buffers* (list one))
         (frame (frame-on nil))
         (view (frame-active frame)))
    (setf (pane-frame view) frame)
    (enter-rail-view frame "scribe")
    (show-buffer view one)
    (is (equal '("scribe") (buffer-entries one)))
    (enter-rail-view frame "places")
    (enter-rail-view frame "scribe")
    (is (eq one (pane-buffer view)))
    (is (equal '("scribe") (buffer-entries one)))))

(test closing-a-file-does-not-go-back-to-a-page-of-another-view
  "A file opened in Dired, then left for a page of another view and come
back to, is closed back to the directory, not to that page."
  (let* ((one (make-text-buffer "/nonexistent/locutus.txt"))
         (*buffers* (list one))
         (frame (frame-on nil))
         (view (frame-active frame)))
    (setf (pane-frame view) frame)
    (show-buffer view one)
    (enter-rail-view frame "yogit")
    (enter-rail-view frame "places")
    (is (eq one (pane-buffer view)))
    (is (not (member (the-yogit-buffer) (pane-back view))))))

(defclass split-frame-fake (fake-frame)
  ((splits :initform 0 :accessor splits)
   (closed :initform 0 :accessor closed)
   (selected :initform nil :accessor selected))
  (:documentation "A fake frame that can be split in two and closed. When
a pane is closed, the function in SELECTED is called, as the sidebar
is told that a pane was selected."))

(defmethod split-frame ((frame split-frame-fake))
  (incf (splits frame))
  (let* ((old (frame-active frame))
         (new (make-instance 'landing-pane
                             :directory (make-directory-buffer
                                         :location "/tmp")
                             :buffer nil)))
    (setf (pane-buffer new) (pane-directory new)
          (frame-views frame) (list old new))))

(defmethod swap-views ((frame split-frame-fake))
  (setf (frame-views frame) (reverse (frame-views frame))))

(defmethod close-view ((frame split-frame-fake) view)
  (incf (closed frame))
  (setf (frame-views frame) (list (frame-active frame)))
  (when (selected frame)
    (funcall (selected frame) frame)))

(defun split-frame-on-directory ()
  "Return a fake frame split in two, both panes on a directory."
  (let ((frame (frame-on nil)))
    (change-class frame 'split-frame-fake)
    (split-frame frame)
    (setf (splits frame) 0)
    frame))

(test the-sidebar-is-not-sent-back-when-a-split-is-left
  "Closing the other pane selects the active one, which shows the
buffer of the view that is entered by then and not the directory it
showed before, so that the sidebar stays on the view that is entered."
  (let ((frame (split-frame-on-directory))
        (seen '()))
    (setf (selected frame)
          (lambda (frame)
            (push (rail-view-of (pane-buffer (frame-active frame))) seen)))
    (enter-rail-view frame "extensions")
    (is (equal '("extensions") seen))))

(test a-split-belongs-to-its-view
  "Entering a view with a landing leaves one pane, and entering Dired
again splits the window as it was."
  (let ((frame (split-frame-on-directory)))
    (enter-rail-view frame "yogit")
    (is (= 1 (length (frame-views frame))))
    (is (eq (the-yogit-buffer) (pane-buffer (frame-active frame))))
    (enter-rail-view frame "places")
    (is (= 2 (length (frame-views frame))))
    (is (= 1 (splits frame)))))

(test a-split-comes-back-with-the-panes-on-their-sides
  "The pane that stays is the active one, so when the active pane was the
right one, the other pane comes back on the left."
  (let ((frame (split-frame-on-directory)))
    (setf (frame-active frame) (second (frame-views frame)))
    (let ((kept (frame-active frame)))
      (enter-rail-view frame "yogit")
      (enter-rail-view frame "places")
      (is (= 2 (length (frame-views frame))))
      (is (eq kept (second (frame-views frame))))
      (is (eq kept (frame-active frame))))))

(test search-and-buffers-have-their-own-split
  "Search and Buffers have a landing, so each leaves one pane, and Dired
splits the window again."
  (let ((frame (split-frame-on-directory)))
    (enter-rail-view frame "search")
    (is (= 1 (length (frame-views frame))))
    (is (eq (the-search-buffer) (pane-buffer (frame-active frame))))
    (enter-rail-view frame "buffers")
    (is (eq (the-buffers-buffer) (pane-buffer (frame-active frame))))
    (enter-rail-view frame "places")
    (is (= 2 (length (frame-views frame))))))

(test extensions-has-its-own-split
  "Extensions has a landing, so it leaves one pane, and Dired splits the
window again."
  (let ((frame (split-frame-on-directory)))
    (enter-rail-view frame "extensions")
    (is (= 1 (length (frame-views frame))))
    (is (eq (the-extensions-buffer) (pane-buffer (frame-active frame))))
    (enter-rail-view frame "places")
    (is (= 2 (length (frame-views frame))))))

(test an-unsplit-view-is-not-split-again
  "A view that was left with one pane does not split when it is entered,
even after it was split before."
  (let ((frame (split-frame-on-directory)))
    (enter-rail-view frame "yogit")
    (enter-rail-view frame "places")
    (setf (frame-views frame) (list (frame-active frame)))
    (enter-rail-view frame "yogit")
    (enter-rail-view frame "places")
    (is (= 1 (length (frame-views frame))))
    (is (= 1 (splits frame)))))

(defclass stack-pane (fake-pane) ()
  (:documentation "A fake pane that keeps the buffer it is shown, and the
stack of what it showed before."))

(defmethod show-buffer ((view stack-pane) buffer &key focus)
  (declare (ignore focus))
  (when (eq (buffer-kind buffer) :directory)
    (setf (pane-directory view) buffer))
  (setf (pane-buffer view) buffer))

(test closing-a-file-of-scribe-does-not-go-back-to-dired
  "A file opened in Scribe, then Dired visited and left for another
directory, and Scribe come back to, is closed back to the Scribe page and
not to a directory of Dired."
  (let* ((file (register-buffer (make-text-buffer "/tmp/locutus.txt")))
         (first (make-directory-buffer :location "/tmp"))
         (view (make-instance 'stack-pane :directory first :buffer first))
         (frame (make-instance 'fake-frame)))
    (setf (frame-views frame) (list view)
          (frame-active frame) view
          (pane-frame view) frame
          (frame-rail frame) (make-rail-entries '()))
    (enter-rail-view frame "scribe")
    (show-buffer view file)
    (enter-rail-view frame "places")
    (show-buffer view (make-directory-buffer :location "/"))
    (enter-rail-view frame "scribe")
    (is (eq file (pane-buffer view)))
    (close-text-buffer frame file)
    (is (null (fake-pane-events view)))
    (is (eq (the-scribe-buffer) (pane-buffer view)))))


(defun fake-said (frame)
  "Return what the active pane of FRAME was told to say, the last first."
  (yogi-tests/harness/pane:fake-pane-said (frame-active frame)))

(test pinned-projects-have-commands-and-keys
  "The open project is pinned and taken off by commands, and the ring of
the pinned ones opens the next and the previous in Scribe; the keys of
C-x p are for them."
  (loop :for (keys command)
          :in '((("C-x" "p" "a") :pin-project)
                (("C-x" "p" "r") :unpin-project)
                (("C-x" "p" "n") :pinned-next)
                (("C-x" "p" "b") :pinned-previous)
                (("C-x" "p" "s") :pinned-switch))
        :do (is (eq command (lookup-key :frame keys))))
  (with-temp-tree (root '(("one" . ("a.txt")) ("two" . ("b.txt"))))
    (let* ((old (setting :pinned-projects))
           (old-root (setting :project-root))
           (frame (frame-on nil))
           (scribe (find-rail-basket (frame-rail frame) "scribe"))
           (one (tree-path root "one"))
           (two (tree-path root "two")))
      (setf (setting :pinned-projects) '())
      (unwind-protect
           (progn
             (run-command :pin-project frame)
             (is (null (pinned-projects)))
             (is (equal "No project is open" (first (fake-said frame))))
             (set-project-root scribe one)
             (run-command :pin-project frame)
             (run-command :pin-project frame)
             (is (equal "one is pinned already" (first (fake-said frame))))
             (set-project-root scribe two)
             (run-command :pin-project frame)
             (is (equal (list one two) (pinned-projects)))
             (run-command :pinned-next frame)
             (is (equal one (scribe-basket-root scribe)))
             (is (equal "scribe" (fake-frame-shown frame)))
             (run-command :pinned-previous frame)
             (is (equal two (scribe-basket-root scribe)))
             (run-command :unpin-project frame)
             (is (equal (list one) (pinned-projects)))
             (run-command :unpin-project frame)
             (is (equal "two is not pinned" (first (fake-said frame))))
             (set-project-root scribe nil)
             (run-command :pinned-next frame)
             (is (equal one (scribe-basket-root scribe))))
        (setf (setting :pinned-projects) old
              (setting :project-root) old-root)))))
