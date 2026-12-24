(defpackage :yogi/tests/workbench/landing
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/pane
                #:fake-pane
                #:make-fake-pane)
  (:import-from :yogi/core/dired
                #:make-directory-buffer)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:make-text-buffer
                #:note-buffer-viewed
                #:the-messages-buffer
                #:the-scratch-buffer
                #:the-welcome-buffer
                #:the-yogit-buffer)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:lookup-key)
  (:import-from :yogi/core/rail
                #:make-rail-entries)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/landing
                #:enter-rail-view
                #:rail-view-of
                #:step-rail)
  (:import-from :yogi/workbench/window
                #:frame
                #:frame-active
                #:frame-rail
                #:pane-buffer
                #:pane-directory
                #:rail-current
                #:rail-focus
                #:rail-show)
  (:documentation "Tests for YOGI/WORKBENCH/LANDING."))

(in-package :yogi/tests/workbench/landing)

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
                (("C-Tab") :next-rail-view)
                (("C-S-Tab") :previous-rail-view))
        :do (is (eq command (lookup-key :frame keys)))))

(test views-own-their-buffers
  "A directory goes with Dired, the messages with Buffers, the welcome
page and the scratch buffer with Scribe, and a file with no view."
  (is (equal "places" (rail-view-of (pane-directory (make-fake-pane)))))
  (is (equal "buffers" (rail-view-of (the-messages-buffer))))
  (is (equal "scribe" (rail-view-of (the-welcome-buffer))))
  (is (equal "scribe" (rail-view-of (the-scratch-buffer))))
  (is (equal "yogit" (rail-view-of (the-yogit-buffer))))
  (is (null (rail-view-of (make-text-buffer "/nonexistent/locutus.txt")))))

(defun entered (buffer name)
  "Return what the active pane shows after the view NAME is entered,
when it showed BUFFER, or its directory when BUFFER is NIL."
  (let ((frame (frame-on buffer)))
    (enter-rail-view frame name)
    (pane-buffer (frame-active frame))))

(test entering-a-view-shows-its-landing-buffer
  "A pane on a buffer that a view owns shows the landing buffer of the
view that is entered, and the directory for Dired."
  (is (eq (the-welcome-buffer) (entered nil "scribe")))
  (is (eq (the-yogit-buffer) (entered nil "yogit")))
  (is (eq (the-messages-buffer) (entered nil "buffers")))
  (is (eq (the-messages-buffer) (entered (the-welcome-buffer) "buffers")))
  (let ((frame (frame-on (the-welcome-buffer))))
    (enter-rail-view frame "places")
    (is (eq (pane-directory (frame-active frame))
            (pane-buffer (frame-active frame))))))

(test entering-a-view-keeps-a-file
  "A file that is edited stays in the pane whatever view is entered."
  (let ((file (make-text-buffer "/nonexistent/locutus.txt")))
    (dolist (name '("search" "buffers" "scribe" "yogit" "extensions"))
      (is (eq file (entered file name))))))

(test entering-dired-replaces-a-file
  "Dired shows its directory over a file that is edited."
  (let* ((file (make-text-buffer "/nonexistent/locutus.txt"))
         (frame (frame-on file)))
    (enter-rail-view frame "places")
    (is (eq (pane-directory (frame-active frame))
            (pane-buffer (frame-active frame))))))

(test scribe-lands-on-the-scratch-buffer-when-welcome-is-off
  "With the setting :SHOW-WELCOME off, entering Scribe shows the scratch
buffer."
  (let ((old (setting :show-welcome)))
    (unwind-protect
         (progn
           (setf (setting :show-welcome) nil)
           (is (eq (the-scratch-buffer) (entered nil "scribe"))))
      (setf (setting :show-welcome) old))))

(test scribe-lands-on-the-file-that-was-visited-last
  "Entering Scribe from Dired shows the file that was shown last, and the
welcome buffer when none was."
  (let* ((one (make-text-buffer "/nonexistent/locutus.txt"))
         (two (make-text-buffer "/nonexistent/borg.txt"))
         (*buffers* (list one two)))
    (is (eq (the-welcome-buffer) (entered nil "scribe")))
    (note-buffer-viewed one)
    (note-buffer-viewed two)
    (note-buffer-viewed one)
    (is (eq one (entered nil "scribe")))
    (note-buffer-viewed two)
    (is (eq two (entered nil "scribe")))
    (setf *buffers* (list one))
    (is (eq one (entered nil "scribe")))))
