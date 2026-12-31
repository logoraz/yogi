(defpackage :yogi-tests/workbench/preview
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-said
                #:make-fake-pane)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-replace
                #:ensure-preview-buffer
                #:find-preview-buffer
                #:make-text-buffer
                #:preview-buffer-source)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:run-command)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/preview
                #:*previewers*
                #:define-previewer
                #:preview-items
                #:preview-state
                #:previewer-for
                #:remove-previewer
                #:render-preview)
  (:import-from :yogi/workbench/pane
                #:pane-buffer)
  (:import-from :yogi/workbench/frame
                #:frame
                #:frame-active
                #:frame-views)
  (:import-from :yogi/workbench/markdown-mode)
  (:documentation "Tests for YOGI/WORKBENCH/PREVIEW."))

(in-package :yogi-tests/workbench/preview)

;;; Code:

(in-suite workbench-suite)

(defmethod show-buffer ((view fake-pane) buffer &key focus)
  (declare (ignore focus))
  (setf (pane-buffer view) buffer))

(defun markdown-text (text)
  "Return a text buffer of a Markdown file that holds TEXT."
  (let ((buffer (make-text-buffer "/tmp/locutus-preview.md")))
    (buffer-replace buffer 0 0 text)
    buffer))

(defun lisp-text ()
  "Return a text buffer of a Lisp file, which has no preview."
  (make-text-buffer "/tmp/locutus-preview.lisp"))

(defun frame-on (buffer)
  "Return a frame with one fake pane that shows BUFFER, and the pane as a
second value."
  (let ((frame (make-instance 'frame))
        (view (make-fake-pane)))
    (setf (pane-buffer view) buffer
          (frame-views frame) (list view)
          (frame-active frame) view)
    (values frame view)))

(defun said (view)
  "Return the last that the fake pane VIEW was told to say."
  (first (fake-pane-said view)))

(test markdown-has-a-preview-and-lisp-has-none
  "A text of Markdown can be previewed, one of Lisp cannot, and neither can
what is not a text."
  (is (eq :ready (preview-state (markdown-text "# A"))))
  (is (null (preview-state (lisp-text))))
  (is (null (preview-state (pane-buffer (make-fake-pane))))))

(test a-preview-says-it-is-one
  "The page of a text is in the state :PREVIEW, and it is drawn by the
previewer of its text."
  (let ((preview (ensure-preview-buffer (markdown-text "# A"))))
    (is (eq :preview (preview-state preview)))
    (is (eq :markdown (yogi/workbench/preview:previewer-name
                       (previewer-for preview))))))

(test render-gives-the-html-of-the-text
  "The body of the page is the HTML of the Markdown, whether it is asked of
the text or of its page, and there is none for a text with no previewer."
  (let* ((text (markdown-text "# Locutus"))
         (html (render-preview text)))
    (is (search "<h1>Locutus</h1>" html))
    (is (equal html (render-preview (ensure-preview-buffer text)))))
  (is (null (render-preview (lisp-text)))))

(test a-previewer-can-be-added-and-taken-out
  "A previewer of its own decides for the texts it matches, the last added
being asked first, and goes when it is removed."
  (let ((before *previewers*))
    (unwind-protect
         (progn
           (define-previewer :lisp-page
             :match (lambda (buffer)
                      (eq (buffer-kind buffer) :text))
             :render (lambda (buffer)
                       (declare (ignore buffer))
                       "<p>page</p>"))
           (is (eq :ready (preview-state (lisp-text))))
           (is (equal "<p>page</p>" (render-preview (lisp-text))))
           (is (eq :lisp-page
                   (yogi/workbench/preview:previewer-name
                    (previewer-for (markdown-text "x")))))
           (is (remove-previewer :lisp-page))
           (is (null (remove-previewer :lisp-page)))
           (is (null (preview-state (lisp-text)))))
      (setf *previewers* before))))

(test show-puts-the-page-in-the-pane
  "The command to show the preview puts the page of the text in the active
pane, and says so when it already is."
  (let ((text (markdown-text "# A")))
    (multiple-value-bind (frame view) (frame-on text)
      (run-command :preview-show frame)
      (is (eq :preview (buffer-kind (pane-buffer view))))
      (is (eq text (preview-buffer-source (pane-buffer view))))
      (run-command :preview-show frame)
      (is (string= "This is the preview already" (said view))))))

(test edit-brings-the-text-back
  "The command to edit shows the text of the page, and says so when it is
the text already."
  (let ((text (markdown-text "# A")))
    (multiple-value-bind (frame view) (frame-on text)
      (run-command :preview-edit frame)
      (is (string= "This is the text already" (said view)))
      (run-command :preview-show frame)
      (run-command :preview-edit frame)
      (is (eq text (pane-buffer view))))))

(test toggle-goes-both-ways
  "The key of the preview switches between the text and its page."
  (let ((text (markdown-text "# A")))
    (multiple-value-bind (frame view) (frame-on text)
      (run-command :preview-toggle frame)
      (is (eq :preview (buffer-kind (pane-buffer view))))
      (run-command :preview-toggle frame)
      (is (eq text (pane-buffer view))))))

(test commands-say-when-there-is-nothing-to-preview
  "A text of Lisp has no preview, which each command says, and the page is
not made."
  (let ((text (lisp-text)))
    (multiple-value-bind (frame view) (frame-on text)
      (dolist (command '(:preview-show :preview-edit :preview-print))
        (run-command command frame)
        (is (string= "There is no preview of this" (said view))))
      (is (null (find-preview-buffer text)))
      (is (eq text (pane-buffer view))))))

(test print-is-refused-where-the-toolkit-cannot
  "Without a toolkit that prints, the command says it cannot."
  (multiple-value-bind (frame view) (frame-on (markdown-text "# A"))
    (run-command :preview-print frame)
    (is (string= "The preview cannot be printed here" (said view)))))

(test closing-a-preview-goes-back-to-the-text
  "The command to close the buffer, in a page, brings the text back."
  (let ((text (markdown-text "# A")))
    (multiple-value-bind (frame view) (frame-on text)
      (run-command :preview-show frame)
      (run-command :close-buffer frame)
      (is (eq text (pane-buffer view))))))

(test the-key-switches-and-the-menu-has-three-items
  "C-c C-p is bound to the switch, and the menu of the button has Edit,
Preview and Print to PDF, with a line before the last."
  (is (eq :preview-toggle (lookup-key :frame (list "C-c" "C-p"))))
  (is (equal '("Edit" "Preview" nil "Print to PDF")
             (mapcar #'car (preview-items (frame-on (lisp-text)))))))

(test print-asks-nothing-unless-told-to
  "A preview is printed without asking where, unless the setting says to."
  (is (null (setting :print-prompt))))
