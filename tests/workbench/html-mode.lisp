(defpackage :yogi-tests/workbench/html-mode
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-replace
                #:ensure-preview-buffer
                #:make-text-buffer
                #:mark-buffer-saved)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p)
  (:import-from :yogi/workbench/html-mode
                #:page-stamp)
  (:import-from :yogi/workbench/preview
                #:preview-stamp
                #:preview-state
                #:preview-whole-p
                #:render-preview)
  (:documentation "Tests for YOGI/WORKBENCH/HTML-MODE."))

(in-package :yogi-tests/workbench/html-mode)

(in-suite workbench-suite)

;;; Code:

(defun text-of (path text)
  "Return a text buffer of the file at PATH that holds TEXT."
  (let ((buffer (make-text-buffer path)))
    (buffer-replace buffer 0 0 text)
    buffer))

(test html-has-a-preview-and-css-has-none
  "A text of HTML can be previewed, as the whole page that it is, and one
of CSS cannot."
  (let ((html (text-of "/tmp/locutus-page.html" "<p>a</p>"))
        (css (text-of "/tmp/locutus-page.css" "p { }")))
    (is (buffer-in-mode-p html :html))
    (is (buffer-in-mode-p css :css))
    (is (eq :ready (preview-state html)))
    (is (null (preview-state css)))
    (is (preview-whole-p html))
    (is (preview-whole-p (ensure-preview-buffer html)))
    (is (equal "<p>a</p>" (render-preview html)))))

(test the-page-of-html-is-drawn-again-when-it-is-saved
  "Typing in the text does not change what the page waits for, saving it
does."
  (let* ((html (text-of "/tmp/locutus-page.html" "<p>a</p>"))
         (before (preview-stamp html)))
    (buffer-replace html 0 0 "x")
    (is (equal before (preview-stamp html)))
    (mark-buffer-saved html)
    (is (not (equal before (preview-stamp html))))))

(test a-style-sheet-beside-the-page-draws-it-again-when-saved
  "A style sheet that is open in the directory of the page changes the
stamp of the page when it is saved, and one in another directory does
not."
  (let* ((html (text-of "/tmp/locutus-page.html" "<p>a</p>"))
         (near (text-of "/tmp/locutus-near.css" "p { }"))
         (far (text-of "/var/tmp/locutus-far.css" "p { }"))
         (*buffers* (list html near far))
         (before (page-stamp html)))
    (mark-buffer-saved far)
    (is (equal before (page-stamp html)))
    (mark-buffer-saved near)
    (is (not (equal before (page-stamp html))))))
