(defpackage :yogi/tests/core/preview-buffer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:ensure-preview-buffer
                #:find-buffer
                #:find-preview-buffer
                #:make-text-buffer
                #:preview-buffer-source)
  (:documentation "Tests for the preview buffer of YOGI/CORE/BUFFER."))

(in-package :yogi/tests/core/preview-buffer)

;;; Code:

(in-suite core-suite)

(test a-text-has-no-preview-until-one-is-made
  "FIND-PREVIEW-BUFFER does not make one, and ENSURE-PREVIEW-BUFFER makes
one and returns the same one after."
  (let ((source (make-text-buffer "/tmp/locutus-preview.md")))
    (is (null (find-preview-buffer source)))
    (let ((preview (ensure-preview-buffer source)))
      (is (eq preview (find-preview-buffer source)))
      (is (eq preview (ensure-preview-buffer source))))))

(test a-preview-is-the-page-of-its-source
  "A preview has the kind :PREVIEW, its source, and a label that says
whose page it is."
  (let* ((source (make-text-buffer "/tmp/locutus-preview.md"))
         (preview (ensure-preview-buffer source)))
    (is (eq :preview (buffer-kind preview)))
    (is (eq source (preview-buffer-source preview)))
    (is (string= "Preview of locutus-preview.md"
                 (buffer-label preview)))))

(test a-preview-is-not-an-open-buffer
  "A preview is in no list of the open buffers, so it is not found by its
name and is not cycled to."
  (let* ((source (make-text-buffer "/tmp/locutus-preview.md"))
         (preview (ensure-preview-buffer source)))
    (is (null (find-buffer (buffer-name preview))))))

(test each-source-has-its-own-preview
  "Two texts have two pages."
  (let ((one (make-text-buffer "/tmp/locutus-one.md"))
        (two (make-text-buffer "/tmp/locutus-two.md")))
    (is (not (eq (ensure-preview-buffer one)
                 (ensure-preview-buffer two))))))
