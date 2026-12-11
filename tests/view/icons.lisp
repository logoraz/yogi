(defpackage :yogi/tests/view/icons
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/view/icons
                #:icon-names
                #:icon-svg
                #:write-icons)
  (:documentation "Tests for YOGI/VIEW/ICONS."))

(in-package :yogi/tests/view/icons)

(in-suite view-suite)


;;; Code:

(defun file-text (file)
  "Return what is in FILE, as a string."
  (with-open-file (in file)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(test icons-are-symbolic-svg
  "Every icon is an SVG of its own, with a name that makes it symbolic."
  (is (member "yogi-grid-symbolic" (icon-names) :test #'string=))
  (dolist (name (icon-names))
    (let ((svg (icon-svg name)))
      (is (search "-symbolic" name))
      (is (eql 0 (search "<svg " svg)))
      (is (search "</svg>" svg))
      (is (null (search "stroke" svg)))))
  (is (null (icon-svg "no-such-icon"))))

(test write-icons-as-theme
  "The icons are written in the layout of an icon theme."
  (with-temp-tree (root '())
    (let ((files (write-icons root)))
      (is (= (length (icon-names)) (length files)))
      (dolist (name (icon-names))
        (let ((file (format nil "~A/hicolor/scalable/actions/~A.svg"
                            root name)))
          (is (member file files :test #'string=))
          (is (string= (icon-svg name) (file-text file))))))))
