(defpackage :yogi/tests/view/gtk/icons
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/view/gtk/icons
                #:file-icon-name
                #:icon-names
                #:icon-svg
                #:write-icons)
  (:documentation "Tests for YOGI/VIEW/GTK/ICONS."))

(in-package :yogi/tests/view/gtk/icons)

(in-suite view-suite)


;;; Code:

(defun file-text (file)
  "Return what is in FILE, as a string."
  (with-open-file (in file)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(test icons-are-symbolic-svg
  "Every icon is an SVG of its own, symbolic unless it is of a kind of
file, which has its color."
  (is (member "yogi-grid-symbolic" (icon-names) :test #'string=))
  (dolist (name (icon-names))
    (let ((svg (icon-svg name)))
      (is (or (search "-symbolic" name) (eql 0 (search "yogi-file-" name))))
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

(test file-icons-go-by-name-and-type
  "A file has the icon of its kind, by its name or its type in any case,
and the plain one when it has none; each of them is drawn."
  (is (string= "yogi-file-lisp" (file-icon-name "yogi.lisp")))
  (is (string= "yogi-file-lisp" (file-icon-name "yogi.ASD")))
  (is (string= "yogi-file-scheme" (file-icon-name "manifest.scm")))
  (is (string= "yogi-file-text" (file-icon-name "LICENSE")))
  (is (string= "yogi-file-markdown" (file-icon-name "README.md")))
  (is (string= "yogi-file-table" (file-icon-name "locutus.csv")))
  (is (string= "yogi-file-symbolic" (file-icon-name "data.unknown")))
  (is (string= "yogi-file-symbolic" (file-icon-name ".hidden")))
  (is (string= "yogi-file-symbolic" (file-icon-name "noextension")))
  (dolist (name '("yogi.lisp" "a.scm" "a.md" "a.txt" "a.json" "a.sh"
                  "a.c" "a.png" "a.pdf" "a.zip" "a.csv"))
    (is (member (file-icon-name name) (icon-names) :test #'string=))))
