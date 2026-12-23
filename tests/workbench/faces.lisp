(defpackage :yogi/tests/workbench/faces
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/tests/harness/tree
                #:with-temp-tree)
  (:import-from :yogi/workbench/faces
                #:current-theme
                #:define-theme
                #:file-icon-name
                #:find-theme
                #:icon-names
                #:icon-svg
                #:nord-color
                #:nord-names
                #:register-theme
                #:theme-color
                #:theme-css
                #:theme-error
                #:theme-names
                #:theme-roles
                #:use-theme
                #:write-icons)
  (:documentation "Tests for YOGI/WORKBENCH/FACES."))

(in-package :yogi/tests/workbench/faces)


(in-suite workbench-suite)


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


;;; Palette

(test nord-color
  "A color is found by name, and an unknown name is an error."
  (is (string= "#5e81ac" (nord-color :nord10)))
  (is (string= "#2e3440" (nord-color :nord0)))
  (signals error (nord-color :nord16))
  (signals error (nord-color :blue)))

(test nord-names
  "There are sixteen colors, each a six digit hex color."
  (is (= 16 (length (nord-names))))
  (dolist (name (nord-names))
    (let ((color (nord-color name)))
      (is (= 7 (length color)))
      (is (char= #\# (char color 0)))
      (is (every (lambda (c) (digit-char-p c 16)) (subseq color 1))))))


;;; Theme

(defmacro with-themes (&body body)
  "Run BODY, then forget the themes it made and use Nord again."
  `(unwind-protect (progn ,@body)
     (use-theme :nord)
     (dolist (name '(:test-dusk :test-night :test-lone))
       (remhash name yogi/workbench/faces::*themes*))))

(test nord-is-there-and-complete
  "Nord gives a color to every role."
  (is (find-theme :nord))
  (dolist (role (theme-roles))
    (is (stringp (theme-color role :nord)))))

(test nord-colors-are-those-of-the-palette
  "The accent is Nord blue and the folder Nord yellow."
  (is (string= (nord-color :nord10) (theme-color :accent :nord)))
  (is (string= (nord-color :nord13) (theme-color :folder :nord))))

(test define-theme-inherits-what-it-does-not-change
  "A theme changes some colors and has the others of its parent."
  (with-themes
    (define-theme test-dusk
      :documentation "A test."
      :colors (:accent :nord12 :focus "#d08770"))
    (is (find-theme :test-dusk))
    (is (string= (nord-color :nord12)
                 (theme-color :accent :test-dusk)))
    (is (string= "#d08770" (theme-color :focus :test-dusk)))
    (is (string= (nord-color :nord13)
                 (theme-color :folder :test-dusk)))
    (is (string= (nord-color :nord10) (theme-color :accent :nord)))))

(test themes-inherit-through-themes
  "A theme that inherits from another that inherits has both."
  (with-themes
    (define-theme test-dusk :colors (:accent :nord12))
    (define-theme test-night :inherit test-dusk :colors (:folder :nord8))
    (is (string= (nord-color :nord12)
                 (theme-color :accent :test-night)))
    (is (string= (nord-color :nord8)
                 (theme-color :folder :test-night)))))

(test use-theme-changes-the-current-one
  "The current theme is what colors are asked of, unless a theme is
given, and define-theme with enable has it used."
  (with-themes
    (is (eq :nord (current-theme)))
    (define-theme test-dusk :colors (:accent "#112233") :enable t)
    (is (eq :test-dusk (current-theme)))
    (is (string= "#112233" (theme-color :accent)))
    (use-theme 'nord)
    (is (string= (nord-color :nord10) (theme-color :accent)))))

(test theme-css-is-added-in-order
  "The CSS of a theme comes after that of the theme it started from."
  (with-themes
    (define-theme test-dusk :css "a { }")
    (define-theme test-night :inherit test-dusk :css "b { }")
    (is (string= "" (theme-css :nord)))
    (is (string= "a { }" (theme-css :test-dusk)))
    (is (string= (format nil "a { }~%b { }") (theme-css :test-night)))))

(test bad-themes-are-refused
  "A role that is none, a color that is none, a theme to inherit that is
not there and a theme to use that is not there are all errors."
  (with-themes
    (signals theme-error (register-theme :test-lone :colors '(:blue :nord1)))
    (signals theme-error (register-theme :test-lone :colors '(:accent "red")))
    (signals theme-error (register-theme :test-lone :colors '(:accent)))
    (signals theme-error (register-theme :test-lone :inherit :test-none))
    (signals theme-error (use-theme :test-none))
    (signals theme-error (theme-color :blue))
    (is (null (find-theme :test-lone)))
    (is (member :nord (theme-names)))))
