(defpackage :yogi/tests/view/theme
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/palette
                #:nord-color)
  (:import-from :yogi/view/theme
                #:current-theme
                #:define-theme
                #:find-theme
                #:register-theme
                #:theme-color
                #:theme-css
                #:theme-error
                #:theme-names
                #:theme-roles
                #:use-theme)
  (:documentation "Tests for YOGI/VIEW/THEME."))

(in-package :yogi/tests/view/theme)

(in-suite view-suite)


;;; Code:

(defmacro with-themes (&body body)
  "Run BODY, then forget the themes it made and use Nord again."
  `(unwind-protect (progn ,@body)
     (use-theme :nord)
     (dolist (name '(:test-dusk :test-night :test-lone))
       (remhash name yogi/view/theme::*themes*))))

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
