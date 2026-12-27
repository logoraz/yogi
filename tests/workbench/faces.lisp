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
  (:import-from :yogi/core/highlight
                #:define-token-kind
                #:token-kinds)
  (:import-from :yogi/core/custom
                #:reset-setting
                #:setting)
  (:import-from :yogi/workbench/fonts
                #:clean-family
                #:font-css
                #:parse-size
                #:set-font
                #:system-family)
  (:import-from :yogi/workbench/faces
                #:current-theme
                #:define-syntax-theme
                #:define-theme
                #:file-icon-name
                #:find-theme
                #:icon-names
                #:icon-svg
                #:nord-color
                #:nord-names
                #:register-syntax
                #:register-theme
                #:syntax-palette
                #:syntax-spec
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
  "Run BODY, then forget the themes it made and use Nord Graphite again."
  `(unwind-protect (progn ,@body)
     (use-theme :nord-graphite)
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
    (is (eq :nord-graphite (current-theme)))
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


;;; Nord Graphite

(test nord-graphite-is-the-theme-in-use
  "Yogi starts with Nord Graphite, which spells out every role itself, on
the grays of graphite."
  (is (eq :nord-graphite (current-theme)))
  (is (string= "#181818" (theme-color :window-bg)))
  (is (string= "#1f1f1f" (theme-color :editor-bg)))
  (is (string= "#262626" (theme-color :pane-bg)))
  (let ((own (yogi/workbench/faces::%theme-colors
              (find-theme :nord-graphite))))
    (dolist (role (theme-roles))
      (is (getf own role) "Nord Graphite does not spell out ~S." role))))

(test nord-has-the-polar-night-for-the-window
  "Nord, as its makers have it, is dark blue-gray and not graphite."
  (is (string= (nord-color :nord0) (theme-color :window-bg :nord)))
  (is (string= (nord-color :nord1) (theme-color :editor-bg :nord)))
  (is (string= (nord-color :nord2) (theme-color :pane-bg :nord))))

(test the-rail-basket-and-dock-are-the-window-until-a-theme-says-another
  "The roles of the rail, the basket and the dock are the window's, and
a theme may give them a color, or the color of another role."
  (with-themes
    (is (string= "#181818" (theme-color :rail-bg)))
    (define-theme test-dusk
      :inherit nord-graphite
      :colors (:rail-bg "#101010" :dock-bg :editor-bg)
      :enable t)
    (is (string= "#101010" (theme-color :rail-bg)))
    (is (string= "#181818" (theme-color :basket-bg)))
    (is (string= "#1f1f1f" (theme-color :dock-bg)))))

(test roles-that-name-each-other-in-a-circle-are-refused
  "Two roles that are each other's color have none, and that is an
error when it is asked for."
  (with-themes
    (register-theme :test-lone
                    :colors '(:rail-bg :dock-bg :dock-bg :rail-bg))
    (signals theme-error (theme-color :rail-bg :test-lone))))


;;; Syntax

(defmacro with-test-kinds (&body body)
  "Run BODY, then forget the kinds of token that the tests make."
  `(unwind-protect (progn ,@body)
     (dolist (kind '(:test-lifetime))
       (remhash kind yogi/core/highlight::*token-kinds*))))

(test nord-graphite-colors-the-kinds-as-vsclide-does
  "The kinds of Lisp and of Markdown have their colors, and a color may
be bold or italic."
  (is (string= "#e0a8e8" (syntax-spec :definer)))
  (is (string= "#707070" (syntax-spec :comment)))
  (is (equal '("#e8b068" :bold) (syntax-spec :heading)))
  (is (equal '("#e0a8e8" :italic) (syntax-spec :emphasis)))
  (let ((palette (syntax-palette)))
    (is (string= "#b0c870" (cdr (assoc :code palette))))
    (is (equal '(:heading "#e8b068" :bold) (assoc :heading palette)))
    (dolist (kind (token-kinds))
      (is (assoc kind palette) "~S has no color." kind))))

(test a-kind-has-the-color-of-the-kind-it-is-a-kind-of
  "A kind that a theme does not name is colored as the kind it is a kind
of, and one that is of no kind there is has none."
  (with-test-kinds
    (define-token-kind :test-lifetime :parent :keyword)
    (is (equal (syntax-spec :keyword) (syntax-spec :test-lifetime)))
    (is (assoc :test-lifetime (syntax-palette)))
    (is (null (syntax-spec :test-none)))))

(test a-theme-colors-the-kinds-it-names
  "A theme names some kinds, and has the rest of the theme it started
from; a color may be a Nord color."
  (with-themes
    (with-test-kinds
      (define-token-kind :test-lifetime :parent :keyword)
      (define-theme test-dusk :inherit nord-graphite)
      (define-syntax-theme test-dusk
        (:test-lifetime :nord12 :italic)
        (:keyword :nord9))
      (is (equal (list (nord-color :nord12) :italic)
                 (syntax-spec :test-lifetime :test-dusk)))
      (is (string= (nord-color :nord9) (syntax-spec :keyword :test-dusk)))
      (is (string= "#e8b068" (syntax-spec :number :test-dusk)))
      (is (string= "#b8d0f8" (syntax-spec :keyword :nord-graphite))))))

(test the-theme-that-is-asked-says-before-the-one-it-started-from
  "A theme that names :KEYWORD and not :DEFINER has :DEFINER as :KEYWORD,
though the theme it started from names :DEFINER."
  (with-themes
    (define-theme test-dusk :inherit nord-graphite)
    (define-syntax-theme test-dusk (:keyword "#112233"))
    (is (string= "#112233" (syntax-spec :definer :test-dusk)))
    (is (string= "#e0a8e8" (syntax-spec :definer :nord-graphite)))))

(test bad-syntax-is-refused
  "A theme that is not there, a color that is none, a kind that is no
keyword and a word that is none are errors that change nothing."
  (with-themes
    (define-theme test-dusk)
    (signals theme-error (register-syntax :test-none '((:comment "#111111"))))
    (signals theme-error (register-syntax :test-dusk '((:comment "red"))))
    (signals theme-error (register-syntax :test-dusk '((:comment))))
    (signals theme-error
      (register-syntax :test-dusk '(("comment" "#111111"))))
    (signals theme-error
      (register-syntax :test-dusk '((:comment "#111111" :underline))))
    (is (null (yogi/workbench/faces::%theme-syntax
               (find-theme :test-dusk))))))

(test a-font-family-is-made-safe-for-css
  "Quotes, backslashes, semicolons and braces are not kept in a family."
  (is (string= "JetBrains Mono" (clean-family "  JetBrains Mono ")))
  (is (string= "Evil  color: red" (clean-family "\"Evil\"; { color: red }")))
  (is (string= "" (clean-family nil))))

(test the-fonts-are-set-in-css
  "The font of the interface is set for the windows, the monospace one is
set for text that is monospace, and what is empty sets nothing."
  (is (string= "" (font-css "" nil "" nil)))
  (let ((css (font-css "Inter" 11 "JetBrains Mono" 12.5)))
    (is (search "window, popover, tooltip {" css))
    (is (search "font-family: \"Inter\";" css))
    (is (search "font-size: 11pt;" css))
    (is (search ".monospace {" css))
    (is (search "font-family: \"JetBrains Mono\", monospace;" css))
    (is (search "font-size: 12.5pt;" css)))
  (is (null (search "window" (font-css "" nil "JetBrains Mono" nil))))
  (is (null (search ".monospace" (font-css "Inter" nil "" nil))))
  (is (null (search "font-family" (font-css "" 11 "" nil))))
  (is (search "font-size: 11pt;" (font-css "" 11 "" nil))))

(test set-font-sets-a-family-and-a-size
  "SET-FONT sets the family and the size of the font of its kind, and a
size that is not given is the one of the system."
  (is (equal '("Inter" 11) (set-font :ui "Inter" 11)))
  (is (string= "Inter" (setting :ui-font)))
  (is (= 11 (setting :ui-font-size)))
  (set-font :monospace "Iosevka")
  (is (string= "Iosevka" (setting :monospace-font)))
  (is (null (setting :monospace-font-size)))
  (set-font :ui nil)
  (is (string= "" (setting :ui-font)))
  (signals error (set-font :serif "Inter" 11))
  (reset-setting :ui-font)
  (reset-setting :ui-font-size)
  (reset-setting :monospace-font)
  (reset-setting :monospace-font-size))

(test the-family-of-a-system-font-has-no-size
  "The size is taken from the name of the font that the system sets."
  (is (string= "Noto Sans" (system-family "Noto Sans 11")))
  (is (string= "Inter Display" (system-family " Inter Display 10.5 ")))
  (is (null (system-family "")))
  (is (null (system-family nil)))
  (is (null (system-family "11"))))

(test a-size-is-read-from-what-is-typed
  "A size is a number of points, empty is the size of the system, and
anything else is refused."
  (is (eql 11 (parse-size "11")))
  (is (eql 10.5 (parse-size " 10.5 ")))
  (is (null (parse-size "")))
  (signals error (parse-size "big"))
  (signals error (parse-size "2"))
  (signals error (parse-size "(+ 1 2)")))
