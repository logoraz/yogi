(defpackage :yogi-tests/ui/gtk/faces
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/workbench/faces
                #:define-theme
                #:nord-color
                #:theme-error
                #:use-theme)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/ui/gtk/faces
                #:css-text
                #:expand-roles
                #:window-translucent-p)
  (:documentation "Tests for YOGI/UI/GTK/FACES, the parts that need no
display."))

(in-package :yogi-tests/ui/gtk/faces)


(in-suite workbench-suite)


;;; Code:

(test css-text
  "The accent is Nord blue, and the close button is Nord red."
  (let ((css (css-text)))
    (is (search (format nil "@define-color accent_bg_color ~A;"
                        (nord-color :nord10))
                css))
    (is (search (format nil "background: ~A;" (nord-color :nord11)) css))
    (is (not (search "~A" css)))))

(test css-text-highlight
  "Selected text is the accent, softer unfocused, and the keyboard focus
rings are of the focus color, in a rule that names no widget."
  (let ((css (css-text)))
    (is (search (format nil "selection {~%  background-color: ~
                             alpha(~A, 0.25);"
                        (nord-color :nord10))
                css))
    (is (search (format nil "selection:focus-within {~%  ~
                             background-color: alpha(~A, 0.4);"
                        (nord-color :nord10))
                css))
    (is (search (format nil "*:focus-visible {~%  outline-color: ~
                             alpha(~A, 0.8);"
                        (nord-color :nord10))
                css))))

(test css-text-panes
  "The panes are set apart by thin lines, and the selected row of the
focused one has an accent border."
  (let ((css (css-text)))
    (is (search "paned > separator {" css))
    (is (search ".basket-sidebar.focused row:selected {" css))
    (is (search (format nil "  border-color: ~A;" (nord-color :nord10))
                css))
    (is (search ".pane.inactive listview > row:selected" css))
    (is (search ".basket-sidebar list row:hover," css))
    (is (search (format nil ".location-pill.focused {~%  border-color: ~A;"
                        (nord-color :nord10))
                css))))

(test css-text-rows
  "Folder icons are Nord yellow, and the selected row is soft gray."
  (let ((css (css-text)))
    (is (search (format nil ".folder-icon {~%  color: ~A;"
                        (nord-color :nord13))
                css))
    (is (search "background-color: alpha(currentColor, 0.07);" css))))

(test css-text-grid
  "A selected cell of the grid is as gray as a selected row."
  (let ((css (css-text)))
    (is (search "gridview > child:selected {" css))
    (is (search ".pane.inactive gridview > child:selected" css))))

(test css-text-minibuffer
  "The minibuffer is a pill, and no row has a focus ring."
  (let ((css (css-text)))
    (is (search ".location-pill {" css))
    (is (search ".crumb-separator {" css))
    (is (search "listview > row:focus-visible {" css))))

(test css-text-dividers-and-scrollbars
  "A divider turns Nord green under the pointer, and scrollbars have no
border."
  (let ((css (css-text)))
    (is (search "paned > separator:hover {" css))
    (is (search (format nil "background-color: ~A;" (nord-color :nord14))
                css))
    (is (search "scrollbar trough {" css))
    (is (search "scrollbar slider:active {" css))))

(test css-text-follows-the-theme
  "The colors are those of the current theme, those it leaves are Nord's,
and the CSS it adds comes last."
  (unwind-protect
       (progn
         (define-theme test-style
           :colors (:accent "#123456" :danger-pressed "#654321")
           :css ".test-style { color: red; }"
           :enable t)
         (let ((css (css-text)))
           (is (search "@define-color accent_bg_color #123456;" css))
           (is (search "background: #654321;" css))
           (is (search ".test-style { color: red; }" css))
           (is (search (nord-color :nord10) css))
           (is (not (search "~A" css)))))
    (use-theme :nord-graphite)
    (remhash :test-style yogi/workbench/faces::*themes*)))


(test window-opacity
  "Opacity below 1 adds the see-through rules; 1 adds none."
  (let ((old (setting :window-opacity)))
    (unwind-protect
         (progn
           (setf (setting :window-opacity) 1)
           (is (not (window-translucent-p)))
           (is (not (search "alpha(#181818" (css-text))))
           (setf (setting :window-opacity) 0.5)
           (is (window-translucent-p))
           (is (search "alpha(#181818, 0.50)" (css-text)))
           (is (search "textview.view > text" (css-text))))
      (setf (setting :window-opacity) old))))


;;; Roles

(defmacro with-theme (&body body)
  "Run BODY, then forget the theme that it made and use Nord Graphite
again."
  `(unwind-protect (progn ,@body)
     (use-theme :nord-graphite)
     (remhash :test-dusk yogi/workbench/faces::*themes*)))

(test roles-in-css-are-the-colors-of-the-theme
  "A role in ${ } is the color of the theme, and a role that is none is
an error."
  (is (string= "a #5e81ac b" (expand-roles "a ${accent} b")))
  (is (string= "alpha(#eceff4, 0.4)"
               (expand-roles "alpha(${on-accent}, 0.4)")))
  (is (string= "#5e81ac #5e81ac"
               (expand-roles "${accent} ${ref-branch}")))
  (is (string= "no roles" (expand-roles "no roles")))
  (signals theme-error (expand-roles "${nothing}"))
  (signals theme-error (expand-roles "${accent")))

(test the-css-of-a-theme-may-name-roles
  "The CSS that a theme adds is read for roles, as the rest is."
  (with-theme
    (define-theme test-dusk
      :inherit nord-graphite
      :colors (:accent "#112233")
      :css "a { color: ${accent}; }"
      :enable t)
    (is (search "a { color: #112233; }" (css-text)))
    (is (not (search "${" (css-text))))))

(test every-color-of-the-css-is-a-role
  "The CSS has no color of its own: it is the colors of the roles, and
the colors that GTK has."
  (let ((css (css-text))
        (own (list "#c0bfbc" "#9aa7bf")))
    (is (not (search "${" css)))
    (dolist (color own)
      (is (search color css)))
    (with-theme
      (define-theme test-dusk
        :inherit nord-graphite
        :colors (:muted-text "#010203" :caption "#040506"
                 :progress "#070809" :section-title "#0a0b0c"
                 :graph-line "#0d0e0f")
        :enable t)
      (let ((css (css-text)))
        (dolist (color own)
          (is (not (search color css))))
        (dolist (color '("#010203" "#040506" "#070809" "#0a0b0c"
                         "#0d0e0f"))
          (is (search color css)))))))

(test the-rail-basket-and-dock-have-no-rule-by-default
  "As long as the roles of the rail, the basket and the dock are the
window's, there is no rule of theirs."
  (is (string= "" (yogi/ui/gtk/faces::area-css))))

(test a-theme-may-color-the-rail-the-basket-and-the-dock
  "A role that is not the window's has a rule, which is see-through as the
window is."
  (let ((old (setting :window-opacity)))
    (unwind-protect
         (with-theme
           (define-theme test-dusk
             :inherit nord-graphite
             :colors (:rail-bg "#101010" :dock-bg "#202020")
             :enable t)
           (setf (setting :window-opacity) 1)
           (let ((css (yogi/ui/gtk/faces::area-css)))
             (is (search ".rail {
  background-color: #101010;
}" css))
             (is (search ".dock {
  background-color: #202020;
}" css))
             (is (not (search ".basket-sidebar" css))))
           (setf (setting :window-opacity) 0.5)
           (is (search "background-color: alpha(#101010, 0.50);"
                       (yogi/ui/gtk/faces::area-css))))
      (setf (setting :window-opacity) old))))
