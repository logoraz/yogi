(defpackage :yogi/tests/view/gtk/style
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/palette
                #:nord-color)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/view/gtk/style
                #:css-text
                #:window-translucent-p)
  (:import-from :yogi/view/theme
                #:define-theme
                #:use-theme)
  (:documentation "Tests for YOGI/VIEW/GTK/STYLE, the parts that need no
display."))

(in-package :yogi/tests/view/gtk/style)

(in-suite view-suite)


;;; Code:

(test css-text
  "The accent is Nord blue, and the close button is Nord red."
  (let ((css (css-text)))
    (is (search (format nil "@define-color accent_bg_color ~A;"
                        (nord-color :nord10))
                css))
    (is (search (format nil "background: ~A;" (nord-color :nord11)) css))
    (is (not (search "~A" css)))))

(test css-text-panes
  "The panes are set apart by thin lines, and the selected row of the
focused one has an accent border."
  (let ((css (css-text)))
    (is (search "paned > separator {" css))
    (is (search ".shelf.focused row:selected {" css))
    (is (search (format nil "  border-color: ~A;" (nord-color :nord10))
                css))
    (is (search ".pane.inactive listview > row:selected" css))
    (is (search ".shelf list row:hover," css))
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

(test css-text-address-bar
  "The address bar is a pill, and no row has a focus ring."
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
    (use-theme :nord)
    (remhash :test-style yogi/view/theme::*themes*)))


(test window-opacity
  "Opacity below 1 adds the see-through rules; 1 adds none."
  (let ((old (setting :window-opacity)))
    (unwind-protect
         (progn
           (setf (setting :window-opacity) 1)
           (is (not (window-translucent-p)))
           (is (not (search "window.background" (css-text))))
           (setf (setting :window-opacity) 0.5)
           (is (window-translucent-p))
           (is (search "alpha(@theme_bg_color, 0.50)" (css-text)))
           (is (search "textview.view > text" (css-text))))
      (setf (setting :window-opacity) old))))
