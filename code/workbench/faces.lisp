(defpackage :yogi/workbench/faces
  (:use :cl)
  (:import-from :yogi/core/files
                #:join-path)
  (:import-from :yogi/core/highlight
                #:token-kind-chain
                #:token-kinds)
  (:export #:*decoration-faces*
           #:define-decoration-face
           #:syntax-palette
           #:syntax-spec
           #:define-syntax-theme
           #:register-syntax
           #:icon-names
           #:icon-svg
           #:file-icon-name
           #:write-icons
           #:nord-color
           #:nord-names
           #:theme-error
           #:define-theme
           #:register-theme
           #:find-theme
           #:theme-names
           #:theme-roles
           #:theme-documentation
           #:current-theme
           #:use-theme
           #:theme-color
           #:theme-css)
  (:documentation "How yogi looks, whatever draws it: the colors of tokens, the
icons, the Nord colors and the themes made of them.

The colors of text, as names of colors: the color of
each kind of token, as the theme in use gives it (see SYNTAX-PALETTE), and
of each kind of decoration. What draws the text, whatever the toolkit,
takes the colors from here.

The icons that yogi draws for itself, so that the
buttons look the same whatever icon theme is in use. They are symbolic
icons, which take the color of the text, and are all of shapes that are
filled, as GTK does not color a line. They are kept here as SVG, which
any toolkit can draw, and WRITE-ICONS writes them to a directory in the
layout of an icon theme. The icons of the kinds of file, as the tree of
a project shows, are colored, as the explorer of VS Code has them, and
FILE-ICON-NAME says which a file has.

The Nord colors, by the names the Nord project gives
them, nord0 to nord15, so that a color can be asked for by name.

The colors of the window, by what they are for, with no
GTK in sight.

A theme gives a color to some of the roles a color has in the window:
:ACCENT, the color of what is selected or shows where the keys are for,
:ON-ACCENT, the color of what is written on it, and so on (see
THEME-ROLES). A color is a Nord color, as :NORD10, or CSS text, such as
\"#5e81ac\". A theme may add CSS of its own, for what the roles do not
reach. It starts from another theme, the one it INHERITs from, and says
only what is different, so a theme of one line may change the accent and
leave the rest as it was. Nord is the theme that all start from.

Themes are made with DEFINE-THEME, in the way a package is declared with
USE-PACKAGE, as keyword and value:

  (define-theme dusk
    :documentation \"Nord, with a warmer accent.\"
    :inherit nord
    :colors (:accent :nord12 :focus \"#d08770\")
    :css \".status-line { font-style: italic; }\"
    :enable t)"))

(in-package :yogi/workbench/faces)


;;; Code:

(defvar *decoration-faces* '()
  "The kind of each decoration that is colored and its color.")

(defun define-decoration-face (kind color)
  "Show the decorations of KIND in COLOR, the text of the range."
  (setf *decoration-faces*
        (cons (cons kind color)
              (remove kind *decoration-faces* :key #'car)))
  kind)


;;; Icons

(defparameter *icons*
  (list
   (cons "yogi-grid-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 1.5h9a2 2 0 0 1 2 2v9a2 2 "
          "0 0 1-2 2h-9a2 2 0 0 1-2-2v-9a2 2 0 0 1 2-2zm0 1.2a.8.8 0 0 "
          "0-.8.8v9a.8.8 0 0 0 .8.8h9a.8.8 0 0 0 .8-.8v-9a.8.8 0 0 "
          "0-.8-.8z'/>"
          "<path d='M7.4 2.7h1.2v10.6H7.4zM2.7 7.4h10.6v1.2H2.7z'/>"))
   (cons "yogi-page-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 2h9A1.5 1.5 0 0 1 14 3.5v9a"
          "1.5 1.5 0 0 1-1.5 1.5h-9A1.5 1.5 0 0 1 2 12.5v-9A1.5 1.5 0 0 "
          "1 3.5 2zm0 1.2a.3.3 0 0 0-.3.3V5h9.6V3.5a.3.3 0 0 0-.3-.3zM3.2 "
          "6.2v6.3c0 .17.13.3.3.3h9a.3.3 0 0 0 .3-.3V6.2z'/>"))
   (cons "yogi-cloud-symbolic"
         (concatenate
          'string
          "<path d='M4.6 12.5a3 3 0 0 1-.4-5.97A4 4 0 0 1 12 6.7a2.9 2.9 "
          "0 0 1-.3 5.8zm0-1.2h7.1a1.7 1.7 0 0 0 .2-3.4l-.6-.1-.1-.6a2.8 "
          "2.8 0 0 0-5.5-.3l-.2.8-.8.1a1.8 1.8 0 0 0 .1 3.5z' "
          "fill-rule='evenodd'/>"))
   (cons "yogi-open-changes-symbolic"
         (concatenate
          'string
          "<path d='M3 1.5h6.2L13 5.3V14.5H3zm1.2 1.2v10.6h7.6V5.8H8.7V2.7z"
          "M5.6 7.2h1.3V6h1.1v1.2h1.3v1.1H8v1.2H6.9V8.3H5.6zm0 3.4h4.4v1.1"
          "H5.6z' fill-rule='evenodd'/>"))
   (cons "yogi-more-symbolic"
         (concatenate
          'string
          "<circle cx='3' cy='8' r='1.3'/>"
          "<circle cx='8' cy='8' r='1.3'/>"
          "<circle cx='13' cy='8' r='1.3'/>"))
   (cons "yogi-history-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M8 1.5A6.5 6.5 0 1 0 8 14.5 "
          "6.5 6.5 0 1 0 8 1.5zM8 2.8A5.2 5.2 0 1 0 8 13.2 5.2 5.2 "
          "0 1 0 8 2.8z'/>"
          "<path d='M7.4 4.5h1.2v3h2.6v1.2H7.4z'/>"))
   (cons "yogi-controls-symbolic"
         (concatenate
          'string
          "<path d='M1.5 4.2h13v1.2h-13zM1.5 10.6h13v1.2h-13z'/>"
          "<circle cx='10.5' cy='4.8' r='2.2'/>"
          "<circle cx='5.5' cy='11.2' r='2.2'/>"))
   (cons "yogi-chevron-right-symbolic"
         "<path d='M5.6 3.4L10.2 8l-4.6 4.6-.9-.9L8.4 8 4.7 4.3z'/>")
   (cons "yogi-chevron-down-symbolic"
         "<path d='M3.4 5.6L8 10.2l4.6-4.6-.9-.9L8 8.4 4.3 4.7z'/>")
   (cons "yogi-replace-symbolic"
         (concatenate
          'string
          "<path d='M2 3.5h8v-2l4 3-4 3v-2H2z'/>"
          "<path d='M14 9.5H6v-2l-4 3 4 3v-2h8z'/>"))
   (cons "yogi-clear-symbolic"
         (concatenate
          'string
          "<path d='M3.5 2.6L8 7.1l4.5-4.5.9.9L8.9 8l4.5 4.5-.9.9L8 "
          "8.9l-4.5 4.5-.9-.9L7.1 8 2.6 3.5z'/>"))
   (cons "yogi-bookmark-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M4 1.5h8a1 1 0 0 1 1 1v12.2L8 "
          "11.2 3 14.7V2.5a1 1 0 0 1 1-1zM4.2 2.7v9.6L8 9.7l3.8 2.6V2.7z'/>"))
   (cons "yogi-bookmarked-symbolic"
         (concatenate
          'string
          "<path d='M4 1.5h8a1 1 0 0 1 1 1v12.2L8 11.2 3 14.7V2.5a1 1 0 "
          "0 1 1-1z'/>"))
   (cons "yogi-maximize-symbolic"
         (concatenate
          'string
          "<path d='M2 2h5v1.2H3.2V7H2zM9 2h5v5h-1.2V3.2H9zM2 9h1.2v3.8H7"
          "V14H2zM12.8 9H14v5H9v-1.2h3.8z'/>"))
   (cons "yogi-restore-symbolic"
         (concatenate
          'string
          "<path d='M5.8 2H7v5H2V5.8h3.8zM9 2h1.2v3.8H14V7H9zM2 9h5v5H5.8"
          "v-3.8H2zM9 9h5v1.2h-3.8V14H9z'/>"))
   (cons "yogi-collapse-symbolic"
         (concatenate
          'string
          "<path d='M3.4 7.4L8 2.8l4.6 4.6-.9.9L8 4.6 4.3 8.3z'/>"
          "<path d='M3.4 13.4L8 8.8l4.6 4.6-.9.9L8 10.6l-3.7 3.7z'/>"))
   (cons "yogi-new-file-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 1.5h6l3 3v4h-1.2V5.1H8.9V2.7"
          "H4.7v10.6h3.8v1.2h-5z'/>"
          "<path d='M12 9.6h1.2v2H15.2v1.2h-2v2H12v-2h-2v-1.2h2z'/>"))
   (cons "yogi-new-folder-symbolic"
         (concatenate
          'string
          "<path d='M1.5 3h5l1.5 1.5h6.5V8h-1.2V5.7H7.5L6 4.2H2.7v8.1h5.8"
          "v1.2H1.5z'/>"
          "<path d='M12 9.6h1.2v2H15.2v1.2h-2v2H12v-2h-2v-1.2h2z'/>"))
   (cons "yogi-refresh-symbolic"
         (concatenate
          'string
          "<path d='M13.4 8A5.4 5.4 0 1 1 11.8 4.2l1.1-1.1v3.4H9.5l1.3"
          "-1.3A4.2 4.2 0 1 0 12.2 8z'/>"))
   (cons "yogi-file-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3.5 1.5h6l3 3v10h-9z"
          "m1.2 1.2v10.6h6.6V5.1H8.9V2.7z'/>"))
   (cons "yogi-lambda-symbolic"
         (concatenate
          'string
          "<path d='M3 2h2l8 12h-2z'/>"
          "<path d='M3 14l4.3-6.6 1.2 1.8L5.2 14z'/>"))
   (cons "yogi-lisp-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='"
          "M7.44 15.49C7.41 15.48 7.28 15.47 7.15 15.45"
          "C6.02 15.31 4.84 14.85 3.88 14.17"
          "C3.14 13.66 2.30 12.75 1.83 11.96"
          "C1.59 11.55 1.31 10.99 1.23 10.72"
          "C1.21 10.68 1.18 10.60 1.16 10.54"
          "C1.07 10.35 0.88 9.62 0.81 9.21"
          "C0.74 8.78 0.71 7.62 0.76 7.11"
          "C0.82 6.51 1.00 5.80 1.29 5.03"
          "C1.48 4.54 1.94 3.75 2.37 3.19"
          "C2.63 2.85 3.66 1.88 3.76 1.88"
          "C3.77 1.88 3.80 1.86 3.82 1.83"
          "C3.97 1.66 4.87 1.18 5.45 0.96"
          "C6.90 0.40 8.65 0.35 10.07 0.82"
          "C10.50 0.96 10.98 1.16 11.15 1.26"
          "C11.18 1.28 11.26 1.32 11.34 1.36"
          "C11.51 1.43 12.28 1.94 12.51 2.12"
          "C12.73 2.30 13.43 3.02 13.62 3.26"
          "C14.77 4.73 15.32 6.41 15.27 8.31"
          "C15.24 9.73 14.81 11.06 14.00 12.30"
          "C13.94 12.40 13.86 12.51 13.82 12.56"
          "C13.78 12.60 13.74 12.67 13.72 12.70"
          "C13.51 13.03 12.69 13.82 12.23 14.13"
          "C12.11 14.22 11.96 14.32 11.90 14.37"
          "C11.70 14.50 11.18 14.78 10.84 14.93"
          "C10.32 15.16 9.60 15.36 8.95 15.45"
          "C8.73 15.48 7.59 15.51 7.44 15.49zM11.13 14.54"
          "C11.85 14.30 12.94 13.42 13.62 12.53"
          "C14.39 11.52 14.94 10.13 15.06 8.90"
          "C15.26 6.97 14.75 5.06 13.64 3.57"
          "C11.92 1.27 9.04 0.21 6.32 0.88"
          "C5.67 1.04 4.73 1.42 4.54 1.61L4.47 1.67L4.53 1.68"
          "C4.57 1.68 4.69 1.67 4.81 1.65"
          "C6.53 1.41 8.16 2.42 8.78 4.10"
          "C9.09 4.96 9.09 5.99 8.77 6.81"
          "C8.56 7.34 8.34 7.66 7.76 8.32"
          "C6.12 10.18 6.59 13.01 8.75 14.20"
          "C9.11 14.40 9.66 14.56 10.03 14.59"
          "C10.46 14.62 10.96 14.59 11.13 14.54zM6.50 12.61"
          "C6.50 12.60 6.45 12.52 6.39 12.44"
          "C6.26 12.27 5.96 11.82 5.87 11.67"
          "C5.83 11.61 5.75 11.47 5.69 11.37"
          "C5.25 10.65 5.16 9.90 5.40 9.02"
          "C5.55 8.50 5.83 7.72 6.09 7.12"
          "C6.32 6.60 6.99 5.26 7.18 4.96"
          "C7.23 4.89 7.25 4.83 7.24 4.82"
          "C7.23 4.81 6.05 4.75 6.04 4.77"
          "C6.02 4.79 5.66 5.43 5.55 5.64"
          "C5.08 6.51 4.46 7.85 4.33 8.32"
          "C4.31 8.37 4.29 8.41 4.28 8.41"
          "C4.21 8.41 3.56 6.61 3.19 5.38"
          "C3.09 5.05 3.00 4.77 3.00 4.77"
          "C2.98 4.75 2.31 4.74 2.10 4.76L1.90 4.77L1.90 4.85"
          "C1.90 4.94 2.10 5.61 2.33 6.28"
          "C3.02 8.39 3.99 10.59 4.78 11.85"
          "C4.89 12.02 5.01 12.22 5.06 12.30"
          "C5.25 12.61 5.24 12.59 5.34 12.60"
          "C5.40 12.60 5.59 12.60 5.76 12.61"
          "C6.31 12.63 6.50 12.63 6.50 12.61zM8.47 11.35"
          "C8.47 11.34 8.53 11.25 8.60 11.13"
          "C8.75 10.87 9.42 9.55 9.61 9.12"
          "C9.88 8.51 10.24 7.51 10.34 7.07"
          "C10.48 6.49 10.49 5.89 10.35 5.43"
          "C10.25 5.11 9.80 4.32 9.36 3.73"
          "C9.28 3.62 9.21 3.52 9.21 3.51"
          "C9.21 3.49 10.44 3.52 10.46 3.55"
          "C10.55 3.64 11.21 4.75 11.49 5.29"
          "C11.67 5.63 11.77 5.84 12.20 6.76"
          "C12.71 7.88 13.24 9.28 13.70 10.77"
          "C13.86 11.28 13.86 11.33 13.80 11.34"
          "C13.78 11.35 13.53 11.35 13.24 11.35L12.73 11.34"
          "L12.68 11.15C12.30 9.86 11.50 7.69 11.42 7.74"
          "C11.40 7.75 11.35 7.87 11.16 8.40"
          "C11.02 8.75 10.80 9.27 10.57 9.73"
          "C10.36 10.17 9.77 11.25 9.72 11.31L9.68 11.35L9.08 11.35"
          "C8.75 11.35 8.47 11.35 8.47 11.35z"
          "'/>"))
   (cons "yogi-stage-symbolic"
         "<path d='M7.2 2.5h1.6v4.7h4.7v1.6H8.8v4.7H7.2V8.8H2.5V7.2h4.7z'/>")
   (cons "yogi-discard-symbolic"
         (concatenate
          'string
          "<path d='M5.90 2.81A5.6 5.6 0 1 1 2.59 9.45L4.04 9.06A4.1 4.1 "
          "0 1 0 6.46 4.20Z'/>"
          "<path d='M5.28 1.28L3.40 4.63L7.08 5.73Z'/>"))
   (cons "yogi-unstage-symbolic"
         "<path d='M2.5 7.2h11v1.6h-11z'/>")
   (cons "yogi-open-file-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3 1h6.5L14 5.5V15H3zM4.5 "
          "2.5v11h8V6.5H8V2.5z"
          "M6 9.5h3.2L8 8.3l.8-.8 2.6 2.5-2.6 2.5-.8-.8 1.2-1.2H6z'/>"))
   (cons "yogi-branch-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M4.5 1.5a2 2 0 1 0 0 4 2 2 0 1 0 "
          "0-4zm0 1.1a.9.9 0 1 1 0 1.8.9.9 0 1 1 0-1.8z'/>"
          "<path fill-rule='evenodd' d='M4.5 10.5a2 2 0 1 0 0 4 2 2 0 1 0 "
          "0-4zm0 1.1a.9.9 0 1 1 0 1.8.9.9 0 1 1 0-1.8z'/>"
          "<path fill-rule='evenodd' d='M11.5 3a2 2 0 1 0 0 4 2 2 0 1 0 "
          "0-4zm0 1.1a.9.9 0 1 1 0 1.8.9.9 0 1 1 0-1.8z'/>"
          "<path d='M4 5.5h1v5H4z'/>"
          "<path d='M11 7h1v.5c0 1.5-2 2-7 2.3V8.7c4.2-.3 6-.6 6-1.6z'/>"))
   (cons "yogi-folder-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M1.5 2.5h4.2l1.5 1.7h7.3v9.3h-13z"
          "m1.2 1.2v8.6h10.6V5.4H6.7L5.2 3.7z'/>"))
   (cons "yogi-search-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M6.5 1.5a5 5 0 1 0 0 10 5 5 0 1 "
          "0 0-10zm0 1.2a3.8 3.8 0 1 1 0 7.6 3.8 3.8 0 1 1 0-7.6z'/>"
          "<path d='M9.6 10.5l.9-.9 4 4-.9.9z'/>"))
   (cons "yogi-context-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M8 .8l6.5 3.8L8 8.4 1.5 4.6z"
          "M8 2.4L4.3 4.6 8 6.8l3.7-2.2z'/>"
          "<path d='M1.5 7.4L8 10.9l6.5-3.5v1.3L8 12.2 1.5 8.7z'/>"
          "<path d='M1.5 10.4L8 13.9l6.5-3.5v1.3L8 15.2l-6.5-3.5z'/>"))
   (cons "yogi-buffers-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M5.5 5.5h8v8h-8zm1.2 1.2v5.6h5.6"
          "V6.7z'/>"
          "<path d='M2.5 2.5h8v1.2H3.7v6.8H2.5z'/>"))
   (cons "yogi-extensions-symbolic"
         (concatenate
          'string
          "<path d='M2 2h5v5H2zM2 9h5v5H2zM9 9h5v5H9z'/>"
          "<path d='M11.5 1l3.5 3.5-3.5 3.5L8 4.5z'/>"))
   (cons "yogi-user-symbolic"
         (concatenate
          'string
          "<circle cx='8' cy='5' r='2.8'/>"
          "<path d='M2.5 14c0-3 2.5-4.6 5.5-4.6s5.5 1.6 5.5 4.6z'/>"))
   (cons "yogi-settings-symbolic"
         (apply #'concatenate
                'string
                "<path fill-rule='evenodd' d='M8 3.4a4.6 4.6 0 1 0 0 9.2 "
                "4.6 4.6 0 1 0 0-9.2zm0 2.6a2 2 0 1 1 0 4 2 2 0 1 1 0-4z'/>"
                (loop :for angle :from 0 :below 360 :by 45
                      :collect (format nil "<path d='M7 1h2v3H7z' ~
                                            transform='rotate(~D 8 8)'/>"
                                       angle))))
   (cons "yogi-bell-symbolic"
         (concatenate
          'string
          "<path d='M8 1.5a.9.9 0 0 1 .9.9v.5A4.3 4.3 0 0 1 12.3 7v2.6"
          "l1.2 1.7v.6H2.5v-.6l1.2-1.7V7a4.3 4.3 0 0 1 3.4-4.1v-.5A.9.9 "
          "0 0 1 8 1.5z'/>"
          "<path d='M6.4 12.6h3.2a1.6 1.6 0 0 1-3.2 0z'/>"))
   (cons "yogi-bell-dot-symbolic"
         (concatenate
          'string
          "<path d='M8 1.5a.9.9 0 0 1 .9.9v.5A4.3 4.3 0 0 1 12.3 7v2.6"
          "l1.2 1.7v.6H2.5v-.6l1.2-1.7V7a4.3 4.3 0 0 1 3.4-4.1v-.5A.9.9 "
          "0 0 1 8 1.5z'/>"
          "<path d='M6.4 12.6h3.2a1.6 1.6 0 0 1-3.2 0z'/>"
          "<circle cx='12.6' cy='3.4' r='2.4'/>"))
   (cons "yogi-echo-symbolic"
         (concatenate
          'string
          "<path d='M3 2.5h10a1.5 1.5 0 0 1 1.5 1.5v6a1.5 1.5 0 0 1-1.5 "
          "1.5H8.6L5 14.2v-2.7H3A1.5 1.5 0 0 1 1.5 10V4A1.5 1.5 0 0 1 3 "
          "2.5z'/>"))
   (cons "yogi-arrow-left-symbolic"
         (concatenate
          'string
          "<path d='M7.2 3.2L2.4 8l4.8 4.8.9-.9L4.9 8.6h8.7V7.4H4.9l3.2"
          "-3.3z'/>"))
   (cons "yogi-arrow-right-symbolic"
         (concatenate
          'string
          "<path d='M8.8 3.2L13.6 8l-4.8 4.8-.9-.9 3.2-3.3H2.4V7.4h8.7"
          "L7.9 4.1z'/>"))
   (cons "yogi-arrow-up-symbolic"
         (concatenate
          'string
          "<path d='M3.2 7.2L8 2.4l4.8 4.8-.9.9L8.6 4.9v8.7H7.4V4.9L4.1 "
          "8.1z'/>"))
   (cons "yogi-arrow-down-symbolic"
         (concatenate
          'string
          "<path transform='rotate(180 8 8)' d='M3.2 7.2L8 2.4l4.8 "
          "4.8-.9.9L8.6 4.9v8.7H7.4V4.9L4.1 8.1z'/>"))
   (cons "yogi-lock-symbolic"
         (concatenate
          'string
          "<path d='M4 7h8a1 1 0 0 1 1 1v5a1 1 0 0 1-1 1H4a1 1 0 0 "
          "1-1-1V8a1 1 0 0 1 1-1z'/>"
          "<path d='M5.2 7.2V5a2.8 2.8 0 0 1 5.6 0v2.2H9.6V5a1.6 1.6 0 "
          "0 0-3.2 0v2.2z'/>"))
   (cons "yogi-save-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M3 2h8.6L14 4.4V13a1 1 0 0 1-1 "
          "1H3a1 1 0 0 1-1-1V3a1 1 0 0 1 1-1zm1.5 1.2v3h5.6v-3zM4 "
          "9.5v3.3h8V9.5z'/>"))
   (cons "yogi-check-symbolic"
         "<path d='M6.3 11.8L2.8 8.3l1-1 2.5 2.5 5.9-5.9 1 1z'/>")
   (cons "yogi-cross-symbolic"
         (concatenate
          'string
          "<path d='M4.3 3.4L8 7.1l3.7-3.7.9.9L8.9 8l3.7 3.7-.9.9L8 "
          "8.9l-3.7 3.7-.9-.9L7.1 8 3.4 4.3z'/>"))
   (cons "yogi-edit-symbolic"
         (concatenate
          'string
          "<path fill-rule='evenodd' d='M11.3 1.8l2.9 2.9-8.2 8.2-3.6 "
          ".7.7-3.6zm0 1.7L3.9 10.9l-.3 1.5 1.5-.3 7.4-7.4z'/>")))
  "The icons, as pairs of a name and what goes inside the SVG.")

(defparameter *page*
  (concatenate
   'string
   "<path fill-rule='evenodd' d='M3.5 1.5h6l3 3v10h-9z"
   "m1.2 1.2v10.6h6.6V5.1H8.9V2.7z'/>")
  "The outline of a page, which each icon of a kind of file has.")

(defparameter *file-kinds*
  `(("lisp" "#e0a8e8" ,(concatenate
                        'string
                        "<g transform='translate(3.4 6) scale(.55)'>"
                        "<path d='M3 2h2l8 12h-2z'/>"
                        "<path d='M3 14l4.3-6.6 1.2 1.8L5.2 14z'/></g>"))
    ("scheme" "#e8b068" ,(concatenate
                          'string
                          "<g transform='translate(3.4 6) scale(.55)'>"
                          "<path d='M3 2h2l8 12h-2z'/>"
                          "<path d='M3 14l4.3-6.6 1.2 1.8L5.2 14z'/></g>"))
    ("markdown" "#80a8c8"
     "<path d='M7.4 6.5h1.2v3.2l1.3-1.3.8.8L8 12 5.3 9.2l.8-.8 1.3 1.3z'/>")
    ("text" "#b0b0b0"
     "<path d='M5 7h6v1H5zM5 9h6v1H5zM5 11h4v1H5z'/>")
    ("config" "#f8d078"
     ,(concatenate
       'string
       "<g id='b'><path d='M6.6 6.5c-1 0-1.4.5-1.4 1.3v.7c0 .5-.3.8-.8.9v"
       ".2c.5.1.8.4.8.9v.7c0 .8.4 1.3 1.4 1.3v-.8c-.4 0-.5-.2-.5-.6v-.8c0"
       "-.5-.2-.8-.6-1 .4-.2.6-.5.6-1v-.8c0-.4.1-.6.5-.6z'/></g>"
       "<use href='#b' transform='translate(16 0) scale(-1 1)'/>"))
    ("shell" "#b0c870"
     "<path d='M4.8 6.8l2.6 2.2-2.6 2.2-.8-.9L5.8 9 4 7.7zM8 11h3.2v1.1H8z'/>")
    ("code" "#b8d0f8"
     ,(concatenate
       'string
       "<path d='M6.6 6.6L4.4 9l2.2 2.4.8-.8L6 9l1.4-1.6zM9.4 6.6l2.2 "
       "2.4-2.2 2.4-.8-.8L10 9 8.6 7.4z'/>"))
    ("image" "#7fd1c8"
     ,(concatenate
       'string
       "<path d='M4.7 12.5l2-3 1.5 1.8 1.3-1.6 1.8 2.8z'/>"
       "<circle cx='9.8' cy='7.6' r='.9'/>"))
    ("pdf" "#e07070" "<path d='M5 7h6v5H5z'/>")
    ("archive" "#c09060"
     ,(concatenate
       'string
       "<path d='M7.4 6h1.2v1H7.4zM8.6 7h1.2v1H8.6zM7.4 8h1.2v1H7.4z"
       "M8.6 9h1.2v1H8.6zM7.4 10h1.2v2H7.4z'/>"))
    ("table" "#90c878"
     ,(concatenate
       'string
       "<path fill-rule='evenodd' d='M5 7h6v5H5zM6 8v1h1.8V8zM8.8 8v1H10V8"
       "zM6 10v1h1.8v-1zM8.8 10v1H10v-1z'/>")))
  "The kinds of file that have an icon: the name, the color and the mark on
the page of each.")

(defparameter *file-extensions*
  '(("lisp" "lisp" "lsp" "cl" "asd" "asdf" "el" "sexp")
    ("scheme" "scm" "ss" "sld")
    ("markdown" "md" "markdown")
    ("text" "txt" "org" "log" "rst")
    ("config" "json" "yaml" "yml" "toml" "ini" "conf" "cfg" "xml" "lock")
    ("shell" "sh" "bash" "zsh" "fish")
    ("code" "c" "h" "cc" "cpp" "hpp" "py" "rs" "go" "js" "ts" "css"
     "html" "java")
    ("image" "png" "jpg" "jpeg" "gif" "svg" "webp" "bmp")
    ("pdf" "pdf")
    ("archive" "zip" "tar" "gz" "xz" "zst" "bz2" "7z")
    ("table" "csv" "tsv"))
  "For each kind of file, the file types that are of it.")

(defparameter *file-names*
  '(("LICENSE" . "text") ("COPYING" . "text") ("README" . "text")
    ("Makefile" . "shell") ("manifest.scm" . "scheme"))
  "The files that have the icon of a kind whatever their type.")

(defun file-icon-name (name)
  "Return the name of the icon of the file called NAME: of its kind, by its
name or else its type, or the plain icon of a file when it is of none."
  (let* ((kind (or (cdr (assoc name *file-names* :test #'string=))
                   (let ((dot (position #\. name :from-end t)))
                     (and dot (plusp dot)
                          (car (find (subseq name (1+ dot))
                                     *file-extensions*
                                     :key #'cdr
                                     :test (lambda (type types)
                                             (member type types
                                                     :test
                                                     #'string-equal)))))))))
    (if kind
        (format nil "yogi-file-~A" kind)
        "yogi-file-symbolic")))

(defun file-icons ()
  "Return the colored icons of the kinds of file, as pairs of a name and
what goes inside the SVG."
  (loop :for (kind color mark) :in *file-kinds*
        :collect (cons (format nil "yogi-file-~A" kind)
                       (format nil "<g fill='~A'>~A~A</g>"
                               color *page* mark))))

(defun icon-names ()
  "Return the names of the icons that yogi draws."
  (append (mapcar #'car *icons*) (mapcar #'car (file-icons))))

(defun icon-svg (name)
  "Return the SVG of the icon NAME, as text, or NIL if there is none."
  (let ((icon (or (assoc name *icons* :test #'string=)
                  (assoc name (file-icons) :test #'string=))))
    (and icon
         (format nil "<svg xmlns='http://www.w3.org/2000/svg' ~
                      width='16' height='16' viewBox='0 0 16 16'>~
                      ~A</svg>~%"
                 (cdr icon)))))

(defun write-icons (directory)
  "Write the icons as files under DIRECTORY, in the layout of an icon
theme, and return the names of the files."
  (loop :for name :in (icon-names)
        :for file := (join-path directory
                                (format nil "hicolor/scalable/actions/~A.svg"
                                        name))
        :do (ensure-directories-exist file)
            (with-open-file (out file :direction :output
                                      :if-exists :supersede)
              (write-string (icon-svg name) out))
        :collect file))


;;; Palette

(defparameter *nord*
  '((:nord0 . "#2e3440") (:nord1 . "#3b4252") (:nord2 . "#434c5e")
    (:nord3 . "#4c566a") (:nord4 . "#d8dee9") (:nord5 . "#e5e9f0")
    (:nord6 . "#eceff4") (:nord7 . "#8fbcbb") (:nord8 . "#88c0d0")
    (:nord9 . "#81a1c1") (:nord10 . "#5e81ac") (:nord11 . "#bf616a")
    (:nord12 . "#d08770") (:nord13 . "#ebcb8b") (:nord14 . "#a3be8c")
    (:nord15 . "#b48ead"))
  "The Nord palette: Polar Night (0 to 3), Snow Storm (4 to 6), Frost (7
to 10) and Aurora (11 to 15, which are red, orange, yellow, green and
purple).")

(defun nord-names ()
  "Return the names of the Nord colors, nord0 first."
  (mapcar #'car *nord*))

(defun nord-color (name)
  "Return the Nord color NAME, a keyword such as :NORD10, as CSS text,
for instance #5e81ac. Signal an error when there is no such color."
  (or (cdr (assoc name *nord*))
      (error "No Nord color is called ~S." name)))


;;; Theme

(define-condition theme-error (simple-error) ()
  (:documentation "A theme that cannot be made or used: a role there is
none of, a color that is not one, or a theme that is not there."))

(defun theme-error (control &rest arguments)
  "Signal a THEME-ERROR, with the message that the format control CONTROL
makes of ARGUMENTS."
  (error 'theme-error :format-control control
                      :format-arguments arguments))

(defparameter *roles*
  '((:accent "What is selected, and the accent of the window.")
    (:on-accent "What is written on the accent.")
    (:accent-text "The accent as the color of text, as of the place in the
rail.")
    (:folder "The icon of a folder.")
    (:marked "The tint of the rows that are marked.")
    (:flagged "The tint of the rows that are flagged for deletion.")
    (:arrived "The tint of the rows that were just moved or copied.")
    (:danger "The close button, while the pointer is over it.")
    (:danger-pressed "The close button, while it is pressed.")
    (:on-danger "What is written on the close button.")
    (:focus "The border that shows which part of the window has the keys.")
    (:handle "A divider or a scroll bar, while it is held or hovered.")
    (:edit "The border of a name typed in the listing, and what is
selected in it.")
    (:on-edit "The text that is selected in a name typed in the
listing.")
    (:window-bg "The background of the window: the header, the rail, the
sidebar and the dock.")
    (:editor-bg "The background of the text of an editor, a shade
lighter than the window.")
    (:pane-bg "The background of a listing, lighter than the editor.")
    (:rail-bg "The background of the rail, the window's own unless a theme
gives it one.")
    (:basket-bg "The background of the basket, the window's own unless a
theme gives it one.")
    (:dock-bg "The background of the dock, the window's own unless a theme
gives it one.")
    (:muted-text "The text of a hint, as in the splash.")
    (:accent-hover "The accent of a button while the pointer is over it.")
    (:progress "The bar that shows work going on.")
    (:section-title "The title of a section of a basket, and what marks
the tab of the dock that is shown.")
    (:sidebar-title "The title of a sidebar.")
    (:subsection-title "The title of a part of a section.")
    (:caption "The caption of a diff.")
    (:graph-line "The line and the dots of the graph, and the head.")
    (:on-graph-line "What is written on the head of the graph.")
    (:ref-branch "The branches that the graph shows.")
    (:ref-remote "The remotes that the graph shows.")
    (:match "The text that a search found, in the files and in the status.")
    (:match-file "The name of a file that has matches.")
    (:match-count "The count of matches of a file, and of files."))
  "The roles a color has in the window, each with what it is for.")

(defun theme-roles ()
  "Return the roles that a theme gives colors to, as keywords."
  (mapcar #'first *roles*))

(defstruct (theme (:conc-name %theme-) (:copier nil))
  "A theme: its NAME, what it is, the theme it INHERITs from, or NIL, the
COLORS it changes, as a list of a role and a color, the SYNTAX colors of
the kinds of token, as a list of the kind and what SYNTAX-SPEC returns,
and the CSS it adds."
  (name :nord :type keyword :read-only t)
  (documentation "" :type string)
  (inherit nil)
  (colors '() :type list)
  (syntax '() :type list)
  (css "" :type string))

(defvar *themes* (make-hash-table :test #'eq)
  "The themes there are, by name.")

(defvar *current* :nord
  "The name of the theme that the window uses.")

(defun find-theme (name)
  "Return the theme NAME, a keyword, or NIL when there is none."
  (gethash name *themes*))

(defun theme-names ()
  "Return the names of the themes, sorted."
  (sort (loop :for name :being :the :hash-keys :of *themes*
              :collect name)
        #'string<))

(defun theme-documentation (name)
  "Return what the theme NAME is, as text, or NIL if there is none."
  (let ((theme (find-theme name)))
    (and theme (%theme-documentation theme))))

(defun current-theme ()
  "Return the name of the theme that the window uses."
  *current*)

(defun color-text-p (text)
  "True when TEXT is a color as CSS writes it in hex: # and three, four,
six or eight hexadecimal digits."
  (and (stringp text)
       (member (length text) '(4 5 7 9))
       (char= (char text 0) #\#)
       (every (lambda (char) (digit-char-p char 16)) (subseq text 1))))

(defun check-colors (colors)
  "Signal a THEME-ERROR unless COLORS is a list of roles and colors, each
role one there is, and each color a Nord color or CSS in hex."
  (unless (evenp (length colors))
    (theme-error "The colors of a theme go in pairs of a role and a ~
                  color, and ~S does not." colors))
  (loop :for (role color) :on colors :by #'cddr
        :do (unless (member role (theme-roles))
              (theme-error "~S is no role of a color, which are ~
                            ~{~S~^, ~}." role (theme-roles)))
            (unless (or (color-text-p color)
                        (member color (nord-names))
                        (member color (theme-roles)))
              (theme-error "~S, the color of ~S, is neither a Nord ~
                            color, such as :NORD10, nor hex, such as ~
                            \"#5e81ac\", nor another role." color
                           role))))

(defun register-theme (name &key (documentation "") (inherit :nord)
                              colors (css ""))
  "Make the theme NAME, a keyword, or replace the one that is there, which
INHERITs from the theme of that name, :NORD unless given, and changes the
COLORS, a list of roles and colors, and adds the CSS. Signal a THEME-ERROR
for a role or a color that is none, or when INHERIT is no theme there is.
Return NAME."
  (check-type name keyword)
  (check-colors colors)
  (when (and inherit (not (eq name :nord)) (null (find-theme inherit)))
    (theme-error "There is no theme ~S to inherit from." inherit))
  (when (eq inherit name)
    (setf inherit nil))
  (setf (gethash name *themes*)
        (make-theme :name name
                    :documentation documentation
                    :inherit (if (eq name :nord) nil inherit)
                    :colors (copy-list colors)
                    :css css))
  name)

(defmacro define-theme (name &key (documentation "") (inherit 'nord)
                               colors (css "") enable)
  "Define the theme NAME, a symbol, as REGISTER-THEME makes one, but with
the names written bare, as USE-PACKAGE writes its keywords: INHERIT is the
symbol of a theme, COLORS a list that is not evaluated, and CSS and
DOCUMENTATION evaluate to text. A true ENABLE has the window use the
theme at once. Return the name, as a keyword."
  (flet ((keyword-of (symbol)
           (intern (symbol-name symbol) :keyword)))
    `(progn
       (register-theme ,(keyword-of name)
                       :documentation ,documentation
                       :inherit ,(and inherit (keyword-of inherit))
                       :colors ',colors
                       :css ,css)
       ,@(when enable
           `((use-theme ,(keyword-of name))))
       ,(keyword-of name))))

(defun use-theme (name)
  "Have the window use the theme NAME, a keyword or a symbol. A window
that is open shows it once it is told to (see YOGI/UI/GTK/FACES:APPLY-THEME).
Signal a THEME-ERROR when there is no such theme. Return NAME."
  (let ((name (if (keywordp name)
                  name
                  (intern (symbol-name name) :keyword))))
    (unless (find-theme name)
      (theme-error "There is no theme ~S, only ~{~S~^, ~}." name
                   (theme-names)))
    (setf *current* name)))

(defun chain (name)
  "Return the themes that make up the theme NAME, the one it started from
first and NAME last."
  (let ((seen '())
        (themes '()))
    (loop :for theme := (find-theme name)
            :then (and (%theme-inherit theme)
                       (find-theme (%theme-inherit theme)))
          :while (and theme (not (member (%theme-name theme) seen)))
          :do (push (%theme-name theme) seen)
              (push theme themes))
    themes))

(defun own-color (role name)
  "Return what the theme NAME says the color of ROLE is, or the theme it
started from does, and so on: a Nord color, hex text, a role or NIL."
  (loop :for theme :in (reverse (chain name))
        :do (let ((own (getf (%theme-colors theme) role)))
              (when own (return own)))))

(defun theme-color (role &optional (name *current*))
  "Return the color of ROLE in the theme NAME, which is the current theme
unless given, as CSS text. A color in the theme itself is used, or else
the one it started from has, and so on. A role that has another role
for its color has the color of that one. Signal a THEME-ERROR when ROLE is
none that there is, or the roles name each other in a circle."
  (unless (member role (theme-roles))
    (theme-error "~S is no role of a color, which are ~{~S~^, ~}." role
                 (theme-roles)))
  (let ((color (own-color role name))
        (seen (list role)))
    (loop :while (and (keywordp color) (member color (theme-roles)))
          :do (when (member color seen)
                (theme-error "The roles ~{~S~^, ~} are each other's ~
                              color." (reverse seen)))
              (push color seen)
              (setf color (own-color color name)))
    (if (keywordp color)
        (nord-color color)
        color)))

(defun theme-css (&optional (name *current*))
  "Return the CSS that the theme NAME adds, which is the current theme
unless given, after what the themes it started from add."
  (format nil "~{~A~^~%~}"
          (remove "" (mapcar #'%theme-css (chain name))
                  :test #'string=)))

;;; Syntax

(defun syntax-color (color)
  "Return COLOR, a Nord color or CSS in hex, as CSS text, or signal a
THEME-ERROR."
  (cond ((color-text-p color) color)
        ((member color (nord-names)) (nord-color color))
        (t (theme-error "~S is neither a Nord color, such as :NORD10, ~
                         nor hex, such as \"#5e81ac\"." color))))

(defun syntax-entry (entry)
  "Return what a theme keeps of ENTRY, a list of a kind of token, its
color and :BOLD or :ITALIC if it is to be: the kind and the color when
there is no more, as a dotted pair, and else the kind, the color and the
words. Signal a THEME-ERROR for what is not so."
  (destructuring-bind (&optional kind color &rest words) entry
    (unless (keywordp kind)
      (theme-error "~S is no kind of token, which is a keyword." kind))
    (let ((color (syntax-color color)))
      (dolist (word words)
        (unless (member word '(:bold :italic))
          (theme-error "~S, with the color of ~S, is neither :BOLD nor ~
                        :ITALIC." word kind)))
      (if words
          (list* kind color (remove-duplicates words))
          (cons kind color)))))

(defun register-syntax (name entries)
  "Give the theme NAME, a keyword, the colors of the kinds of token that
ENTRIES has, each a list of the kind, a color, a Nord color or CSS in hex,
and :BOLD or :ITALIC if the kind is to be, in place of those it had. A
kind that is not here has the color of the kind it is a kind of (see
YOGI/CORE/HIGHLIGHT:DEFINE-TOKEN-KIND), or else the color that the theme
it started from gives it. Signal a THEME-ERROR for a theme that is not
there, or an entry that is none. Return NAME."
  (let ((theme (find-theme name)))
    (unless theme
      (theme-error "There is no theme ~S to give colors to the syntax of."
                   name))
    (setf (%theme-syntax theme) (mapcar #'syntax-entry entries))
    name))

(defmacro define-syntax-theme (name &body entries)
  "Give the theme NAME, a symbol of a theme made with DEFINE-THEME, the
colors of the kinds of token that ENTRIES has, as REGISTER-SYNTAX does,
but with nothing evaluated:

  (define-syntax-theme dusk
    (:comment \"#707070\")
    (:heading :nord12 :bold))

Return the name, as a keyword."
  `(register-syntax ,(intern (symbol-name name) :keyword) ',entries))

(defun syntax-spec (kind &optional (name *current*))
  "Return the color of the kind of token KIND in the theme NAME, which is
the current theme unless given: CSS text, or a list of that and :BOLD
or :ITALIC; or NIL when no color is given to it. The theme itself says
first, for KIND and then for the kinds it is a kind of, the most
particular first, and then the theme it started from does, and so on."
  (let ((kinds (token-kind-chain kind)))
    (loop :for theme :in (reverse (chain name))
          :do (loop :for each :in kinds
                    :do (let ((entry (assoc each (%theme-syntax theme))))
                          (when entry
                            (return-from syntax-spec (cdr entry))))))))

(defun syntax-palette (&optional (name *current*))
  "Return the color of each kind of token that has one in the theme NAME,
which is the current theme unless given, in the order the kinds were
made, as a list of the kind and what SYNTAX-SPEC returns for it."
  (loop :for kind :in (token-kinds)
        :for spec := (syntax-spec kind name)
        :when spec
          :collect (cons kind spec)))


;;; Nord

(register-theme :nord
                :documentation "Nord, as its makers have it: the Polar
Night for the window, a blue accent, on the theme of GTK."
                :colors '(:accent :nord10
                          :on-accent :nord6
                          :accent-text :nord9
                          :folder :nord13
                          :marked :nord13
                          :flagged :nord11
                          :arrived :nord14
                          :danger :nord11
                          :danger-pressed "#a14f57"
                          :on-danger :nord6
                          :focus :nord10
                          :handle :nord14
                          :edit :nord14
                          :on-edit :nord0
                          :window-bg :nord0
                          :editor-bg :nord1
                          :pane-bg :nord2
                          :rail-bg :window-bg
                          :basket-bg :window-bg
                          :dock-bg :window-bg
                          :muted-text :nord4
                          :accent-hover :nord9
                          :progress :nord9
                          :section-title :nord8
                          :sidebar-title :nord14
                          :subsection-title :nord7
                          :caption "#9aa7bf"
                          :graph-line :nord12
                          :on-graph-line :nord0
                          :ref-branch :nord10
                          :ref-remote :nord15
                          :match :nord10
                          :match-file :nord12
                          :match-count :nord14))

(define-syntax-theme nord
  (:comment "#616e88")
  (:string :nord14)
  (:number :nord15)
  (:constant :nord15)
  (:keyword :nord9)
  (:function :nord8)
  (:type :nord7)
  (:operator :nord9)
  (:punctuation :nord4)
  (:preprocessor :nord10)
  (:heading :nord8 :bold)
  (:strong :nord13 :bold)
  (:emphasis :nord15 :italic)
  (:code :nord14)
  (:markup :nord9)
  (:link :nord8))
