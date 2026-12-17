(defpackage :yogi/view/theme
  (:use :cl)
  (:import-from :yogi/view/palette
                #:nord-color
                #:nord-names)
  (:export #:theme-error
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
  (:documentation "The colors of the window, by what they are for, with no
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
    :css \".echo-area { font-style: italic; }\"
    :enable t)"))

(in-package :yogi/view/theme)


;;; Code:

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
    (:danger "The close button, while the pointer is over it.")
    (:danger-pressed "The close button, while it is pressed.")
    (:on-danger "What is written on the close button.")
    (:focus "The border that shows which part of the window has the keys.")
    (:handle "A divider or a scroll bar, while it is held or hovered."))
  "The roles a color has in the window, each with what it is for.")

(defun theme-roles ()
  "Return the roles that a theme gives colors to, as keywords."
  (mapcar #'first *roles*))

(defstruct (theme (:conc-name %theme-) (:copier nil))
  "A theme: its NAME, what it is, the theme it INHERITs from, or NIL, the
COLORS it changes, as a list of a role and a color, and the CSS it adds."
  (name :nord :type keyword :read-only t)
  (documentation "" :type string)
  (inherit nil)
  (colors '() :type list)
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
                        (member color (nord-names)))
              (theme-error "~S, the color of ~S, is neither a Nord ~
                            color, such as :NORD10, nor hex, such as ~
                            \"#5e81ac\"." color role))))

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
that is open shows it once it is told to (see YOGI/VIEW/GTK/STYLE:APPLY-THEME).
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

(defun theme-color (role &optional (name *current*))
  "Return the color of ROLE in the theme NAME, which is the current theme
unless given, as CSS text. A color in the theme itself is used, or else
the one it started from has, and so on. Signal a THEME-ERROR when ROLE is
none that there is."
  (unless (member role (theme-roles))
    (theme-error "~S is no role of a color, which are ~{~S~^, ~}." role
                 (theme-roles)))
  (let ((color (loop :for theme :in (reverse (chain name))
                     :do (let ((own (getf (%theme-colors theme) role)))
                           (when own (return own))))))
    (if (keywordp color)
        (nord-color color)
        color)))

(defun theme-css (&optional (name *current*))
  "Return the CSS that the theme NAME adds, which is the current theme
unless given, after what the themes it started from add."
  (format nil "~{~A~^~%~}"
          (remove "" (mapcar #'%theme-css (chain name))
                  :test #'string=)))

(register-theme :nord
                :documentation "Nord: a blue accent, on the theme of GTK."
                :colors '(:accent :nord10
                          :on-accent :nord6
                          :accent-text :nord9
                          :folder :nord13
                          :marked :nord13
                          :danger :nord11
                          :danger-pressed "#a14f57"
                          :on-danger :nord6
                          :focus :nord10
                          :handle :nord14))
