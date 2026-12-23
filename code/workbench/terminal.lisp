(defpackage :yogi/workbench/terminal
  (:use :cl)
  (:import-from :yogi/core/terminal
                #:+bold+
                #:+dim+
                #:+hidden+
                #:+inverse+
                #:+italic+
                #:+strike+
                #:+underline+
                #:attr-background
                #:attr-flag-p
                #:attr-foreground)
  (:export #:palette-color
           #:attr-style
           #:*default-foreground*
           #:*default-background*)
  (:documentation "How the cells of a terminal are colored, whatever draws
them: the colors of the palette of 256, and what an attribute of a cell comes
to, as the colors that text has and the flags of its style."))

(in-package :yogi/workbench/terminal)

;;; Code:

(defvar *default-foreground* "#d8dee9"
  "The color of text that has none set, which shows only when it is shown
with the colors swapped.")

(defvar *default-background* "#2e3440"
  "The color behind text that has none set, as for *DEFAULT-FOREGROUND*.")

(defparameter *ansi*
  #("#3b4252" "#bf616a" "#a3be8c" "#ebcb8b" "#81a1c1" "#b48ead" "#88c0d0"
    "#e5e9f0" "#4c566a" "#bf616a" "#a3be8c" "#ebcb8b" "#81a1c1" "#b48ead"
    "#8fbcbb" "#eceff4")
  "The first 16 colors of the palette, of the Nord palette.")

(defun palette-color (index)
  "Return the color INDEX, from 0 to 255, of the palette of 256, as #rrggbb.
The first 16 are the colors of the terminal, then a cube of 6 levels of each
of red, green and blue, then 24 grays."
  (cond ((< index 16) (aref *ansi* index))
        ((< index 232)
         (let* ((n (- index 16))
                (levels #(0 95 135 175 215 255)))
           (format nil "#~(~2,'0x~2,'0x~2,'0x~)"
                   (aref levels (floor n 36))
                   (aref levels (mod (floor n 6) 6))
                   (aref levels (mod n 6)))))
        (t (let ((gray (+ 8 (* 10 (- index 232)))))
             (format nil "#~(~2,'0x~2,'0x~2,'0x~)" gray gray gray)))))

(defun color-text (value)
  "Return the color VALUE of an attribute, as ATTR-FOREGROUND gives it, as
#rrggbb, or NIL for the default."
  (cond ((null value) nil)
        ((integerp value) (palette-color value))
        (t (format nil "#~(~2,'0x~2,'0x~2,'0x~)" (first value)
                   (second value) (third value)))))

(defun attr-style (attr)
  "Return what the attribute ATTR comes to, as a list of :FOREGROUND and
:BACKGROUND, each a color as #rrggbb, and :BOLD, :DIM, :ITALIC, :UNDERLINE
and :STRIKE, each true or not. A color that is not there is the default. The
colors are swapped for the attribute that says so, and the foreground is the
background for one that hides the text."
  (let ((foreground (color-text (attr-foreground attr)))
        (background (color-text (attr-background attr))))
    (when (attr-flag-p attr +inverse+)
      (psetf foreground (or background *default-background*)
             background (or foreground *default-foreground*)))
    (when (attr-flag-p attr +hidden+)
      (setf foreground (or background *default-background*)))
    (list :foreground foreground
          :background background
          :bold (attr-flag-p attr +bold+)
          :dim (attr-flag-p attr +dim+)
          :italic (attr-flag-p attr +italic+)
          :underline (attr-flag-p attr +underline+)
          :strike (attr-flag-p attr +strike+))))
