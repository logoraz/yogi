(defpackage :yogi/view/palette
  (:use :cl)
  (:export #:nord-color
           #:nord-names)
  (:documentation "The Nord colors, by the names the Nord project gives
them, nord0 to nord15, so that a color can be asked for by name."))

(in-package :yogi/view/palette)


;;; Code:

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
