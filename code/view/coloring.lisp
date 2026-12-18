(defpackage :yogi/view/coloring
  (:use :cl)
  (:export #:*palettes*
           #:*decoration-faces*
           #:define-palette
           #:define-decoration-face)
  (:documentation "The colors of text, as names of colors: the color of
each kind of token of a lexer, and of each kind of decoration. What draws
the text, whatever the toolkit, takes the colors from here."))

(in-package :yogi/view/coloring)


;;; Code:

(defvar *palettes* (make-hash-table :test 'eq)
  "The colors of the kinds of token of each lexer, as lists of the kind and
the color.")

(defvar *decoration-faces* '()
  "The kind of each decoration that is colored and its color.")

(defun define-palette (lexer colors)
  "Give the tokens of the lexer called LEXER, a keyword, COLORS, a list of
the kind of a token and its color, as a name that GTK knows, or a list of
that and :BOLD or :ITALIC."
  (setf (gethash lexer *palettes*) colors))

(defun define-decoration-face (kind color)
  "Show the decorations of KIND in COLOR, the text of the range."
  (setf *decoration-faces*
        (cons (cons kind color)
              (remove kind *decoration-faces* :key #'car)))
  kind)

(define-palette :markdown
  '((:heading "#e8b068" :bold) (:strong "#f8d078" :bold)
    (:emphasis "#e0a8e8" :italic) (:code . "#b0c870") (:fence . "#707070")
    (:markup . "#80a8c8") (:link . "#b8d0f8") (:url . "#707070")))
