(defpackage :yogi/tests/workbench/terminal
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/terminal
                #:make-terminal
                #:terminal-feed
                #:terminal-line
                #:tline-attrs)
  (:import-from :yogi/workbench/terminal
                #:attr-style
                #:palette-color)
  (:documentation "Tests for YOGI/WORKBENCH/TERMINAL."))

(in-package :yogi/tests/workbench/terminal)

;;; Code:

(in-suite workbench-suite)

(defun attr-of (text)
  "Return the attribute of the first cell of the terminal that is fed TEXT."
  (let ((terminal (make-terminal 1 5)))
    (terminal-feed terminal text)
    (aref (tline-attrs (terminal-line terminal 0)) 0)))

(defun escape (text)
  "Return TEXT after the escape character."
  (format nil "~C~A" #\Escape text))

(test the-palette
  "The palette has the colors of the terminal, a cube and grays."
  (is (string= "#3b4252" (palette-color 0)))
  (is (string= "#eceff4" (palette-color 15)))
  (is (string= "#000000" (palette-color 16)))
  (is (string= "#ffffff" (palette-color 231)))
  (is (string= "#ff0000" (palette-color 196)))
  (is (string= "#5f87af" (palette-color 67)))
  (is (string= "#080808" (palette-color 232)))
  (is (string= "#eeeeee" (palette-color 255))))

(test plain-text-has-no-style
  "Text that has no attribute has no color and no flag."
  (is (equal '(:foreground nil :background nil :bold nil :dim nil
               :italic nil :underline nil :strike nil)
             (attr-style 0))))

(test colors-and-flags
  "The colors of an attribute are as colors, and its flags are kept."
  (let ((style (attr-style (attr-of (concatenate
                                     'string (escape "[1;3;4;9;31;44mx"))))))
    (is (string= "#bf616a" (getf style :foreground)))
    (is (string= "#81a1c1" (getf style :background)))
    (is (getf style :bold))
    (is (getf style :italic))
    (is (getf style :underline))
    (is (getf style :strike))
    (is (not (getf style :dim))))
  (let ((style (attr-style (attr-of (escape "[38;2;1;2;255mx")))))
    (is (string= "#0102ff" (getf style :foreground)))))

(test colors-are-swapped
  "Inverse text swaps the colors, with the defaults where there are none,
and hidden text is shown in the color behind it."
  (let ((style (attr-style (attr-of (escape "[7;31mx")))))
    (is (string= "#2e3440" (getf style :foreground)))
    (is (string= "#bf616a" (getf style :background))))
  (let ((style (attr-style (attr-of (escape "[8;44mx")))))
    (is (string= "#81a1c1" (getf style :foreground)))
    (is (string= "#81a1c1" (getf style :background)))))
