(defpackage :yogi-tests/core/terminal-keys
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi/core/terminal-keys
                #:key-string
                #:paste-string
                #:redo-string)
  (:documentation "Tests for YOGI/CORE/TERMINAL-KEYS."))

(in-package :yogi-tests/core/terminal-keys)

;;; Code:

(in-suite core-suite)

(defun esc (&rest parts)
  "Return the text of PARTS after the escape character."
  (format nil "~C~{~A~}" #\Escape parts))

(test plain-keys
  "Characters are written as they are, and the named keys as a terminal
has them."
  (is (string= "a" (key-string "a")))
  (is (string= "A" (key-string "A")))
  (is (string= " " (key-string "SPC")))
  (is (string= (string #\Return) (key-string "Return")))
  (is (string= (string #\Tab) (key-string "Tab")))
  (is (string= (string (code-char 127)) (key-string "BackSpace")))
  (is (string= (esc) (key-string "Escape")))
  (is (null (key-string "F13"))))

(test control-keys
  "Control makes the control characters."
  (is (string= (string (code-char 3)) (key-string "C-c")))
  (is (string= (string (code-char 1)) (key-string "C-a")))
  (is (string= (string (code-char 4)) (key-string "C-d")))
  (is (string= (string (code-char 0)) (key-string "C-SPC")))
  (is (string= (string (code-char 28)) (key-string "C-\\")))
  (is (string= (string (code-char 27)) (key-string "C-[")))
  (is (string= (string (code-char 31)) (key-string "C-/")))
  (is (string= (string (code-char 31)) (key-string "C-_")))
  (is (null (key-string "C-1"))))

(test alt-keys
  "Alt puts an escape before the key."
  (is (string= (esc "x") (key-string "M-x")))
  (is (string= (esc (string (code-char 1))) (key-string "C-M-a")))
  (is (string= (esc (string #\Return)) (key-string "M-Return"))))

(test cursor-keys
  "The cursor keys are written as the program wants, by their letters, and
with the modifiers as a number."
  (is (string= (esc "[A") (key-string "Up")))
  (is (string= (esc "OA") (key-string "Up" :application-cursor t)))
  (is (string= (esc "[1;5D") (key-string "C-Left")))
  (is (string= (esc "[1;2C") (key-string "S-Right")))
  (is (string= (esc "[1;3H") (key-string "M-Home")))
  (is (string= (esc "[H") (key-string "Home")))
  (is (string= (esc "OF") (key-string "End" :application-cursor t)))
  (is (string= (esc "[Z") (key-string "S-Tab"))))

(test other-named-keys
  "The keys with numbers and the function keys."
  (is (string= (esc "[3~") (key-string "Delete")))
  (is (string= (esc "[5~") (key-string "PageUp")))
  (is (string= (esc "[3;5~") (key-string "C-Delete")))
  (is (string= (esc "OP") (key-string "F1")))
  (is (string= (esc "[1;2P") (key-string "S-F1")))
  (is (string= (esc "[15~") (key-string "F5")))
  (is (string= (esc "[24~") (key-string "F12"))))

(test pasting
  "Pasted text has its line ends as the Return key has them, and is marked
when the program asked for it."
  (is (string= "a" (paste-string "a" nil)))
  (is (string= (format nil "a~Cb~Cc" #\Return #\Return)
               (paste-string (format nil "a~Cb~C~Cc" #\Newline #\Return
                                     #\Newline)
                             nil)))
  (is (string= (esc "[200~x" (esc "[201~"))
               (paste-string "x" t))))

(test redo-has-a-key-for-a-shell-that-has-it
  "zsh is written the keys that its configuration binds to redo, and a
shell with no redo, or no program, is written nothing."
  (is (string= (format nil "~C~C" (code-char 24) (code-char 31))
               (redo-string "zsh")))
  (is (null (redo-string "bash")))
  (is (null (redo-string nil))))
