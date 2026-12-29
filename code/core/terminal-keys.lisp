(defpackage :yogi/core/terminal-keys
  (:use :cl)
  (:export #:*redo-keys*
           #:key-string
           #:paste-string
           #:redo-string)
  (:documentation "What is written to a program on a terminal for a key
that is pressed, and for text that is pasted, as xterm does. A key is a
chord, as YOGI/CORE/KEYMAP names them: C-c, M-x, Return, Up, C-Left, F5."))

(in-package :yogi/core/terminal-keys)

;;; Code:

(defun escape (&rest parts)
  "Return the text of PARTS, each a string, after the escape character."
  (format nil "~C~{~A~}" #\Escape parts))

(defparameter *tilde-keys*
  '(("Insert" . 2) ("Delete" . 3) ("PageUp" . 5) ("PageDown" . 6)
    ("F5" . 15) ("F6" . 17) ("F7" . 18) ("F8" . 19) ("F9" . 20)
    ("F10" . 21) ("F11" . 23) ("F12" . 24))
  "The keys that are written as a number and a tilde, and the number.")

(defparameter *letter-keys*
  '(("Up" . #\A) ("Down" . #\B) ("Right" . #\C) ("Left" . #\D)
    ("Home" . #\H) ("End" . #\F)
    ("F1" . #\P) ("F2" . #\Q) ("F3" . #\R) ("F4" . #\S))
  "The keys that are written as a letter, and the letter.")

(defun split-chord (chord)
  "Return the modifiers of CHORD, as a number that is 1 for none, plus 1 for
Shift, 2 for Alt and 4 for Control, as xterm has it, and the name of the key."
  (let ((modifier 0)
        (name chord))
    (loop :while (and (> (length name) 2)
                      (char= (char name 1) #\-)
                      (find (char name 0) "CMS"))
          :do (incf modifier (ecase (char name 0)
                               (#\S 1) (#\M 2) (#\C 4)))
              (setf name (subseq name 2)))
    (values (1+ modifier) name)))

(defun control-character (char)
  "Return the character that CHAR is with Control, or NIL when it has none."
  (let ((code (char-code (char-upcase char))))
    (cond ((<= 64 code 95) (code-char (logand code #x1f)))
          ((char= char #\?) (code-char 127))
          ((char= char #\/) (code-char 31))
          ((char= char #\Space) (code-char 0)))))

(defun key-string (chord &key application-cursor)
  "Return what to write to the program for the key CHORD, or NIL when the
key writes nothing. With APPLICATION-CURSOR, the keys of the cursor are
written as a program that asked for it wants them."
  (multiple-value-bind (modifier name) (split-chord chord)
    (let* ((plain (= modifier 1))
           (alt (logtest 1 (ash (1- modifier) -1)))
           (control (logtest 1 (ash (1- modifier) -2)))
           (letter (cdr (assoc name *letter-keys* :test #'string=)))
           (number (cdr (assoc name *tilde-keys* :test #'string=))))
      (cond
        (letter
         (cond ((and plain (member letter '(#\P #\Q #\R #\S)))
                (escape "O" letter))
               ((and plain application-cursor)
                (escape "O" letter))
               (plain (escape "[" letter))
               (t (escape (format nil "[1;~D~C" modifier letter)))))
        (number
         (if plain
             (escape (format nil "[~D~~" number))
             (escape (format nil "[~D;~D~~" number modifier))))
        (t
         (let ((base (cond ((string= name "Return") (string #\Return))
                           ((string= name "Tab")
                            (if (logtest 1 (1- modifier))
                                (escape "[Z")
                                (string #\Tab)))
                           ((string= name "BackSpace")
                            (string (code-char 127)))
                           ((string= name "Escape") (string #\Escape))
                           ((string= name "SPC")
                            (if control
                                (string (code-char 0))
                                " "))
                           ((= (length name) 1)
                            (if control
                                (let ((char (control-character
                                             (char name 0))))
                                  (and char (string char)))
                                name)))))
           (when base
             (if (and alt (not (eql 0 (search (string #\Escape) base))))
                 (concatenate 'string (string #\Escape) base)
                 base))))))))

(defvar *redo-keys*
  (list (cons "zsh" (coerce (list (code-char 24) (code-char 31)) 'string)))
  "What is written to a program, by its name, for redo, which the key C-?
asks for: C-x C-_ for zsh, which has the widget redo but binds no key to
it in the mode of Emacs, so that one is bound in its configuration, with
bindkey '^X^_' redo. Bash has no redo, so it has no entry.")

(defun redo-string (program)
  "Return what to write to PROGRAM, a name, for redo, or NIL when it has
none."
  (and program (cdr (assoc program *redo-keys* :test #'string=))))

(defun paste-string (text bracketed)
  "Return what to write to the program for pasted TEXT: its line ends
as the Return key has them, and, when the program asked for it, with the
marks that say it was pasted."
  (let ((text (with-output-to-string (out)
                (loop :for index :from 0 :below (length text)
                      :for char := (char text index)
                      :do (cond ((and (char= char #\Return)
                                      (< (1+ index) (length text))
                                      (char= (char text (1+ index))
                                             #\Newline)))
                                ((char= char #\Newline)
                                 (write-char #\Return out))
                                (t (write-char char out)))))))
    (if bracketed
        (format nil "~C[200~~~A~C[201~~" #\Escape text #\Escape)
        text)))
