(defpackage :yogi/workbench/fonts
  (:use :cl)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/keymap
                #:define-command)
  (:import-from :yogi/workbench/window
                #:alert)
  (:export #:*system-font-function*
           #:clean-family
           #:font-css
           #:font-report
           #:installed-family
           #:set-font
           #:system-family)
  (:documentation "The fonts of yogi: the font of the interface and the
monospace font of the text, which the settings :UI-FONT and
:MONOSPACE-FONT name, and the command :SHOW-FONTS that says which fonts
are in effect. A font that is not set is the font of the system. The
monospace font is JetBrains Mono until it is set, and the monospace font
of the system when it is not installed. The window draws them with the
CSS that FONT-CSS returns. SET-FONT sets the family and the size of one of
them, as the config file of the user does."))

(in-package :yogi/workbench/fonts)

;;; Code:

(define-setting :ui-font ""
  :type 'string
  :kind :config
  :documentation "The family of the font of the interface, such as
\"Inter\". Empty is the font of the system.")

(define-setting :monospace-font "JetBrains Mono"
  :type 'string
  :kind :config
  :documentation "The family of the monospace font of the text, the
terminal and the panel, which is the monospace font of the system when
the family is not installed. Empty is the monospace font of the
system.")

(define-setting :ui-font-size nil
  :type '(or null (real 4 96))
  :kind :config
  :documentation "The size, in points, of the font of the interface. NIL
is the size of the system.")

(define-setting :monospace-font-size nil
  :type '(or null (real 4 96))
  :kind :config
  :documentation "The size, in points, of the monospace font of the text,
the terminal and the panel. NIL is the size of the interface.")

(defun set-font (kind family &optional size)
  "Set the font of KIND, :UI for the interface or :MONOSPACE for the text,
the terminal and the panel, to the family FAMILY at SIZE points, as
\(set-font :monospace \"JetBrains Mono\" 12). A FAMILY that is NIL or
empty, and a SIZE that is NIL, are those of the system. Return the font
that is set, as a list of its family and its size."
  (let ((family-setting (ecase kind
                          (:ui :ui-font)
                          (:monospace :monospace-font)))
        (size-setting (if (eq kind :ui)
                          :ui-font-size
                          :monospace-font-size)))
    (check-type family (or null string))
    (setf (setting family-setting) (or family "")
          (setting size-setting) size)
    (list family size)))

(defvar *system-font-function* (lambda () nil)
  "A function of no arguments that returns the font of the interface that
the system sets, as \"Noto Sans 11\", or NIL when it is not known. The
toolkit sets it.")

(defun clean-family (text)
  "Return TEXT as a family of a font that can be in CSS between quotes: its
quotes, backslashes, semicolons and braces are gone, and so are the
blanks at its ends."
  (string-trim " "
               (remove-if (lambda (char) (find char "\"'\\;{}"))
                          (or text ""))))

(defun system-family (font)
  "Return the family of FONT, which the system names as \"Noto Sans 11\":
the name without the size that ends it, or NIL when there is none."
  (let* ((name (string-trim " " (or font "")))
         (end (position-if-not (lambda (char)
                                 (or (digit-char-p char) (char= char #\.)))
                               name :from-end t)))
    (cond ((zerop (length name)) nil)
          ((null end) nil)
          (t (let ((family (string-trim " " (subseq name 0 (1+ end)))))
               (and (plusp (length family)) family))))))

(defun size-text (size)
  "Return SIZE, a number of points, as text for CSS: a whole number
without a point, and a fraction with at most one digit."
  (if (= size (round size))
      (format nil "~D" (round size))
      (format nil "~,1F" size)))

(defun font-css (ui ui-size monospace monospace-size)
  "Return the CSS that sets the font of the interface to the family UI at
UI-SIZE points and the monospace font of the text to the family MONOSPACE
at MONOSPACE-SIZE points, with the monospace font of the system after it,
in case it is not installed. A family that is empty and a size that is NIL
set nothing."
  (let ((ui (clean-family ui))
        (monospace (clean-family monospace)))
    (with-output-to-string (out)
      (when (or (plusp (length ui)) ui-size)
        (format out "window, popover, tooltip {~%")
        (when (plusp (length ui))
          (format out "  font-family: \"~A\";~%" ui))
        (when ui-size
          (format out "  font-size: ~Dpt;~%" (size-text ui-size)))
        (format out "}~%"))
      (when (or (plusp (length monospace)) monospace-size)
        (format out ".monospace {~%")
        (when (plusp (length monospace))
          (format out "  font-family: \"~A\", monospace;~%" monospace))
        (when monospace-size
          (format out "  font-size: ~Dpt;~%" (size-text monospace-size)))
        (format out "}~%")))))

(defun installed-family (query)
  "Return the family of the font that the system gives for QUERY, which
is a family or an alias such as monospace, or NIL when it cannot be asked.
When the family QUERY is installed, it is QUERY itself."
  (handler-case
      (let ((text (string-trim
                   '(#\Space #\Newline)
                   (uiop:run-program
                    (list "fc-match" "-f" "%{family[0]}" query)
                    :output :string :error-output nil))))
        (and (plusp (length text)) text))
    (error ()
      nil)))

(defun size-note (size)
  "Return SIZE as it ends a note: the points, or nothing."
  (if size (format nil " ~A pt" (size-text size)) ""))

(defun font-note (kind requested system-p &optional (fallback requested)
                                            size)
  "Return what is in effect for the font KIND, \"Interface\" or
\"Monospace\", that was asked for as the family REQUESTED, which is the
family of the system when SYSTEM-P. When it is not installed, what is used
is what the system gives for FALLBACK."
  (let ((actual (installed-family requested)))
    (cond ((null actual)
           (format nil "~A ~A" kind requested))
          (system-p
           (format nil "~A ~A~A (system)" kind actual (size-note size)))
          ((string-equal actual requested)
           (format nil "~A ~A~A" kind actual (size-note size)))
          (t
           (format nil "~A ~A~A (~A is not installed)"
                   kind (or (installed-family fallback) actual)
                   (size-note size) requested)))))

(defun font-report ()
  "Return a line that says which fonts are in effect: the font of the
interface and the monospace font of the text, as the settings and what is
installed make them."
  (let* ((ui (clean-family (setting :ui-font)))
         (mono (clean-family (setting :monospace-font)))
         (ui-size (setting :ui-font-size))
         (system (system-family (funcall *system-font-function*))))
    (format nil "~A; ~A"
            (cond ((plusp (length ui))
                   (font-note "Interface" ui nil ui ui-size))
                  (system (font-note "Interface" system t system ui-size))
                  (t "Interface: the system font"))
            (if (plusp (length mono))
                (font-note "Monospace" mono nil "monospace"
                           (or (setting :monospace-font-size) ui-size))
                (font-note "Monospace" "monospace" t "monospace"
                           (or (setting :monospace-font-size) ui-size))))))

(define-command :show-fonts (frame)
  "Say which fonts are in effect, the font of the interface and the
monospace font of the text, on the status line."
  (alert frame (font-report))
  t)
