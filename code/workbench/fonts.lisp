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
           #:system-family)
  (:documentation "The fonts of yogi: the font of the interface and the
monospace font of the text, which the settings :UI-FONT and
:MONOSPACE-FONT name, and the command :SHOW-FONTS that says which fonts
are in effect. A font that is not set is the font of the system. The
monospace font is JetBrains Mono until it is set, and the monospace font
of the system when it is not installed. The window draws them with the
CSS that FONT-CSS returns."))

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

(defun font-css (ui monospace)
  "Return the CSS that sets the font of the interface to the family UI and
the monospace font of the text to the family MONOSPACE, with the
monospace font of the system after it, in case it is not installed. A
family that is empty sets nothing."
  (let ((ui (clean-family ui))
        (monospace (clean-family monospace)))
    (with-output-to-string (out)
      (when (plusp (length ui))
        (format out "window, popover, tooltip {~%  font-family: \"~A\";~%}~%"
                ui))
      (when (plusp (length monospace))
        (format out ".monospace {~%  font-family: \"~A\", monospace;~%}~%"
                monospace)))))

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

(defun font-note (kind requested system-p &optional (fallback requested))
  "Return what is in effect for the font KIND, \"Interface\" or
\"Monospace\", that was asked for as the family REQUESTED, which is the
family of the system when SYSTEM-P. When it is not installed, what is used
is what the system gives for FALLBACK."
  (let ((actual (installed-family requested)))
    (cond ((null actual)
           (format nil "~A ~A" kind requested))
          (system-p
           (format nil "~A ~A (system)" kind actual))
          ((string-equal actual requested)
           (format nil "~A ~A" kind actual))
          (t
           (format nil "~A ~A (~A is not installed)"
                   kind (or (installed-family fallback) actual)
                   requested)))))

(defun font-report ()
  "Return a line that says which fonts are in effect: the font of the
interface and the monospace font of the text, as the settings and what is
installed make them."
  (let* ((ui (clean-family (setting :ui-font)))
         (mono (clean-family (setting :monospace-font)))
         (system (system-family (funcall *system-font-function*))))
    (format nil "~A; ~A"
            (cond ((plusp (length ui)) (font-note "Interface" ui nil))
                  (system (font-note "Interface" system t))
                  (t "Interface: the system font"))
            (if (plusp (length mono))
                (font-note "Monospace" mono nil "monospace")
                (font-note "Monospace" "monospace" t)))))

(define-command :show-fonts (frame)
  "Say which fonts are in effect, the font of the interface and the
monospace font of the text, on the status line."
  (alert frame (font-report))
  t)
