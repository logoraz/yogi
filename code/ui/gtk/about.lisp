(defpackage :yogi/ui/gtk/about
  (:use :cl)
  (:import-from :yogi/core/about
                #:lisp-description
                #:yogi-version)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/workbench/frame
                #:alert)
  (:export #:about-text)
  (:documentation "The about text: the version of yogi, the Lisp
implementation that runs it, and the versions of GTK and libadwaita it
draws with, said on the status line by the command :SHOW-ABOUT, which
Control+H v and the settings menu run."))

(in-package :yogi/ui/gtk/about)


;;; Code:

(defun library-version (namespace version)
  "Return the version of the library NAMESPACE, of the GIR VERSION, as
\"MAJOR.MINOR.MICRO\", or \"unknown\" when it cannot be asked."
  (handler-case
      (let ((library (if version
                         (gir:require-namespace namespace version)
                         (gir:require-namespace namespace))))
        (format nil "~D.~D.~D"
                (gir:invoke (library 'get-major-version))
                (gir:invoke (library 'get-minor-version))
                (gir:invoke (library 'get-micro-version))))
    (error ()
      "unknown")))

(defun about-text ()
  "Return the about text, in a line."
  (format nil "Yogi ~A; ~A; GTK ~A; libadwaita ~A"
          (yogi-version)
          (lisp-description)
          (library-version "Gtk" "4.0")
          (library-version "Adw" nil)))

(define-command :show-about (frame)
  "Say the version of yogi, of the Lisp that runs it, and of GTK and
libadwaita, on the status line."
  (alert frame (about-text))
  t)

(bind-key :frame-base "C-h v" :show-about)
