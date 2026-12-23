(defpackage :yogi/view/gtk/preview
  (:use :cl)
  (:import-from :gtk
                #:widget-parent)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-string
                #:buffer-version
                #:text-buffer-path)
  (:import-from :yogi/core/markdown-html
                #:escape-html
                #:markdown-document
                #:markdown-html)
  (:import-from :yogi/core/mode
                #:buffer-in-mode-p)
  (:import-from :yogi/view/dock
                #:define-dock-tab)
  (:import-from :yogi/view/faces
                #:theme-color)
  (:import-from :yogi/view/window
                #:frame-active
                #:pane-buffer)
  (:export #:make-preview-page
           #:json-string)
  (:documentation "The Preview tab of the dock: the Markdown of the active
pane as a page, drawn by WebKitGTK.

WebKitGTK is not needed to run yogi: the namespace is loaded when the tab
is first shown, and a tab that cannot load it shows its note. The page is
made once for a text, and then the body of the page is replaced as the
text changes, so that the place that is read stays where it is. The
colors are those of the theme. Text that is typed in the Markdown is shown
as text, and the page may not run scripts or load what is not an image."))

(in-package :yogi/view/gtk/preview)


;;; Code:

(defvar *webkit* nil
  "The WebKit namespace, once it has been loaded, or :NONE when it cannot.")

(defun webkit ()
  "Return the WebKit namespace, loading it the first time, or NIL when the
installation has none."
  (when (null *webkit*)
    (setf *webkit* (or (ignore-errors (gir:require-namespace "WebKit" "6.0"))
                       :none)))
  (and (not (eq *webkit* :none)) *webkit*))

(defun json-string (text)
  "Return TEXT as a string of JavaScript, in double quotes, with what
needs it escaped."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop :for char :across text
          :do (case char
                (#\" (write-string "\\\"" out))
                (#\\ (write-string "\\\\" out))
                (#\Newline (write-string "\\n" out))
                (#\Return (write-string "\\r" out))
                (#\Tab (write-string "\\t" out))
                (#\< (write-string "\\u003c" out))
                (t (if (< (char-code char) 32)
                       (format out "\\u~4,'0X" (char-code char))
                       (write-char char out)))))
    (write-char #\" out)))

(defun page-colors ()
  "Return the colors of the theme as the keyword arguments of
MARKDOWN-DOCUMENT."
  (list :background (theme-color :editor-bg)
        :code (theme-color :pane-bg)))

(defun source-of (buffer)
  "Return the Markdown that the preview shows for BUFFER, which is its
text when it is Markdown, and a line that says it is not otherwise."
  (if (and buffer
           (eq (buffer-kind buffer) :text)
           (buffer-in-mode-p buffer :markdown))
      (buffer-string buffer)
      (format nil "*Open a Markdown text to see its preview.*")))

(defun base-uri (buffer)
  "Return the address that the relative links of the text of BUFFER are
to, which is the directory of its file, or NIL."
  (let ((path (and buffer (eq (buffer-kind buffer) :text)
                   (text-buffer-path buffer))))
    (and path
         (format nil "file://~A"
                 (directory-namestring (namestring path))))))

(defun replace-body (view text)
  "Put the HTML TEXT in the body of the page of VIEW, which keeps the
place that is read."
  (gir:invoke (view 'evaluate-javascript)
              (format nil "document.body.innerHTML = ~A;" (json-string text))
              -1 nil nil nil nil))

(defun make-preview-page (frame)
  "Return the page of the Preview tab for FRAME, a web view that shows the
Markdown of the active pane, or NIL when WebKitGTK is not there."
  (let ((namespace (webkit)))
    (when namespace
      (let ((view (gir:invoke (namespace "WebView" 'new)))
            (shown-buffer nil)
            (shown-version nil)
            (attached nil))
        (labels ((refresh ()
                   (let* ((buffer (pane-buffer (frame-active frame)))
                          (version (and buffer (buffer-version buffer))))
                     (unless (and (eq buffer shown-buffer)
                                  (eql version shown-version))
                       (let ((same (eq buffer shown-buffer)))
                         (setf shown-buffer buffer
                               shown-version version)
                         (let ((text (source-of buffer)))
                           (if (and same
                                    (ignore-errors
                                     (replace-body view
                                                   (markdown-html text))
                                     t))
                               nil
                               (gir:invoke
                                (view 'load-html)
                                (apply #'markdown-document text
                                       (page-colors))
                                (base-uri buffer))))))))
                 (tick ()
                   (when (widget-parent view)
                     (setf attached t))
                   (cond ((and attached (null (widget-parent view)))
                          nil)
                         (t (ignore-errors (refresh))
                            t))))
          (glib:timeout-add 400 #'tick))
        view))))

(define-dock-tab :preview "Preview" :widget #'make-preview-page
  :note "The preview needs WebKitGTK.")
