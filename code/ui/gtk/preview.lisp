(defpackage :yogi/ui/gtk/preview
  (:use :cl)
  (:import-from :gtk
                #:+align-center+
                #:make-label
                #:widget-halign
                #:widget-hexpand-p
                #:widget-parent
                #:widget-valign
                #:widget-vexpand-p
                #:stack-add-named)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:ensure-preview-buffer
                #:preview-buffer-source
                #:text-buffer-path)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/markdown-html
                #:html-document)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/echelon
                #:ask-path)
  (:import-from :yogi/workbench/faces
                #:theme-color)
  (:import-from :yogi/workbench/preview
                #:preview-stamp
                #:preview-whole-p
                #:print-preview
                #:render-preview
                #:preview-state)
  (:import-from :yogi/workbench/window
                #:pane-buffer
                #:pane-editors
                #:say-pane)
  (:import-from :yogi/ui/gtk/browser-view
                #:browser-view
                #:browser-view-entry-stack)
  (:export #:make-preview-page
           #:json-string
           #:pdf-path)
  (:documentation "The page of a preview in a pane, drawn by WebKitGTK, and
the printing of it to a PDF file.

WebKitGTK is not needed to run yogi: the namespace is loaded when the
first page is made, and a pane that cannot load it shows a line that says
what is missing. The page is made once for a text, and then the body of
the page is replaced as the text changes, so that the place that is read
stays where it is. The colors are those of the theme. Text that is typed in
the Markdown is shown as text, and the page may not run scripts or load
what is not an image.

Printing goes through the print operation of WebKit, to the printer that
writes a file, with the name and the place that the text has, or the ones
that are typed when the setting :PRINT-PROMPT says to ask."))

(in-package :yogi/ui/gtk/preview)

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
HTML-DOCUMENT."
  (list :background (theme-color :editor-bg)
        :code (theme-color :pane-bg)))

(defun source-of (buffer)
  "Return the buffer that the page BUFFER shows."
  (preview-buffer-source buffer))

(defun body-of (source)
  "Return the HTML of the body of the page of the text SOURCE, or a line
that says there is nothing to show when its previewer is gone."
  (or (render-preview source)
      "<p><em>There is no preview of this text.</em></p>"))

(defun base-uri (source)
  "Return the address that the relative links of the text SOURCE are to,
which is the directory of its file, or NIL."
  (let ((path (and (eq (buffer-kind source) :text)
                   (text-buffer-path source))))
    (and path
         (format nil "file://~A"
                 (directory-namestring (namestring path))))))

(defun replace-body (view html)
  "Put the HTML in the body of the page of VIEW, which keeps the place
that is read."
  (gir:invoke (view 'evaluate-javascript)
              (format nil "document.body.innerHTML = ~A;" (json-string html))
              -1 nil nil nil nil))

(defun make-missing-page (name)
  "Return the page, added to the stack as NAME, that says that WebKitGTK is
missing, which is what the pane shows in the place of a page."
  (declare (ignore name))
  (let ((label (make-label :str "The preview needs WebKitGTK.")))
    (setf (widget-halign label) +align-center+
          (widget-valign label) +align-center+
          (widget-hexpand-p label) t
          (widget-vexpand-p label) t)
    label))

(defun make-web-page (pane buffer namespace)
  "Return the web view that shows the page BUFFER in the pane PANE, which
draws the page at once and goes on following the text until it is taken
out of its pane. A page that is a text of its own, HTML, is drawn again
whole when the stamp of its previewer changes, which is when it is saved,
and any other has its body put in at each change of the text."
  (let ((view (gir:invoke (namespace "WebView" 'new)))
        (source (source-of buffer))
        (shown :none))
    (labels ((draw (html)
               (gir:invoke (view 'load-html) html (base-uri source)))
             (refresh ()
               (let ((stamp (preview-stamp source)))
                 (unless (equal stamp shown)
                   (let ((first (eq shown :none))
                         (html (body-of source)))
                     (setf shown stamp)
                     (cond ((preview-whole-p source) (draw html))
                           ((and (not first)
                                 (ignore-errors (replace-body view html) t))
                            nil)
                           (t (draw (apply #'html-document html
                                           (page-colors)))))))))
             (tick ()
               (cond ((null (widget-parent view)) nil)
                     (t (when (eq (pane-buffer pane) buffer)
                          (ignore-errors (refresh)))
                        t))))
      (refresh)
      (glib:timeout-add 400 #'tick))
    view))

(defun make-preview-page (pane buffer name)
  "Make the page of the preview BUFFER for the pane PANE, add it to the
stack of PANE as NAME, and return it: a web view, or a line that says that
WebKitGTK is missing."
  (let* ((namespace (webkit))
         (page (if namespace
                   (make-web-page pane buffer namespace)
                   (make-missing-page name))))
    (stack-add-named (browser-view-entry-stack pane) page name)
    page))


;;; Printing

(defun pdf-path (source)
  "Return the path of the PDF that the page of the text SOURCE is written
to: the file of the text, with the type pdf, or NIL when the text is in no
file."
  (let ((path (and (eq (buffer-kind source) :text)
                   (text-buffer-path source))))
    (and path
         (namestring (make-pathname :type "pdf"
                                    :defaults (pathname path))))))

(defun write-pdf (pane web path)
  "Write the page that the web view WEB shows to the PDF file at PATH, once
it has been drawn, and tell the pane PANE how it went."
  (let ((tries 0))
    (glib:timeout-add
     100
     (lambda ()
       (cond ((and (gir:property web "is-loading") (< (incf tries) 50))
              t)
             (t
              (handler-case
                  (let* ((namespace (webkit))
                         (gtk (gir:require-namespace "Gtk" "4.0"))
                         (settings (gir:invoke (gtk "PrintSettings" 'new)))
                         (operation (gir:invoke
                                     (namespace "PrintOperation" 'new)
                                     web)))
                    (gir:invoke (settings 'set-printer) "Print to File")
                    (gir:invoke (settings 'set) "output-file-format" "pdf")
                    (gir:invoke (settings 'set) "output-uri"
                                (format nil "file://~A" path))
                    (gir:invoke (operation 'set-print-settings) settings)
                    (gir:invoke (operation 'print))
                    (say-pane pane (format nil "Wrote ~A" path)))
                (error (condition)
                  (say-pane pane (format nil "Could not print: ~A"
                                         condition))))
              nil))))))

(defmethod print-preview ((view browser-view))
  (let* ((buffer (pane-buffer view))
         (state (preview-state buffer))
         (preview (case state
                    (:preview buffer)
                    (:ready (ensure-preview-buffer buffer))))
         (source (and preview (source-of preview)))
         (path (and source (pdf-path source))))
    (cond ((null preview) nil)
          ((not (webkit))
           (say-pane view "Printing needs WebKitGTK")
           t)
          ((null path)
           (say-pane view "Save the text in a file first")
           t)
          (t
           (unless (eq buffer preview)
             (show-buffer view preview))
           (let ((web (gethash preview (pane-editors view))))
             (flet ((go-print (path)
                      (write-pdf view web path)))
               (if (setting :print-prompt)
                   (ask-path view "Print to PDF:" path #'go-print)
                   (go-print path))))
           t))))
