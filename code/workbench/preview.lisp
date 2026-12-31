(defpackage :yogi/workbench/preview
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-version
                #:ensure-preview-buffer
                #:preview-buffer-source)
  (:import-from :yogi/core/custom
                #:define-setting)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command)
  (:import-from :yogi/workbench/buffer
                #:show-buffer)
  (:import-from :yogi/workbench/pane
                #:pane-buffer)
  (:import-from :yogi/workbench/frame
                #:say
                #:frame-active)
  (:export #:define-previewer
           #:remove-previewer
           #:previewer-for
           #:previewer-name
           #:preview-source
           #:preview-whole-p
           #:preview-stamp
           #:preview-state
           #:render-preview
           #:preview-items
           #:print-preview
           #:*previewers*)
  (:documentation "The preview of a text, as a page in the pane.

A previewer says which texts it can draw as a page and how: DEFINE-PREVIEWER
gives it a name, a MATCH, a function of a buffer that is true for the texts
it is for, and a RENDER, a function of the buffer that returns the HTML of
the page. A mode adds one as it adds its keys; Markdown has the first.

A pane shows the page in the place of the text, as a read only buffer of
its own, the PREVIEW-BUFFER of the text, and goes back to the text when it
is told to edit. The three commands that do it, :PREVIEW-SHOW,
:PREVIEW-EDIT and :PREVIEW-PRINT, are what the button in the header calls,
and C-c C-p switches between the text and the page. What draws the page and
prints it is the toolkit's: it answers PRINT-PREVIEW and shows the buffer."))

(in-package :yogi/workbench/preview)

;;; Code:

(define-setting :print-prompt nil
  :type 'boolean :kind :config
  :documentation "True to ask where to write the PDF when a preview is
printed, in the minibuffer, which starts out with the name it would have.
False to write it beside the text, with the name of the text and the type
pdf, without asking.")

(defstruct (previewer (:constructor make-previewer
                            (name match render whole stamp))
                      (:copier nil))
  "What can draw some texts as a page: its NAME, a keyword, the MATCH that
is true of a buffer it is for, and the RENDER that makes the HTML. WHOLE is
true when that HTML is a whole page of its own, not the body of one. STAMP
is a function of the text that gives a value that changes when the page is
to be drawn again."
  (name :none :type keyword)
  (match #'identity :type function)
  (render #'identity :type function)
  (whole nil)
  (stamp #'buffer-version :type function))

(defvar *previewers* '()
  "The previewers, the last defined first, which is the one that is asked
first.")

(defun define-previewer (name &key match render whole
                                (stamp #'buffer-version))
  "Add the previewer NAME, a keyword, or put it in the place of the one
that has the name. MATCH is a function of a buffer, true for a text that
the previewer is for. RENDER is a function of that buffer that returns the
HTML of what is in the body of its page, or of the whole page when WHOLE is
true, which is then drawn as it is, with the colors of its own. STAMP is a
function of that buffer that returns a value, compared with EQUAL, that
changes when the page is to be drawn again; by default that is each change
of the text. Return NAME."
  (check-type name keyword)
  (let ((new (make-previewer name match render whole stamp))
        (old (find name *previewers* :key #'previewer-name)))
    (setf *previewers* (if old
                           (substitute new old *previewers*)
                           (cons new *previewers*)))
    name))

(defun remove-previewer (name)
  "Take the previewer NAME out. Return true when there was one."
  (when (find name *previewers* :key #'previewer-name)
    (setf *previewers* (remove name *previewers* :key #'previewer-name))
    t))

(defun preview-source (buffer)
  "Return the text that BUFFER is the page of, when it is a page, and
BUFFER itself otherwise."
  (if (eq (buffer-kind buffer) :preview)
      (preview-buffer-source buffer)
      buffer))

(defun previewer-for (buffer)
  "Return the previewer that can draw BUFFER, or the text that it is the
page of, as a page, or NIL when none can."
  (let ((source (preview-source buffer)))
    (find-if (lambda (previewer)
               (funcall (previewer-match previewer) source))
             *previewers*)))

(defun preview-whole-p (buffer)
  "True when the page of BUFFER, a text or its page, is the HTML of the
text as it is, a whole page, and not a body that gets the colors of the
theme."
  (let ((previewer (previewer-for buffer)))
    (and previewer (previewer-whole previewer) t)))

(defun preview-stamp (buffer)
  "Return the value that changes when the page of BUFFER, a text or its
page, is to be drawn again, or NIL when it has no previewer."
  (let ((previewer (previewer-for buffer)))
    (and previewer
         (funcall (previewer-stamp previewer) (preview-source buffer)))))

(defun preview-state (buffer)
  "Return :PREVIEW when BUFFER is the page of a text, :READY when it is a
text that has a page it can be drawn as, and NIL for anything else."
  (cond ((eq (buffer-kind buffer) :preview) :preview)
        ((previewer-for buffer) :ready)))

(defun render-preview (buffer)
  "Return the HTML of the body of the page of BUFFER, a text or its page,
or NIL when there is no previewer for it."
  (let ((previewer (previewer-for buffer)))
    (and previewer
         (funcall (previewer-render previewer) (preview-source buffer)))))

(defgeneric print-preview (view)
  (:documentation "Write the page of what the pane VIEW shows, a text that
has one or its page, to a PDF file that is beside the text and has its
name, and return true when that was begun. The toolkit that draws the page
has the method; the default does nothing and returns NIL.")
  (:method (view)
    (declare (ignore view))
    nil))

(define-command :preview-show (frame)
  "Show the active pane as a page, in the place of the text, when the text
has a page it can be drawn as."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (case (preview-state buffer)
      (:ready (show-buffer view (ensure-preview-buffer buffer)))
      (:preview (say frame "This is the preview already"))
      (t (say frame "There is no preview of this")))))

(define-command :preview-edit (frame)
  "Show the text that the active pane is the page of, to edit."
  (let* ((view (frame-active frame))
         (buffer (pane-buffer view)))
    (case (preview-state buffer)
      (:preview (show-buffer view (preview-buffer-source buffer)))
      (:ready (say frame "This is the text already"))
      (t (say frame "There is no preview of this")))))

(define-command :preview-toggle (frame)
  "Switch the active pane between a text and its page."
  (if (eq (preview-state (pane-buffer (frame-active frame))) :preview)
      (run-command :preview-edit frame)
      (run-command :preview-show frame)))

(define-command :preview-print (frame)
  "Write the page of the active pane to a PDF file beside the text."
  (let* ((view (frame-active frame))
         (state (preview-state (pane-buffer view))))
    (cond ((null state) (say frame "There is no preview of this"))
          ((not (print-preview view))
           (say frame "The preview cannot be printed here")))))

(bind-key :frame "C-c C-p" :preview-toggle)

(defun preview-items (frame)
  "Return the items of the menu of the preview button of FRAME, in the form
of the context menu: to edit, to preview, and to print to PDF."
  (list (cons "Edit" (lambda () (run-command :preview-edit frame)))
        (cons "Preview" (lambda () (run-command :preview-show frame)))
        (cons nil nil)
        (cons "Print to PDF"
              (lambda () (run-command :preview-print frame)))))
