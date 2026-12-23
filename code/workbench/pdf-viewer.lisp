(defpackage :yogi/workbench/pdf-viewer
  (:use :cl)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:define-keymap)
  (:import-from :yogi/core/pdf-viewer
                #:pdf-buffer
                #:pdf-buffer-clear-search
                #:pdf-buffer-clear-selection
                #:pdf-buffer-current
                #:pdf-buffer-error
                #:pdf-buffer-fit
                #:pdf-buffer-goto
                #:pdf-buffer-matches
                #:pdf-buffer-page-count
                #:pdf-buffer-query
                #:pdf-buffer-search
                #:pdf-buffer-select-all
                #:pdf-buffer-selection-p
                #:pdf-buffer-selection-string
                #:pdf-buffer-step-match
                #:pdf-buffer-match-index)
  (:import-from :yogi/core/viewer
                #:viewer-buffer-zoom)
  (:import-from :yogi/workbench/echelon
                #:ask-text)
  (:import-from :yogi/workbench/viewer
                #:viewer-keymaps)
  (:import-from :yogi/workbench/window
                #:pane-buffer
                #:say-pane)
  (:export #:show-pdf-state
           #:scroll-pdf
           #:copy-pdf-text
           #:pdf-search-prompt)
  (:documentation "The keys and the commands of a pane that shows a PDF.

The keys are those of the :PDF keymap, which work before those of the
:VIEWER keymap while a PDF is shown. n and p, and PageDown and PageUp, show
the next page and the one before, SPC and BackSpace scroll a screen, < and
> go to the first and the last page, and g asks for a page. / asks for
what to search for in all the pages, C-s and C-r go to the next hit and the
one before, M-w copies the text that is selected, with the mouse, C-a
selects it all, and Escape clears the search and the selection. f makes
the pane fit the width of the page, or all of it.

The buffer keeps the state, as the core makes it. What draws the pages
answers SHOW-PDF-STATE, SCROLL-PDF and COPY-PDF-TEXT."))

(in-package :yogi/workbench/pdf-viewer)

;;; Code:

(defgeneric show-pdf-state (view what)
  (:documentation "Draw what has changed in the PDF that the pane VIEW
shows. WHAT is :PAGE, to show the current page, :MATCH, to show the
current hit of the search, and :MARKS, to draw the hits and the selection
again."))

(defgeneric scroll-pdf (view action)
  (:documentation "Scroll the PDF of the pane VIEW: ACTION is :SCREEN-DOWN
or :SCREEN-UP."))

(defgeneric copy-pdf-text (view text)
  (:documentation "Put TEXT on the clipboard of the toolkit."))

(define-keymap :pdf
  "Keys for a pane that shows a PDF, before those of :VIEWER. The context
is the view of the pane.")

(defmethod viewer-keymaps ((buffer pdf-buffer))
  '(:pdf :viewer))

(defun pdf-count (view)
  "Return how many pages the PDF of the pane VIEW has, saying why when it
has none."
  (let* ((buffer (pane-buffer view))
         (count (pdf-buffer-page-count buffer)))
    (when (zerop count)
      (say-pane view (or (pdf-buffer-error buffer)
                         "The file has no pages")))
    count))

(defun go-to-page (view index)
  "Show the page INDEX, from 0, of the PDF of the pane VIEW, kept between
the first and the last."
  (when (plusp (pdf-count view))
    (pdf-buffer-goto (pane-buffer view) index)
    (show-pdf-state view :page)
    (say-pane view (page-status (pane-buffer view)))))

(defun page-status (buffer)
  "Return the line that says which page BUFFER shows."
  (format nil "Page ~D of ~D" (1+ (pdf-buffer-current buffer))
          (pdf-buffer-page-count buffer)))

(defun step-page (view step)
  "Show the page STEP places on in the PDF of the pane VIEW, or say that
there is none."
  (let* ((buffer (pane-buffer view))
         (next (+ (pdf-buffer-current buffer) step)))
    (when (plusp (pdf-count view))
      (if (< -1 next (pdf-buffer-page-count buffer))
          (go-to-page view next)
          (say-pane view (if (plusp step)
                             "This is the last page"
                             "This is the first page"))))))

(defun parse-page (text)
  "Return the number that TEXT is, or NIL."
  (ignore-errors (parse-integer (string-trim " " text))))

(defun pdf-search-prompt (view)
  "Ask what to search for in the PDF of the pane VIEW, and show the first
hit from the current page on."
  (when (plusp (pdf-count view))
    (ask-text view "Search PDF"
              (lambda (text)
                (let* ((buffer (pane-buffer view))
                       (n (pdf-buffer-search buffer text)))
                  (cond ((zerop (length text))
                         (show-pdf-state view :marks)
                         (say-pane view "Search cleared"))
                        ((zerop n)
                         (show-pdf-state view :marks)
                         (say-pane view
                                   (format nil "No match for ~A" text)))
                        (t (pdf-buffer-step-match buffer 0)
                           (show-pdf-state view :match)
                           (say-pane view (match-status buffer)))))))))

(defun match-status (buffer)
  "Return the line that says which hit of the search BUFFER shows."
  (format nil "Match ~D of ~D for ~A"
          (1+ (or (pdf-buffer-match-index buffer) 0))
          (length (pdf-buffer-matches buffer))
          (pdf-buffer-query buffer)))

(defun step-match (view step)
  "Go to the hit STEP places on in the search of the PDF of the pane VIEW,
or ask what to search for when there is no search."
  (let ((buffer (pane-buffer view)))
    (cond ((zerop (length (pdf-buffer-query buffer)))
           (pdf-search-prompt view))
          ((zerop (length (pdf-buffer-matches buffer)))
           (say-pane view (format nil "No match for ~A"
                                  (pdf-buffer-query buffer))))
          (t (pdf-buffer-step-match buffer step)
             (show-pdf-state view :match)
             (say-pane view (match-status buffer))))))

(define-command :pdf-next-page (view)
  "Show the next page of the PDF."
  (step-page view 1))

(define-command :pdf-previous-page (view)
  "Show the page of the PDF before this one."
  (step-page view -1))

(define-command :pdf-first-page (view)
  "Show the first page of the PDF."
  (go-to-page view 0))

(define-command :pdf-last-page (view)
  "Show the last page of the PDF."
  (go-to-page view (1- (pdf-buffer-page-count (pane-buffer view)))))

(define-command :pdf-goto-page (view)
  "Ask for a page of the PDF, and show it."
  (when (plusp (pdf-count view))
    (ask-text view (format nil "Go to page (1-~D)"
                           (pdf-buffer-page-count (pane-buffer view)))
              (lambda (text)
                (let ((number (parse-page text)))
                  (if number
                      (go-to-page view (1- number))
                      (say-pane view "Not a page number")))))))

(define-command :pdf-search (view)
  "Ask what to search for in all the pages of the PDF."
  (pdf-search-prompt view))

(define-command :pdf-next-match (view)
  "Go to the next hit of the search in the PDF."
  (step-match view 1))

(define-command :pdf-previous-match (view)
  "Go to the hit of the search in the PDF before this one."
  (step-match view -1))

(define-command :pdf-scroll-down (view)
  "Scroll the PDF a screen down."
  (scroll-pdf view :screen-down))

(define-command :pdf-scroll-up (view)
  "Scroll the PDF a screen up."
  (scroll-pdf view :screen-up))

(define-command :pdf-copy (view)
  "Copy the text that is selected in the PDF."
  (let* ((buffer (pane-buffer view))
         (text (and (pdf-buffer-selection-p buffer)
                    (pdf-buffer-selection-string buffer))))
    (cond ((plusp (length text))
           (copy-pdf-text view text)
           (say-pane view (format nil "Copied ~D characters"
                                  (length text))))
          (t (say-pane view "Nothing is selected")))))

(define-command :pdf-select-all (view)
  "Select all the text of the PDF."
  (let ((buffer (pane-buffer view)))
    (when (plusp (pdf-count view))
      (pdf-buffer-select-all buffer)
      (show-pdf-state view :marks))))

(define-command :pdf-clear (view)
  "Clear the search and the selection of the PDF."
  (let ((buffer (pane-buffer view)))
    (pdf-buffer-clear-search buffer)
    (pdf-buffer-clear-selection buffer)
    (show-pdf-state view :marks)))

(define-command :pdf-toggle-fit (view)
  "Fit the width of the page to the pane, or all of the page."
  (let ((buffer (pane-buffer view)))
    (setf (pdf-buffer-fit buffer)
          (if (eq (pdf-buffer-fit buffer) :width) :page :width)
          (viewer-buffer-zoom buffer) nil)
    (show-pdf-state view :page)
    (say-pane view (if (eq (pdf-buffer-fit buffer) :width)
                       "Fit to width"
                       "Fit to page"))))

(bind-key :pdf "n" :pdf-next-page)
(bind-key :pdf "p" :pdf-previous-page)
(bind-key :pdf "PageDown" :pdf-next-page)
(bind-key :pdf "PageUp" :pdf-previous-page)
(bind-key :pdf "<" :pdf-first-page)
(bind-key :pdf ">" :pdf-last-page)
(bind-key :pdf "Home" :pdf-first-page)
(bind-key :pdf "End" :pdf-last-page)
(bind-key :pdf "g" :pdf-goto-page)
(bind-key :pdf "/" :pdf-search)
(bind-key :pdf "C-s" :pdf-next-match)
(bind-key :pdf "C-r" :pdf-previous-match)
(bind-key :pdf "SPC" :pdf-scroll-down)
(bind-key :pdf "BackSpace" :pdf-scroll-up)
(bind-key :pdf "M-w" :pdf-copy)
(bind-key :pdf "C-c" :pdf-copy)
(bind-key :pdf "C-a" :pdf-select-all)
(bind-key :pdf "Escape" :pdf-clear)
(bind-key :pdf "f" :pdf-toggle-fit)
