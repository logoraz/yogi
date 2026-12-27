(defpackage :yogi-tests/workbench/pdf-viewer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi-tests/core/pdf-viewer
                #:with-pdf-buffer)
  (:import-from :yogi-tests/harness/pane
                #:fake-pane
                #:fake-pane-said
                #:make-fake-pane)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:run-command)
  (:import-from :yogi/core/pdf-viewer
                #:pdf-buffer-current
                #:pdf-buffer-match-index
                #:pdf-buffer-matches
                #:pdf-buffer-query
                #:pdf-buffer-select-all
                #:pdf-buffer-selection-p)
  (:import-from :yogi/workbench/echelon
                #:finish-prompt)
  (:import-from :yogi/workbench/pdf-viewer
                #:copy-pdf-text
                #:show-pdf-state)
  (:import-from :yogi/workbench/viewer
                #:viewer-keymaps)
  (:import-from :yogi/workbench/window
                #:pane-buffer
                #:pane-prompt)
  (:documentation "Tests for YOGI/WORKBENCH/PDF-VIEWER."))

(in-package :yogi-tests/workbench/pdf-viewer)

;;; Code:

(in-suite workbench-suite)

(defvar *shown* '()
  "What the fake pane was asked to show of the PDF, last first.")

(defvar *copied* nil
  "What the fake pane was asked to copy.")

(defmethod show-pdf-state ((view fake-pane) what)
  (push what *shown*))

(defmethod copy-pdf-text ((view fake-pane) text)
  (setf *copied* text))

(defmacro with-pdf-pane ((view buffer &rest pages) &body body)
  "Run BODY with VIEW, a fake pane, showing BUFFER, the buffer of a PDF
that has PAGES."
  `(with-pdf-buffer (,buffer ,@pages)
     (let ((,view (make-fake-pane)) (*shown* '()) (*copied* nil))
       (setf (pane-buffer ,view) ,buffer)
       ,@body)))

(test the-keys-of-a-pdf-are-bound
  "The keys of the pages, the search, the copy and the clear are bound in
:PDF, and a PDF looks them up before the keys of :VIEWER."
  (dolist (pair '(("n" . :pdf-next-page) ("p" . :pdf-previous-page)
                  ("g" . :pdf-goto-page) ("/" . :pdf-search)
                  ("C-s" . :pdf-next-match) ("C-r" . :pdf-previous-match)
                  ("M-w" . :pdf-copy) ("C-a" . :pdf-select-all)
                  ("Escape" . :pdf-clear) ("f" . :pdf-toggle-fit)))
    (is (eq (cdr pair) (lookup-key :pdf (list (car pair))))))
  (with-pdf-pane (view buffer "a")
    (is (equal '(:pdf :viewer) (viewer-keymaps buffer)))))

(test the-page-commands-step-and-stop-at-the-ends
  "Next and previous show the page after and before, and say so at the
last and the first."
  (with-pdf-pane (view buffer "a" "b")
    (run-command :pdf-next-page view)
    (is (= 1 (pdf-buffer-current buffer)))
    (is (eq :page (first *shown*)))
    (run-command :pdf-next-page view)
    (is (= 1 (pdf-buffer-current buffer)))
    (is (string= "This is the last page" (first (fake-pane-said view))))
    (run-command :pdf-first-page view)
    (is (= 0 (pdf-buffer-current buffer)))
    (run-command :pdf-previous-page view)
    (is (string= "This is the first page" (first (fake-pane-said view))))
    (run-command :pdf-last-page view)
    (is (= 1 (pdf-buffer-current buffer)))))

(test a-page-is-asked-for-and-gone-to
  "g asks for a page, 1 from the first, and goes to it; what is not a
number is said."
  (with-pdf-pane (view buffer "a" "b" "c")
    (run-command :pdf-goto-page view)
    (is (pane-prompt view))
    (finish-prompt view t "3")
    (is (= 2 (pdf-buffer-current buffer)))
    (run-command :pdf-goto-page view)
    (finish-prompt view t "x")
    (is (string= "Not a page number" (first (fake-pane-said view))))))

(test a-search-is-asked-for-and-stepped
  "/ asks for a search, which shows its first hit, and C-s and C-r go on
and back; with no search C-s asks."
  (with-pdf-pane (view buffer "one beta" "two" "three beta")
    (run-command :pdf-next-match view)
    (is (pane-prompt view))
    (finish-prompt view nil)
    (run-command :pdf-search view)
    (finish-prompt view t "beta")
    (is (string= "beta" (pdf-buffer-query buffer)))
    (is (= 2 (length (pdf-buffer-matches buffer))))
    (is (eq :match (first *shown*)))
    (run-command :pdf-next-match view)
    (is (= 2 (pdf-buffer-current buffer)))
    (run-command :pdf-previous-match view)
    (is (= 0 (pdf-buffer-current buffer)))
    (run-command :pdf-search view)
    (finish-prompt view t "zeta")
    (is (string= "No match for zeta" (first (fake-pane-said view))))))

(test the-selection-is-copied-and-cleared
  "M-w copies what is selected and says so; with nothing selected it says
that; Escape clears the search and the selection."
  (with-pdf-pane (view buffer "alpha beta")
    (run-command :pdf-copy view)
    (is (null *copied*))
    (is (string= "Nothing is selected" (first (fake-pane-said view))))
    (run-command :pdf-select-all view)
    (is (pdf-buffer-selection-p buffer))
    (run-command :pdf-copy view)
    (is (string= "alpha beta" *copied*))
    (run-command :pdf-clear view)
    (is (not (pdf-buffer-selection-p buffer)))
    (is (null (pdf-buffer-match-index buffer)))))
