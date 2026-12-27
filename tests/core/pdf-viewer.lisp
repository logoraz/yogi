(defpackage :yogi-tests/core/pdf-viewer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:unregister-buffer)
  (:import-from :yogi/core/viewer
                #:open-viewer-buffer
                #:retarget-viewer-buffer
                #:turn-viewer-buffer
                #:viewer-buffer-path
                #:viewer-for)
  (:import-from :yogi/core/pdf-viewer
                #:pdf-buffer
                #:pdf-buffer-clear-search
                #:pdf-buffer-clear-selection
                #:pdf-buffer-current
                #:pdf-buffer-error
                #:pdf-buffer-goto
                #:pdf-buffer-match-index
                #:pdf-buffer-match-rects
                #:pdf-buffer-matches
                #:pdf-buffer-page
                #:pdf-buffer-page-count
                #:pdf-buffer-search
                #:pdf-buffer-select
                #:pdf-buffer-select-all
                #:pdf-buffer-select-word
                #:pdf-buffer-selection-p
                #:pdf-buffer-selection-rects
                #:pdf-buffer-selection-string
                #:pdf-buffer-step-match
                #:pdf-buffer-text)
  (:import-from :yogi/library/pdf-page
                #:page-size)
  (:export #:make-pdf-text
           #:with-pdf-buffer)
  (:documentation "Tests for YOGI/CORE/PDF-VIEWER."))

(in-package :yogi-tests/core/pdf-viewer)

;;; Code:

(in-suite core-suite)

(defun stream-of (text)
  "Return the text of a stream object that has TEXT."
  (format nil "<< /Length ~D >>~%stream~%~A~%endstream" (length text) text))

(defun make-pdf-text (&rest pages)
  "Return the text of a PDF that has a page for each of PAGES, a line of
text each, with no table of places, so that it is read by its objects."
  (let ((objects '()) (kids '()) (number 3))
    (dolist (line pages)
      (push (format nil "~D 0 obj~%<< /Type /Page /Parent 2 0 R ~
/MediaBox [0 0 200 100] /Resources << /Font << /F1 << /Type /Font ~
/Subtype /Type1 /BaseFont /Helvetica >> >> >> /Contents ~D 0 R >>~%endobj~%"
                    number (1+ number))
            objects)
      (push (format nil "~D 0 R" number) kids)
      (push (format nil "~D 0 obj~%~A~%endobj~%" (1+ number)
                    (stream-of (format nil "BT /F1 12 Tf 10 50 Td (~A) Tj ET"
                                       line)))
            objects)
      (incf number 2))
    (format nil "%PDF-1.4~%1 0 obj~%<< /Type /Catalog /Pages 2 0 R >>~%~
endobj~%2 0 obj~%<< /Type /Pages /Kids [~{~A~^ ~}] /Count ~D >>~%endobj~%~
~{~A~}trailer~%<< /Root 1 0 R /Size ~D >>~%%%EOF~%"
            (reverse kids) (length pages) (reverse objects) number)))

(defmacro with-pdf-buffer ((buffer &rest pages) &body body)
  "Run BODY with BUFFER bound to the viewer buffer of a PDF that has PAGES,
and take the buffer out of the list of the buffers afterwards."
  `(with-temp-tree (root (list (cons "doc.pdf"
                                     (make-pdf-text ,@pages))))
     (let ((,buffer (open-viewer-buffer (tree-path root "doc.pdf"))))
       (unwind-protect (progn ,@body)
         (unregister-buffer ,buffer)))))

(test a-pdf-has-a-viewer-of-its-own
  "A file that ends in .pdf is for the :PDF viewer, in any case, and its
buffer is a PDF buffer."
  (is (eq :pdf (viewer-for "/a/locutus.pdf")))
  (is (eq :pdf (viewer-for "/a/LOCUTUS.PDF")))
  (with-pdf-buffer (buffer "alpha")
    (is (typep buffer 'pdf-buffer))))

(test the-pages-of-a-pdf-are-counted-and-made-as-asked
  "The buffer has a page for each of the pages of the file."
  (with-pdf-buffer (buffer "alpha" "beta" "gamma")
    (is (= 3 (pdf-buffer-page-count buffer)))
    (is (null (pdf-buffer-error buffer)))
    (is (pdf-buffer-page buffer 2))
    (is (null (pdf-buffer-page buffer 3)))
    (is (string= "beta"
                 (yogi/library/pdf-text:ptext-string
                  (pdf-buffer-text buffer 1))))))

(test a-file-that-is-not-a-pdf-says-why
  "A file that is not a PDF has no pages, and the buffer says why."
  (with-temp-tree (root '(("bad.pdf" . "this is not a PDF")))
    (let ((buffer (open-viewer-buffer (tree-path root "bad.pdf"))))
      (unwind-protect
           (progn (is (zerop (pdf-buffer-page-count buffer)))
                  (is (stringp (pdf-buffer-error buffer))))
        (unregister-buffer buffer)))))

(test the-current-page-is-kept-in-the-file
  "Going to a page keeps it between the first and the last."
  (with-pdf-buffer (buffer "a" "b" "c")
    (is (= 2 (pdf-buffer-goto buffer 9)))
    (is (= 0 (pdf-buffer-goto buffer -4)))
    (is (= 1 (pdf-buffer-goto buffer 1)))
    (is (= 1 (pdf-buffer-current buffer)))))

(test a-search-goes-through-all-the-pages
  "A search finds its hits on every page, the first from the current page
is the current hit, and stepping goes round, changing the page."
  (with-pdf-buffer (buffer "one beta" "two" "three Beta four beta")
    (is (= 3 (pdf-buffer-search buffer "beta")))
    (is (= 0 (pdf-buffer-match-index buffer)))
    (is (equal '(0 2 2)
               (map 'list #'first (pdf-buffer-matches buffer))))
    (pdf-buffer-step-match buffer 1)
    (is (= 2 (pdf-buffer-current buffer)))
    (pdf-buffer-step-match buffer 2)
    (is (= 0 (pdf-buffer-current buffer)))
    (pdf-buffer-step-match buffer -1)
    (is (= 2 (pdf-buffer-match-index buffer)))
    (is (= 2 (length (pdf-buffer-match-rects buffer 2))))
    (is (= 1 (count-if #'fifth (pdf-buffer-match-rects buffer 2))))
    (is (zerop (pdf-buffer-search buffer "zeta")))
    (is (null (pdf-buffer-match-index buffer)))
    (is (null (pdf-buffer-step-match buffer 1)))
    (pdf-buffer-search buffer "")
    (is (zerop (length (pdf-buffer-matches buffer))))))

(test a-search-starts-at-the-current-page
  "The first hit is the first one on the current page or after it."
  (with-pdf-buffer (buffer "beta" "beta" "beta")
    (pdf-buffer-goto buffer 1)
    (pdf-buffer-search buffer "beta")
    (is (= 1 (pdf-buffer-match-index buffer)))))

(test a-selection-is-text-over-pages
  "A selection is the text between two places, in whichever order they
were given, and over pages, with a break between them."
  (with-pdf-buffer (buffer "alpha beta" "gamma delta")
    (is (not (pdf-buffer-selection-p buffer)))
    (pdf-buffer-select buffer '(0 . 6) '(1 . 5))
    (is (pdf-buffer-selection-p buffer))
    (is (string= (format nil "beta~%gamma")
                 (pdf-buffer-selection-string buffer)))
    (pdf-buffer-select buffer '(1 . 5) '(0 . 6))
    (is (string= (format nil "beta~%gamma")
                 (pdf-buffer-selection-string buffer)))
    (is (= 1 (length (pdf-buffer-selection-rects buffer 0))))
    (pdf-buffer-select-all buffer)
    (is (string= (format nil "alpha beta~%gamma delta")
                 (pdf-buffer-selection-string buffer)))
    (pdf-buffer-select-word buffer 1 7)
    (is (string= "delta" (pdf-buffer-selection-string buffer)))
    (is (null (pdf-buffer-selection-rects buffer 0)))
    (pdf-buffer-clear-selection buffer)
    (is (null (pdf-buffer-selection-string buffer)))))

(test turning-the-buffer-turns-its-pages
  "A turn swaps the width and the height of the pages, keeps a search,
and drops the selection."
  (with-pdf-buffer (buffer "alpha beta")
    (pdf-buffer-search buffer "beta")
    (pdf-buffer-select-all buffer)
    (is (= 200 (page-size (pdf-buffer-page buffer 0))))
    (turn-viewer-buffer buffer 1)
    (is (= 100 (page-size (pdf-buffer-page buffer 0))))
    (is (not (pdf-buffer-selection-p buffer)))
    (is (= 1 (length (pdf-buffer-matches buffer))))))

(test showing-another-file-reads-it
  "A buffer that is made to show another file has the pages of that one,
and no search."
  (with-temp-tree (root (list (cons "a.pdf" (make-pdf-text "one"))
                              (cons "b.pdf" (make-pdf-text "two" "three"))))
    (let ((buffer (open-viewer-buffer (tree-path root "a.pdf"))))
      (unwind-protect
           (progn
             (pdf-buffer-search buffer "one")
             (is (= 1 (pdf-buffer-page-count buffer)))
             (retarget-viewer-buffer buffer (tree-path root "b.pdf"))
             (is (string= (tree-path root "b.pdf")
                          (viewer-buffer-path buffer)))
             (is (= 2 (pdf-buffer-page-count buffer)))
             (is (zerop (length (pdf-buffer-matches buffer)))))
        (unregister-buffer buffer)))))
