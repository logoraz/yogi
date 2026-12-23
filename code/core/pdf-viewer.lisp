(defpackage :yogi/core/pdf-viewer
  (:use :cl)
  (:import-from :yogi/core/viewer
                #:define-viewer
                #:viewer-buffer
                #:viewer-buffer-path
                #:viewer-buffer-turns
                #:viewer-buffer-version)
  (:import-from :yogi/library/pdf-file
                #:open-pdf)
  (:import-from :yogi/library/pdf-page
                #:document-pages
                #:turned-page)
  (:import-from :yogi/library/pdf-text
                #:extract-page-text
                #:ptext-length
                #:ptext-line-range
                #:ptext-position-at
                #:ptext-rects
                #:ptext-search
                #:ptext-substring
                #:ptext-word-range)
  (:export #:pdf-buffer
           #:pdf-buffer-error
           #:pdf-buffer-page-count
           #:pdf-buffer-page
           #:pdf-buffer-text
           #:pdf-buffer-current
           #:pdf-buffer-fit
           #:pdf-buffer-query
           #:pdf-buffer-matches
           #:pdf-buffer-match-index
           #:pdf-buffer-goto
           #:pdf-buffer-search
           #:pdf-buffer-clear-search
           #:pdf-buffer-step-match
           #:pdf-buffer-match-rects
           #:pdf-buffer-select
           #:pdf-buffer-select-word
           #:pdf-buffer-select-line
           #:pdf-buffer-select-all
           #:pdf-buffer-clear-selection
           #:pdf-buffer-selection-p
           #:pdf-buffer-selection-string
           #:pdf-buffer-selection-rects
           #:pdf-buffer-place-at)
  (:documentation "A PDF that yogi shows as it looks: the pages of the
file, the one that is current, the text on each page, a search through all
of them and a selection of text, with no toolkit and no window.

The pages are made when they are asked for, and so is the text of a page,
which is kept until the file or its turn changes. A page is of the file as
the buffer turns it. Places in the text are a page index and a place
between two characters of the text of the page; the boxes of a place are in
points of the page, with the origin at its lower left and y going up, as
the library draws a page. A selection has an anchor and a head, each a
page and a place, and may reach over pages. What draws the pages is the
toolkit's."))

(in-package :yogi/core/pdf-viewer)

;;; Code:

(defclass pdf-buffer (viewer-buffer)
  ((document :initform nil :accessor pdf-buffer-document
             :documentation "The open file, a document of the library, or
NIL when it is not read yet, or could not be.")
   (error :initform nil :accessor pdf-buffer-error
          :documentation "Why the file could not be read, a string, or NIL.")
   (loaded :initform nil :accessor pdf-buffer-loaded
           :documentation "The path and version of the file that
DOCUMENT is of, a cons, to tell when the buffer shows another.")
   (pages :initform (vector) :accessor pdf-buffer-pages
          :documentation "The pages of the file, turned, made as asked
for, a vector with NIL for those not made.")
   (texts :initform (make-hash-table) :accessor pdf-buffer-texts
          :documentation "The text of each page that has been asked for,
by the index of the page.")
   (turned :initform 0 :accessor pdf-buffer-turned
           :documentation "The turn that the pages and texts were made
for.")
   (current :initform 0 :accessor pdf-buffer-current
            :documentation "The index of the page that is shown, from 0.")
   (fit :initform :width :accessor pdf-buffer-fit
        :documentation "What the pane fits when the zoom is NIL: :WIDTH
or :PAGE.")
   (query :initform "" :accessor pdf-buffer-query
          :documentation "What is searched for, a string.")
   (matches :initform (vector) :accessor pdf-buffer-matches
            :documentation "The hits of the search, a vector of
(PAGE START END), in order.")
   (match-index :initform nil :accessor pdf-buffer-match-index
                :documentation "The index in MATCHES of the hit that is
current, or NIL.")
   (anchor :initform nil :accessor pdf-buffer-anchor
           :documentation "Where the selection began, (PAGE . PLACE), or
NIL.")
   (head :initform nil :accessor pdf-buffer-head
         :documentation "Where the selection reaches, (PAGE . PLACE)."))
  (:documentation "A PDF that a pane shows as it looks."))

;;; The file

(defun refresh (buffer)
  "Read the file of BUFFER when it has not been, or the buffer shows
another now, and make the pages and texts new when the turn is another."
  (let ((key (cons (viewer-buffer-path buffer)
                   (viewer-buffer-version buffer))))
    (unless (equal key (pdf-buffer-loaded buffer))
      (when (pdf-buffer-loaded buffer)
        (pdf-buffer-clear-search buffer)
        (pdf-buffer-clear-selection buffer))
      (setf (pdf-buffer-loaded buffer) key
            (pdf-buffer-document buffer) nil
            (pdf-buffer-error buffer) nil
            (pdf-buffer-pages buffer) (vector)
            (pdf-buffer-current buffer) 0)
      (clrhash (pdf-buffer-texts buffer))
      (handler-case
          (let ((doc (open-pdf (viewer-buffer-path buffer))))
            (setf (pdf-buffer-document buffer) doc
                  (pdf-buffer-pages buffer)
                  (make-array (length (document-pages doc))
                              :initial-element nil)))
        (error (condition)
          (setf (pdf-buffer-error buffer) (princ-to-string condition)))))
    (unless (eql (pdf-buffer-turned buffer) (viewer-buffer-turns buffer))
      (setf (pdf-buffer-turned buffer) (viewer-buffer-turns buffer))
      (fill (pdf-buffer-pages buffer) nil)
      (clrhash (pdf-buffer-texts buffer))
      (pdf-buffer-clear-selection buffer)
      (when (plusp (length (pdf-buffer-query buffer)))
        (pdf-buffer-search buffer (pdf-buffer-query buffer))))
    buffer))

(defun pdf-buffer-page-count (buffer)
  "Return how many pages the file of BUFFER has, 0 when it can not be
read."
  (refresh buffer)
  (length (pdf-buffer-pages buffer)))

(defun pdf-buffer-page (buffer index)
  "Return the page INDEX of BUFFER, from 0, turned as the buffer is, or
NIL when there is none."
  (refresh buffer)
  (let ((pages (pdf-buffer-pages buffer)))
    (when (< -1 index (length pages))
      (or (aref pages index)
          (setf (aref pages index)
                (turned-page (aref (document-pages
                                    (pdf-buffer-document buffer))
                                   index)
                             (viewer-buffer-turns buffer)))))))

(defun pdf-buffer-text (buffer index)
  "Return the text of the page INDEX of BUFFER, from the library, made
once. A page that can not be read has no text."
  (let ((page (pdf-buffer-page buffer index)))
    (when page
      (or (gethash index (pdf-buffer-texts buffer))
          (setf (gethash index (pdf-buffer-texts buffer))
                (handler-case (extract-page-text page)
                  (error () (yogi/library/pdf-text:ptext-empty))))))))

(defun pdf-buffer-goto (buffer index)
  "Make the page INDEX, from 0, the current page of BUFFER, kept between
the first and the last. Return the index."
  (let ((count (pdf-buffer-page-count buffer)))
    (setf (pdf-buffer-current buffer)
          (max 0 (min index (1- count))))))

;;; Search

(defun pdf-buffer-clear-search (buffer)
  "Forget the search of BUFFER."
  (setf (pdf-buffer-query buffer) ""
        (pdf-buffer-matches buffer) (vector)
        (pdf-buffer-match-index buffer) nil))

(defun pdf-buffer-search (buffer query)
  "Search all the pages of BUFFER for QUERY, a string, and make the first
hit from the current page on the current hit. Return how many hits there
are. An empty query clears the search."
  (refresh buffer)
  (if (zerop (length query))
      (progn (pdf-buffer-clear-search buffer) 0)
      (let ((hits '()))
        (dotimes (index (length (pdf-buffer-pages buffer)))
          (let ((text (pdf-buffer-text buffer index)))
            (dolist (hit (and text (ptext-search text query)))
              (push (list index (car hit) (cdr hit)) hits))))
        (setf (pdf-buffer-query buffer) query
              (pdf-buffer-matches buffer) (coerce (nreverse hits) 'vector)
              (pdf-buffer-match-index buffer)
              (and (plusp (length (pdf-buffer-matches buffer)))
                   (or (position-if (lambda (hit)
                                      (>= (first hit)
                                          (pdf-buffer-current buffer)))
                                    (pdf-buffer-matches buffer))
                       0)))
        (length (pdf-buffer-matches buffer)))))

(defun pdf-buffer-step-match (buffer step)
  "Make the hit STEP places on from the current one, going round at the
ends, the current hit, and its page the current page. Return the index of
the hit, or NIL when there are none."
  (let* ((matches (pdf-buffer-matches buffer))
         (n (length matches)))
    (when (plusp n)
      (let ((index (mod (+ (or (pdf-buffer-match-index buffer)
                               (if (plusp step) -1 0))
                           step)
                        n)))
        (setf (pdf-buffer-match-index buffer) index
              (pdf-buffer-current buffer) (first (aref matches index)))
        index))))

(defun pdf-buffer-match-rects (buffer index)
  "Return the boxes of the hits on the page INDEX of BUFFER, a list of
(X0 Y0 X1 Y1 CURRENT-P)."
  (let ((text (and (plusp (length (pdf-buffer-matches buffer)))
                   (pdf-buffer-text buffer index)))
        (rects '()))
    (when text
      (loop :for hit :across (pdf-buffer-matches buffer)
            :for at :from 0
            :when (= (first hit) index)
              :do (dolist (box (ptext-rects text (second hit) (third hit)))
                    (push (append box
                                  (list (eql at
                                             (pdf-buffer-match-index
                                              buffer))))
                          rects))))
    (nreverse rects)))

;;; Selection

(defun pdf-buffer-selection-p (buffer)
  "True when BUFFER has some text selected."
  (let ((a (pdf-buffer-anchor buffer)) (h (pdf-buffer-head buffer)))
    (and a h (not (equal a h)))))

(defun pdf-buffer-clear-selection (buffer)
  "Select nothing in BUFFER."
  (setf (pdf-buffer-anchor buffer) nil
        (pdf-buffer-head buffer) nil))

(defun pdf-buffer-place-at (buffer index x y)
  "Return the place of the page INDEX of BUFFER that the point (X, Y) of
the page is nearest to."
  (let ((text (pdf-buffer-text buffer index)))
    (if text (ptext-position-at text x y) 0)))

(defun pdf-buffer-select (buffer anchor head)
  "Select from ANCHOR to HEAD, each (PAGE . PLACE), in BUFFER."
  (setf (pdf-buffer-anchor buffer) anchor
        (pdf-buffer-head buffer) head))

(defun pdf-buffer-select-word (buffer index place)
  "Select the word at PLACE of the page INDEX in BUFFER."
  (let ((text (pdf-buffer-text buffer index)))
    (when text
      (multiple-value-bind (start end) (ptext-word-range text place)
        (pdf-buffer-select buffer (cons index start) (cons index end))))))

(defun pdf-buffer-select-line (buffer index place)
  "Select the line at PLACE of the page INDEX in BUFFER."
  (let ((text (pdf-buffer-text buffer index)))
    (when text
      (multiple-value-bind (start end) (ptext-line-range text place)
        (pdf-buffer-select buffer (cons index start) (cons index end))))))

(defun pdf-buffer-select-all (buffer)
  "Select the text of all the pages of BUFFER."
  (let ((count (pdf-buffer-page-count buffer)))
    (when (plusp count)
      (let ((last (pdf-buffer-text buffer (1- count))))
        (pdf-buffer-select buffer (cons 0 0)
                           (cons (1- count) (ptext-length last)))))))

(defun selection-ends (buffer)
  "Return the start and the end of the selection of BUFFER, in the order
of the pages, each (PAGE . PLACE), or NIL when there is none."
  (when (pdf-buffer-selection-p buffer)
    (let ((a (pdf-buffer-anchor buffer)) (h (pdf-buffer-head buffer)))
      (if (or (< (car a) (car h))
              (and (= (car a) (car h)) (<= (cdr a) (cdr h))))
          (values a h)
          (values h a)))))

(defun page-range (buffer index)
  "Return the start and the end of the selection on the page INDEX of
BUFFER, or NIL when it does not reach the page."
  (multiple-value-bind (from to) (selection-ends buffer)
    (when (and from (<= (car from) index (car to)))
      (let ((text (pdf-buffer-text buffer index)))
        (when text
          (values (if (= (car from) index) (cdr from) 0)
                  (if (= (car to) index) (cdr to) (ptext-length text))))))))

(defun pdf-buffer-selection-rects (buffer index)
  "Return the boxes of the selection on the page INDEX of BUFFER, a list
of (X0 Y0 X1 Y1)."
  (multiple-value-bind (start end) (page-range buffer index)
    (when (and start (< start end))
      (ptext-rects (pdf-buffer-text buffer index) start end))))

(defun pdf-buffer-selection-string (buffer)
  "Return the text that is selected in BUFFER, a line break between the
lines and between the pages, or NIL when nothing is selected."
  (multiple-value-bind (from to) (selection-ends buffer)
    (when from
      (with-output-to-string (out)
        (loop :for index :from (car from) :to (car to)
              :do (multiple-value-bind (start end) (page-range buffer index)
                    (when (and start (< start end))
                      (when (> index (car from)) (terpri out))
                      (write-string
                       (ptext-substring (pdf-buffer-text buffer index)
                                        start end)
                       out))))))))

(define-viewer :pdf :types '("pdf") :class 'pdf-buffer)
