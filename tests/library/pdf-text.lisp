(defpackage :yogi/tests/library/pdf-text
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/tests/library/pdf-content
                #:page-doc)
  (:import-from :yogi/library/pdf-page
                #:document-pages
                #:page-size
                #:turned-page)
  (:import-from :yogi/library/pdf-text
                #:extract-page-text
                #:ptext-length
                #:ptext-line-range
                #:ptext-position-at
                #:ptext-rects
                #:ptext-search
                #:ptext-string
                #:ptext-substring
                #:ptext-word-range)
  (:documentation "Tests for YOGI/LIBRARY/PDF-TEXT."))

(in-package :yogi/tests/library/pdf-text)

;;; Code:

(in-suite library-suite)

(defparameter *font*
  "<< /Font << /F1 << /Type /Font /Subtype /Type1
/BaseFont /Helvetica >> >> >>"
  "The resources of a page that has the font F1.")

(defparameter *two-lines*
  "BT /F1 12 Tf 10 150 Td (Hello world) Tj 0 -20 Td (second line) Tj ET"
  "A content that shows two lines of text, 20 points apart.")

(defun page-text (content)
  "Return the text of the first page of a document that has CONTENT."
  (let ((doc (page-doc content :resources *font*)))
    (extract-page-text (aref (document-pages doc) 0))))

(test the-lines-of-a-page-are-read-in-order
  "Two lines of a page are its text, with a break between them."
  (is (string= (format nil "Hello world~%second line")
               (ptext-string (page-text *two-lines*)))))

(test a-page-without-text-has-none
  "A page that shows no text has no characters."
  (is (zerop (ptext-length (page-text "0 0 10 10 re f")))))

(test a-word-in-two-pieces-is-one-word
  "Pieces of a line that follow each other close are one word, and a gap
that is wide has a space."
  (let ((text (page-text "BT /F1 12 Tf 10 150 Td (Hel) Tj (lo) Tj
50 0 Td (there) Tj ET")))
    (is (string= "Hello there" (ptext-string text)))))

(test a-search-finds-the-places-of-a-word
  "A search finds a word, whatever its case, as the places of its first
and last characters, and may reach over the break between lines."
  (let ((text (page-text *two-lines*)))
    (is (equal '((6 . 11)) (ptext-search text "world")))
    (is (equal '((6 . 11)) (ptext-search text "WORLD")))
    (is (null (ptext-search text "WORLD" :case-fold nil)))
    (is (equal '((6 . 18)) (ptext-search text "world second")))
    (is (null (ptext-search text "absent")))))

(test the-boxes-of-a-hit-are-where-the-text-is
  "The box of a word is on the page, to the right of the start of its line
and as high as the text, 12 points, more or less."
  (let* ((text (page-text *two-lines*))
         (boxes (ptext-rects text 0 5)))
    (is (= 1 (length boxes)))
    (destructuring-bind (x0 y0 x1 y1) (first boxes)
      (is (< 9 x0 11))
      (is (< x0 x1))
      (is (< y0 150 y1))
      (is (< 8 (- y1 y0) 14)))))

(test a-hit-over-two-lines-has-two-boxes
  "A hit that reaches over a break has a box for each line."
  (let ((text (page-text *two-lines*)))
    (is (= 2 (length (ptext-rects text 6 18))))))

(test a-point-is-nearest-to-a-place
  "A point left of the first line is the place 0, one right of the last
line is the end, and one on the second line is among its characters."
  (let ((text (page-text *two-lines*)))
    (is (= 0 (ptext-position-at text 0 152)))
    (is (= (ptext-length text) (ptext-position-at text 190 130)))
    (let ((place (ptext-position-at text 20 132)))
      (is (<= 12 place 18)))))

(test a-word-and-a-line-are-found-from-a-place
  "The word at a place is the one that has it, and the line at a place is
that line without its break."
  (let ((text (page-text *two-lines*)))
    (is (equal '(6 11) (multiple-value-list (ptext-word-range text 8))))
    (is (equal '(12 18) (multiple-value-list (ptext-word-range text 14))))
    (is (equal '(0 11) (multiple-value-list (ptext-line-range text 3))))
    (is (string= "second line"
                 (multiple-value-bind (s e) (ptext-line-range text 15)
                   (ptext-substring text s e))))))

(test a-turned-page-has-its-text-turned
  "A page turned a quarter has the width and the height changed, and its
text is still read."
  (let* ((doc (page-doc *two-lines* :resources *font*))
         (page (aref (document-pages doc) 0))
         (turned (turned-page page 1)))
    (is (eq page (turned-page page 4)))
    (multiple-value-bind (w h) (page-size page)
      (multiple-value-bind (tw th) (page-size turned)
        (is (= w th))
        (is (= h tw))))
    (is (string= (format nil "Hello world~%second line")
                 (ptext-string (extract-page-text turned))))
    (destructuring-bind (x0 y0 x1 y1)
        (first (ptext-rects (extract-page-text turned) 0 5))
      (is (< y0 y1))
      (is (< x0 x1)))))
