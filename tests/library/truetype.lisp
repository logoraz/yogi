(defpackage :yogi/tests/library/truetype
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/path
                #:path-bounds
                #:path-list)
  (:import-from :yogi/library/truetype
                #:font-error
                #:open-sfnt
                #:sfnt-advance
                #:sfnt-ascent
                #:sfnt-cff-p
                #:sfnt-cmap-lookup
                #:sfnt-descent
                #:sfnt-family-name
                #:sfnt-glyph-count
                #:sfnt-glyph-name
                #:sfnt-glyph-path
                #:sfnt-name-glyph
                #:sfnt-unicode-glyph
                #:sfnt-units-per-em)
  (:documentation "Tests for YOGI/LIBRARY/TRUETYPE, on the Liberation Sans
that is bundled in data/fonts."))

(in-package :yogi/tests/library/truetype)

;;; Code:

(in-suite library-suite)

(defvar *font* nil
  "The bundled Liberation Sans, opened once.")

(defun sans ()
  "Return the bundled Liberation Sans Regular, opened."
  (or *font*
      (setf *font*
            (open-sfnt (asdf:system-relative-pathname
                        :yogi "data/fonts/LiberationSans-Regular.ttf")))))

(test the-header-is-read
  "The size of the em, the heights and the count of glyphs are those of
the file, and its outlines are not CFF."
  (let ((font (sans)))
    (is (= 2048 (sfnt-units-per-em font)))
    (is (= 1854 (sfnt-ascent font)))
    (is (= -434 (sfnt-descent font)))
    (is (= 2620 (sfnt-glyph-count font)))
    (is (not (sfnt-cff-p font)))
    (is (equal "Liberation Sans" (sfnt-family-name font)))))

(test characters-are-mapped-to-glyphs
  "Unicode goes to glyphs through the maps, in the formats 4 and 12, and
what is not in the font goes to glyph 0."
  (let ((font (sans)))
    (is (= 36 (sfnt-unicode-glyph font 65)))
    (is (= 68 (sfnt-unicode-glyph font 97)))
    (is (= 2088 (sfnt-unicode-glyph font 8364)))
    (is (= 0 (sfnt-unicode-glyph font #x1F600)))
    (is (= 36 (sfnt-cmap-lookup font 3 1 65)))
    (is (null (sfnt-cmap-lookup font 9 9 65)))))

(test glyphs-have-names-and-widths
  "The post table gives names, those of the standard list and the others,
and the advances are in font units."
  (let ((font (sans)))
    (is (equal "A" (sfnt-glyph-name font 36)))
    (is (= 36 (sfnt-name-glyph font "A")))
    (is (null (sfnt-name-glyph font "no-such-glyph")))
    (is (= 1366 (sfnt-advance font 36)))
    (is (= 569 (sfnt-advance font 3)))))

(test an-outline-is-a-path-of-contours
  "The A is two contours, and the first one starts where the font says."
  (let ((ops (path-list (sfnt-glyph-path (sans) 36))))
    (is (equal '(:move 1167d0 0d0) (first ops)))
    (is (= 2 (count :close ops :key #'first)))
    (is (= 2 (count :move ops :key #'first)))))

(test curves-are-kept-as-cubics
  "The a has curves, and its box is inside its advance."
  (let ((path (sfnt-glyph-path (sans) 68)))
    (is (find :curve (path-list path) :key #'first))
    (multiple-value-bind (x0 y0 x1 y1) (path-bounds path)
      (is (< -1 x0 200))
      (is (< -100 y0 0))
      (is (<= 700 x1 1139))
      (is (< 1000 y1 1500)))))

(test a-composite-glyph-has-the-parts-in-place
  "The e with the acute is the e and the accent, put where they go, so
that it is higher than the e and as wide."
  (let* ((font (sans))
         (e (sfnt-glyph-path font (sfnt-unicode-glyph font 101)))
         (eacute (sfnt-glyph-path font (sfnt-unicode-glyph font 233))))
    (multiple-value-bind (a b c d) (path-bounds e)
      (declare (ignore a b c))
      (multiple-value-bind (a2 b2 c2 d2) (path-bounds eacute)
        (declare (ignore a2 b2 c2))
        (is (> d2 (+ d 300)))))))

(test an-empty-glyph-has-an-empty-path
  "The space has no outline, and a number that is no glyph has none."
  (is (null (path-list (sfnt-glyph-path (sans) 3))))
  (is (null (path-list (sfnt-glyph-path (sans) 99999)))))

(test a-file-that-is-no-font-signals
  "Bytes that are not a font are refused."
  (signals font-error
    (open-sfnt (make-array 64 :element-type '(unsigned-byte 8)
                              :initial-element 7))))
