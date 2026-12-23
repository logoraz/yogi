(defpackage :yogi/tests/library/cff
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/tests/library/inflate
                #:hex-octets)
  (:import-from :yogi/library/path
                #:path-bounds
                #:path-list)
  (:import-from :yogi/library/truetype
                #:font-error
                #:open-sfnt
                #:sfnt-glyph-path
                #:sfnt-unicode-glyph)
  (:import-from :yogi/library/cff
                #:cff-advance
                #:cff-cid-glyph
                #:cff-cid-p
                #:cff-encoding-glyph
                #:cff-font-name
                #:cff-glyph-count
                #:cff-glyph-name
                #:cff-glyph-path
                #:cff-name-glyph
                #:cff-units-per-em
                #:open-cff)
  (:documentation "Tests for YOGI/LIBRARY/CFF, on a font of six glyphs
that was made from the outlines of Liberation Sans."))

(in-package :yogi/tests/library/cff)

;;; Code:

(in-suite library-suite)

(defparameter *mini*
  (concatenate
   'string
   "0100040200010101054d696e690001010129f81b021e48828125c11f8b8b1e48"
   "828125c11f8b8b0c078f771c05521c05e405d00f8bf89512db1100010101054d"
   "696e6900000000010022004200cf000f00060200010021002400690105019401"
   "a11c0600f7611c058115faf91cfa7ffef906d71c0535151cfb17fa611c04e907"
   "0ef8cd0e1c05561c048f16fb35f830fd168bfb36fc30fb5a8bf8d31c0581f76d"
   "8bf8ca1cfa7f05fd391c04f115826f7a5473446a3419fb48fc63f8a38bfb49f8"
   "6578b979bf78c5190e1c0473f8327715fb6dfb02f70ef75cf774f71ff70ef7dc"
   "931ff7878f05c607f74443d1fb34fb354957fb0c7c1efb509c05f757aaf724ec"
   "f7971bf7a4f71efb14fb801ffc660720a155da9c9f8d90a11efb0407805e5c86"
   "5c1bfb1953cff729831f85065d3856514e6908684e407a341bb4f71b15f718f5"
   "cbf4c71fa8bf9ac1c21ae407fb5987368a4b82607b19336b5b4afb001afb09cd"
   "48f7091e0e1c0473f7a8f88b15fb10a52bbe481e48bed669ee1bd9ca9baaba1f"
   "baaaaab39cbbf7325e18fb3f4afb2736fb791bfb34fb0ebbea381f37ea61f722"
   "f7501af747b5f71ddfea1eeadef70cbbf72f1bf7d2f733fb54fc131f7307fb4e"
   "f71e1581f7066ede5bc008bf5b46a5311b34466e51581f58506f3b872508f736"
   "f8c4159f07f76df7b305f7636e06fbdefbaa050ef8cdf74f16f76ff757fb6f07"
   "0e")
  "The bytes of a CFF font, as hex: .notdef, space, A, a, eacute and
period, drawn in 2048 units to the em, with the FontMatrix
left as the default.")

(defvar *font* nil
  "The font of the tests, opened once.")

(defun mini ()
  "Return the small font, opened."
  (or *font* (setf *font* (open-cff (hex-octets *mini*)))))

(test the-header-and-the-names-are-read
  "The count of glyphs, the units, the name of the font and of its
glyphs."
  (let ((font (mini)))
    (is (= 6 (cff-glyph-count font)))
    (is (= 1000 (cff-units-per-em font)))
    (is (equal "Mini" (cff-font-name font)))
    (is (not (cff-cid-p font)))
    (is (equal "A" (cff-glyph-name font 2)))
    (is (= 4 (cff-name-glyph font "eacute")))
    (is (null (cff-name-glyph font "nothing")))))

(test the-built-in-encoding-is-the-standard-one
  "A font with no encoding of its own takes the standard one, by names."
  (let ((font (mini)))
    (is (= 2 (cff-encoding-glyph font 65)))
    (is (= 3 (cff-encoding-glyph font 97)))
    (is (= 0 (cff-encoding-glyph font 200)))
    (is (= 3 (cff-cid-glyph font 3)))))

(test widths-are-the-advances-of-the-glyphs
  "The width comes from the charstring, or is the default."
  (let ((font (mini)))
    (is (= 1366 (cff-advance font 2)))
    (is (= 569 (cff-advance font 1)))))

(test outlines-are-those-of-the-source-font
  "The A and the a come out as the outlines they were made from, within a
unit or two for the change of curves."
  (let ((cff (mini))
        (ttf (open-sfnt (asdf:system-relative-pathname
                         :yogi "data/fonts/LiberationSans-Regular.ttf"))))
    (dolist (pair '((2 . 65) (3 . 97) (4 . 233)))
      (let ((a (multiple-value-list
                (path-bounds (cff-glyph-path cff (car pair)))))
            (b (multiple-value-list
                (path-bounds
                 (sfnt-glyph-path
                  ttf (sfnt-unicode-glyph ttf (cdr pair)))))))
        (is (every (lambda (x y) (< (abs (- x y)) 3)) a b))))))

(test an-empty-glyph-has-no-outline
  "The space draws nothing, and a glyph that is not there either."
  (let ((font (mini)))
    (is (null (path-list (cff-glyph-path font 1))))
    (is (null (path-list (cff-glyph-path font 99))))))

(test bytes-that-are-no-font-signal
  "A file that does not start as CFF does is refused."
  (signals font-error
    (open-cff (make-array 16 :element-type '(unsigned-byte 8)
                             :initial-element 9))))
