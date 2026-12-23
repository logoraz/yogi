(defpackage :yogi/tests/library/pdf-font
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/tests/library/pdf-content
                #:page-doc
                #:render
                #:stream-object)
  (:import-from :yogi/library/path
                #:path-bounds)
  (:import-from :yogi/library/glyphlist
                #:glyph-unicode
                #:unicode-glyph-name)
  (:import-from :yogi/library/pdf-encoding
                #:*mac-roman-encoding*
                #:*symbol-encoding*
                #:*symbol-widths*
                #:*win-ansi-encoding*)
  (:documentation "Tests for the glyph list, the encodings, the fonts of
PDF and the text of the interpreter."))

(in-package :yogi/tests/library/pdf-font)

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
  "A small CFF font as hex: .notdef, space, A, a, eacute and period.")

(defparameter *helvetica*
  "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica
/Encoding /WinAnsiEncoding >>"
  "A font that is not embedded, one of the standard 14.")

(defun text-ops (content &key (font *helvetica*) extra)
  "Return what the content CONTENT does, with the font F1 made from FONT,
and the objects EXTRA, which are numbered from 6."
  (render (page-doc content
                    :resources "<< /Font << /F1 5 0 R >> >>"
                    :extra (cons font extra))))

(defun items (ops kind)
  "Return the items of OPS that are of KIND."
  (remove kind ops :key #'first :test-not #'eq))

(defun glyph-matrices (ops)
  "Return the matrices of the glyphs that OPS draw: the ones that follow
the matrix of the page."
  (mapcar #'second (rest (items ops :concat))))

(defun near (a b &optional (tolerance 1d-3))
  "True when the lists of numbers A and B are the same within TOLERANCE."
  (and (= (length a) (length b))
       (every (lambda (x y) (< (abs (- x y)) tolerance)) a b)))

(test glyph-names-are-characters
  "The list, the uniXXXX and uXXXX forms, and the suffixes and ligatures."
  (is (= 65 (glyph-unicode "A")))
  (is (= #x20AC (glyph-unicode "Euro")))
  (is (= #x20AC (glyph-unicode "uni20AC")))
  (is (= #x1F600 (glyph-unicode "u1F600")))
  (is (= 97 (glyph-unicode "a.alt")))
  (is (= 102 (glyph-unicode "f_i")))
  (is (null (glyph-unicode "no-such-glyph")))
  (is (equal "eacute" (unicode-glyph-name 233))))

(test the-encodings-have-their-names
  "A few codes of each encoding."
  (is (equal "Euro" (aref *win-ansi-encoding* #x80)))
  (is (equal "eacute" (aref *win-ansi-encoding* #xE9)))
  (is (equal "bullet" (aref *win-ansi-encoding* #x95)))
  (is (equal "eacute" (aref *mac-roman-encoding* #x8E)))
  (is (equal "alpha" (aref *symbol-encoding* 97)))
  (is (= 250 (aref *symbol-widths* 32))))

(test a-standard-font-is-drawn-by-its-stand-in
  "Helvetica that is not embedded is drawn from Liberation Sans, at the
size and the place that the text says."
  (let ((ops (text-ops "BT /F1 12 Tf 10 20 Td (A) Tj ET")))
    (is (= 1 (length (items ops :fill))))
    (is (near (list (/ 12d0 2048) 0d0 0d0 (/ 12d0 2048) 10d0 20d0)
              (first (glyph-matrices ops))))))

(test the-text-moves-on-by-the-widths
  "The second glyph is a width of the first from it: 667 of a 1000 for
the A of Helvetica, at the size 12."
  (let ((m (glyph-matrices (text-ops "BT /F1 12 Tf 10 20 Td (AA) Tj ET"))))
    (is (= 2 (length m)))
    (is (near (list (+ 10 (* 12 1366/2048))) (list (fifth (second m)))))))

(test widths-of-the-pdf-are-used
  "With Widths the advance is theirs, and Tc, Tw and Tz change it."
  (let* ((font "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica
/FirstChar 65 /LastChar 65 /Widths [1000] >>")
         (m (glyph-matrices
             (text-ops "BT /F1 10 Tf 2 Tc 50 Tz (AA) Tj ET" :font font))))
    (is (near (list (* 0.5 (+ 10 2))) (list (fifth (second m)))))))

(test differences-change-the-glyph
  "A Differences array makes the code 65 the glyph B."
  (let* ((font "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica
/Encoding << /Type /Encoding /Differences [65 /B] >> >>")
         (plain (first (items (text-ops "BT /F1 12 Tf (A) Tj ET") :fill)))
         (changed (first (items (text-ops "BT /F1 12 Tf (A) Tj ET"
                                          :font font)
                                :fill))))
    (is (not (equal (second plain) (second changed))))))

(test the-render-mode-chooses-fill-and-stroke
  "Mode 0 fills, 1 strokes, 2 does both, and 3 draws nothing."
  (flet ((kinds-of (mode)
           (mapcar #'first
                   (remove-if-not
                    (lambda (op) (member (first op) '(:fill :stroke)))
                    (text-ops (format nil "BT /F1 12 Tf ~D Tr (A) Tj ET"
                                      mode))))))
    (is (equal '(:fill) (kinds-of 0)))
    (is (equal '(:stroke) (kinds-of 1)))
    (is (equal '(:fill :stroke) (kinds-of 2)))
    (is (null (kinds-of 3)))))

(test an-embedded-cff-font-is-drawn-through-a-cid-font
  "A Type 0 font with Identity-H and a CFF in it draws the glyph that the
two byte code names, and uses DW for the advance."
  (let* ((font "<< /Type /Font /Subtype /Type0 /BaseFont /Mini
/Encoding /Identity-H /DescendantFonts [6 0 R] >>")
         (cid "<< /Type /Font /Subtype /CIDFontType0 /BaseFont /Mini
/DW 500 /FontDescriptor 7 0 R >>")
         (descriptor "<< /Type /FontDescriptor /FontName /Mini /Flags 4
/FontFile3 8 0 R >>")
         (ops (text-ops "BT /F1 10 Tf <00020002> Tj ET" :font font
                        :extra (list cid descriptor
                                     (stream-object
                                      "/Subtype /CIDFontType0C
/Filter /ASCIIHexDecode"
                                      (concatenate 'string *mini* ">")))))
         (m (glyph-matrices ops)))
    (is (= 2 (length (items ops :fill))))
    (is (near (list (/ 10d0 1000) 0d0 0d0 (/ 10d0 1000)
                    5d0 0d0)
              (second m) 1d-2))))

(test a-type-3-font-runs-its-glyph-programs
  "The char proc of the glyph is run, in the font matrix, and the advance
is the width times the font matrix."
  (let* ((font "<< /Type /Font /Subtype /Type3 /FontBBox [0 0 100 100]
/FontMatrix [0.01 0 0 0.01 0 0] /CharProcs << /sq 6 0 R >>
/Encoding << /Type /Encoding /Differences [97 /sq] >>
/FirstChar 97 /LastChar 97 /Widths [100] >>")
         (ops (text-ops "BT /F1 10 Tf (aa) Tj ET" :font font
                        :extra (list (stream-object
                                      "" "100 0 d0 0 0 100 100 re f")))))
    (is (= 2 (length (items ops :fill))))
    (is (near '(1d-1 0d0 0d0 1d-1 10d0 0d0)
              (second (glyph-matrices ops))
              1d-2))))
