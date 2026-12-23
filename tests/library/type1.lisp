(defpackage :yogi/tests/library/type1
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
                #:font-error)
  (:import-from :yogi/library/type1
                #:open-type1
                #:type1-advance
                #:type1-encoding-names
                #:type1-glyph-names
                #:type1-glyph-path
                #:type1-has-glyph
                #:type1-units-per-em)
  (:documentation "Tests of the Type 1 reader. The font is made here: a
few glyphs with charstrings that are encrypted in the way of the format."))

(in-package :yogi/tests/library/type1)

(in-suite library-suite)

(defun encrypt (bytes key lead)
  "Return BYTES encrypted with KEY after LEAD bytes of filler."
  (let ((r key) (out '()))
    (dolist (p (append (loop :repeat lead :collect 0) (coerce bytes 'list)))
      (let ((c (logand 255 (logxor p (ash r -8)))))
        (setf r (logand #xFFFF (+ (* (+ c r) 52845) 22719)))
        (push c out)))
    (coerce (nreverse out) '(vector (unsigned-byte 8)))))

(defun number-bytes (v)
  "Return the charstring bytes of the integer V."
  (cond ((<= -107 v 107) (list (+ v 139)))
        ((<= 108 v 1131)
         (let ((w (- v 108))) (list (+ 247 (floor w 256)) (mod w 256))))
        ((<= -1131 v -108)
         (let ((w (- (- v) 108)))
           (list (+ 251 (floor w 256)) (mod w 256))))
        (t (error "number out of range"))))

(defun program (&rest items)
  "Return the bytes of a charstring of ITEMS: integers are numbers and
keywords operators."
  (loop :for item :in items
        :append (if (integerp item)
                    (number-bytes item)
                    (ecase item
                      (:hsbw '(13)) (:rmoveto '(21)) (:rlineto '(5))
                      (:closepath '(9)) (:endchar '(14)) (:callsubr '(10))
                      (:return '(11)) (:hlineto '(6)) (:vlineto '(7))
                      (:div '(12 12)) (:seac '(12 6))
                      (:rrcurveto '(8))))))

(defun ascii (string)
  "Return the codes of STRING."
  (map 'list #'char-code string))

(defun charstring-entry (name bytes)
  "Return the text of one CharStrings entry of NAME for BYTES."
  (let ((cipher (encrypt bytes 4330 4)))
    (append (ascii (format nil "/~A ~D RD " name (length cipher)))
            (coerce cipher 'list)
            (ascii " ND
"))))

(defun make-font ()
  "Return the bytes of a small Type 1 font."
  (let* ((triangle (program 50 600 :hsbw 0 0 :rmoveto 500 0 :rlineto
                            -250 700 :rlineto :closepath :endchar))
         (subr-call (program 0 500 :hsbw 10 :callsubr :endchar))
         (subr (encrypt (program 100 0 :rmoveto 100 :hlineto 100 :vlineto
                                 :closepath :return)
                        4330 4))
         (acute (program 0 300 :hsbw 100 800 :rmoveto 100 100 :rlineto
                         -100 0 :rlineto :closepath :endchar))
         (accented (program 50 600 :hsbw 0 50 100 65 194 :seac))
         (division (program 0 700 :hsbw 1 2 :div 0 :rmoveto 10 :hlineto
                            :closepath :endchar))
         (private
           (append
            (ascii "dup /Private 8 dict dup begin
/RD {string currentfile exch readstring pop} executeonly def
/ND {noaccess def} executeonly def
/Subrs 11 array
dup 10 ")
            (ascii (format nil "~D RD " (length subr)))
            (coerce subr 'list)
            (ascii " NP
ND
2 index /CharStrings 5 dict dup begin
")
            (charstring-entry ".notdef" (program 0 500 :hsbw :endchar))
            (charstring-entry "A" triangle)
            (charstring-entry "acute" acute)
            (charstring-entry "Aacute" accented)
            (charstring-entry "Q" subr-call)
            (charstring-entry "D" division)
            (ascii "end end readonly put noaccess put
dup /FontName get exch definefont pop
mark currentfile closefile
")))
         (clear (ascii "%!PS-AdobeFont-1.0: Locutus 1.0
11 dict begin
/FontName /Locutus def
/FontMatrix [0.001 0 0 0.001 0 0] readonly def
/Encoding 256 array
0 1 255 {1 index exch /.notdef put} for
dup 65 /A put
dup 66 /Aacute put
readonly def
currentdict end
currentfile eexec
")))
    (coerce (append clear
                    (coerce (encrypt (coerce private '(vector
                                                       (unsigned-byte 8)))
                                     55665 4)
                            'list))
            '(vector (unsigned-byte 8)))))

(test type1-names-and-matrix
  "The glyph names come in the order of the file and the matrix gives
the units."
  (let ((font (open-type1 (make-font))))
    (is (equal '(".notdef" "A" "acute" "Aacute" "Q" "D")
               (type1-glyph-names font)))
    (is (= 1000 (type1-units-per-em font)))
    (is (type1-has-glyph font "A"))
    (is (not (type1-has-glyph font "Z")))))

(test type1-outline
  "A charstring draws its path and gives its advance."
  (let ((font (open-type1 (make-font))))
    (is (= 600 (type1-advance font "A")))
    (is (equal '((:move 50 0) (:line 550 0) (:line 300 700) (:close))
               (mapcar (lambda (op)
                         (cons (first op)
                               (mapcar #'round (rest op))))
                       (path-list (type1-glyph-path font "A")))))))

(test type1-subroutine
  "A call of a subroutine runs the code in it."
  (let ((font (open-type1 (make-font))))
    (multiple-value-bind (x0 y0 x1 y1)
        (path-bounds (type1-glyph-path font "Q"))
      (is (equal '(100 0 200 100)
                 (mapcar #'round (list x0 y0 x1 y1)))))))

(test type1-seac
  "An accented glyph draws its base and its accent, moved."
  (let* ((font (open-type1 (make-font)))
         (path (type1-glyph-path font "Aacute")))
    (multiple-value-bind (x0 y0 x1 y1) (path-bounds path)
      (is (= 50 (round x0)))
      (is (= 0 (round y0)))
      (is (= 550 (round x1)))
      (is (= 1000 (round y1))))))

(test type1-div
  "The div operator divides the two numbers on the stack."
  (let ((font (open-type1 (make-font))))
    (is (= 700 (type1-advance font "D")))))

(test type1-encoding
  "The font gives its encoding by code."
  (let* ((font (open-type1 (make-font)))
         (names (type1-encoding-names font)))
    (is (equal "A" (aref names 65)))
    (is (equal "Aacute" (aref names 66)))
    (is (null (aref names 67)))))

(test type1-errors
  "Bytes that are no font signal an error."
  (signals font-error
    (open-type1 (coerce '(1 2 3 4) '(vector (unsigned-byte 8))))))
