(defpackage :yogi/library/cff
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:import-from :yogi/library/path
                #:make-path
                #:path-close
                #:path-curve-to
                #:path-line-to
                #:path-move-to)
  (:import-from :yogi/library/truetype
                #:font-error
                #:read-s16
                #:read-s32
                #:read-u16
                #:read-u32
                #:read-u8)
  (:export #:cff
           #:open-cff
           #:cff-cid-p
           #:cff-glyph-count
           #:cff-units-per-em
           #:cff-font-name
           #:cff-glyph-path
           #:cff-advance
           #:cff-glyph-name
           #:cff-name-glyph
           #:cff-cid-glyph
           #:cff-encoding-glyph
           #:*standard-strings*
           #:*standard-encoding*)
  (:documentation "Fonts of the Compact Font Format: the INDEX structures,
the DICTs, the charsets and encodings, and the outlines of Type 2, which
are run as a program that draws a path, hints skipped, subroutines called,
flex and the old accent form of endchar done. Fonts that are CID keyed, with
a font dictionary for each range of glyphs, are read as well. The outlines
are in the units of the font, with the y axis up. This is what the
FontFile3 of a PDF holds, and what the CFF table of an OpenType file is.
Nothing here needs yogi or a window."))

(in-package :yogi/library/cff)

;;; Code:

(defparameter *standard-strings*
  #(".notdef" "space" "exclam" "quotedbl" "numbersign" "dollar" "percent"
    "ampersand" "quoteright" "parenleft" "parenright" "asterisk" "plus"
    "comma" "hyphen" "period" "slash" "zero" "one" "two" "three" "four"
    "five" "six" "seven" "eight" "nine" "colon" "semicolon" "less" "equal"
    "greater" "question" "at" "A" "B" "C" "D" "E" "F" "G" "H" "I" "J" "K" "L"
    "M" "N" "O" "P" "Q" "R" "S" "T" "U" "V" "W" "X" "Y" "Z" "bracketleft"
    "backslash" "bracketright" "asciicircum" "underscore" "quoteleft" "a" "b"
    "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m" "n" "o" "p" "q" "r" "s" "t"
    "u" "v" "w" "x" "y" "z" "braceleft" "bar" "braceright" "asciitilde"
    "exclamdown" "cent" "sterling" "fraction" "yen" "florin" "section"
    "currency" "quotesingle" "quotedblleft" "guillemotleft" "guilsinglleft"
    "guilsinglright" "fi" "fl" "endash" "dagger" "daggerdbl" "periodcentered"
    "paragraph" "bullet" "quotesinglbase" "quotedblbase" "quotedblright"
    "guillemotright" "ellipsis" "perthousand" "questiondown" "grave" "acute"
    "circumflex" "tilde" "macron" "breve" "dotaccent" "dieresis" "ring"
    "cedilla" "hungarumlaut" "ogonek" "caron" "emdash" "AE" "ordfeminine"
    "Lslash" "Oslash" "OE" "ordmasculine" "ae" "dotlessi" "lslash" "oslash"
    "oe" "germandbls" "onesuperior" "logicalnot" "mu" "trademark" "Eth"
    "onehalf" "plusminus" "Thorn" "onequarter" "divide" "brokenbar" "degree"
    "thorn" "threequarters" "twosuperior" "registered" "minus" "eth"
    "multiply" "threesuperior" "copyright" "Aacute" "Acircumflex" "Adieresis"
    "Agrave" "Aring" "Atilde" "Ccedilla" "Eacute" "Ecircumflex" "Edieresis"
    "Egrave" "Iacute" "Icircumflex" "Idieresis" "Igrave" "Ntilde" "Oacute"
    "Ocircumflex" "Odieresis" "Ograve" "Otilde" "Scaron" "Uacute"
    "Ucircumflex" "Udieresis" "Ugrave" "Yacute" "Ydieresis" "Zcaron" "aacute"
    "acircumflex" "adieresis" "agrave" "aring" "atilde" "ccedilla" "eacute"
    "ecircumflex" "edieresis" "egrave" "iacute" "icircumflex" "idieresis"
    "igrave" "ntilde" "oacute" "ocircumflex" "odieresis" "ograve" "otilde"
    "scaron" "uacute" "ucircumflex" "udieresis" "ugrave" "yacute" "ydieresis"
    "zcaron" "exclamsmall" "Hungarumlautsmall" "dollaroldstyle"
    "dollarsuperior" "ampersandsmall" "Acutesmall" "parenleftsuperior"
    "parenrightsuperior" "twodotenleader" "onedotenleader" "zerooldstyle"
    "oneoldstyle" "twooldstyle" "threeoldstyle" "fouroldstyle" "fiveoldstyle"
    "sixoldstyle" "sevenoldstyle" "eightoldstyle" "nineoldstyle"
    "commasuperior" "threequartersemdash" "periodsuperior" "questionsmall"
    "asuperior" "bsuperior" "centsuperior" "dsuperior" "esuperior"
    "isuperior" "lsuperior" "msuperior" "nsuperior" "osuperior" "rsuperior"
    "ssuperior" "tsuperior" "ff" "ffi" "ffl" "parenleftinferior"
    "parenrightinferior" "Circumflexsmall" "hyphensuperior" "Gravesmall"
    "Asmall" "Bsmall" "Csmall" "Dsmall" "Esmall" "Fsmall" "Gsmall" "Hsmall"
    "Ismall" "Jsmall" "Ksmall" "Lsmall" "Msmall" "Nsmall" "Osmall" "Psmall"
    "Qsmall" "Rsmall" "Ssmall" "Tsmall" "Usmall" "Vsmall" "Wsmall" "Xsmall"
    "Ysmall" "Zsmall" "colonmonetary" "onefitted" "rupiah" "Tildesmall"
    "exclamdownsmall" "centoldstyle" "Lslashsmall" "Scaronsmall"
    "Zcaronsmall" "Dieresissmall" "Brevesmall" "Caronsmall" "Dotaccentsmall"
    "Macronsmall" "figuredash" "hypheninferior" "Ogoneksmall" "Ringsmall"
    "Cedillasmall" "questiondownsmall" "oneeighth" "threeeighths"
    "fiveeighths" "seveneighths" "onethird" "twothirds" "zerosuperior"
    "foursuperior" "fivesuperior" "sixsuperior" "sevensuperior"
    "eightsuperior" "ninesuperior" "zeroinferior" "oneinferior" "twoinferior"
    "threeinferior" "fourinferior" "fiveinferior" "sixinferior"
    "seveninferior" "eightinferior" "nineinferior" "centinferior"
    "dollarinferior" "periodinferior" "commainferior" "Agravesmall"
    "Aacutesmall" "Acircumflexsmall" "Atildesmall" "Adieresissmall"
    "Aringsmall" "AEsmall" "Ccedillasmall" "Egravesmall" "Eacutesmall"
    "Ecircumflexsmall" "Edieresissmall" "Igravesmall" "Iacutesmall"
    "Icircumflexsmall" "Idieresissmall" "Ethsmall" "Ntildesmall"
    "Ogravesmall" "Oacutesmall" "Ocircumflexsmall" "Otildesmall"
    "Odieresissmall" "OEsmall" "Oslashsmall" "Ugravesmall" "Uacutesmall"
    "Ucircumflexsmall" "Udieresissmall" "Yacutesmall" "Thornsmall"
    "Ydieresissmall" "001.000" "001.001" "001.002" "001.003" "Black" "Bold"
    "Book" "Light" "Medium" "Regular" "Roman" "Semibold")
  "The 391 strings that the SIDs from 0 on stand for in every CFF font.")

(defparameter *standard-encoding*
  #(nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil "space" "exclam"
    "quotedbl" "numbersign" "dollar" "percent" "ampersand" "quoteright"
    "parenleft" "parenright" "asterisk" "plus" "comma" "hyphen" "period"
    "slash" "zero" "one" "two" "three" "four" "five" "six" "seven" "eight"
    "nine" "colon" "semicolon" "less" "equal" "greater" "question" "at" "A"
    "B" "C" "D" "E" "F" "G" "H" "I" "J" "K" "L" "M" "N" "O" "P" "Q" "R" "S"
    "T" "U" "V" "W" "X" "Y" "Z" "bracketleft" "backslash" "bracketright"
    "asciicircum" "underscore" "quoteleft" "a" "b" "c" "d" "e" "f" "g" "h"
    "i" "j" "k" "l" "m" "n" "o" "p" "q" "r" "s" "t" "u" "v" "w" "x" "y" "z"
    "braceleft" "bar" "braceright" "asciitilde" nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil "exclamdown" "cent" "sterling"
    "fraction" "yen" "florin" "section" "currency" "quotesingle"
    "quotedblleft" "guillemotleft" "guilsinglleft" "guilsinglright" "fi" "fl"
    nil "endash" "dagger" "daggerdbl" "periodcentered" nil "paragraph"
    "bullet" "quotesinglbase" "quotedblbase" "quotedblright" "guillemotright"
    "ellipsis" "perthousand" nil "questiondown" nil "grave" "acute"
    "circumflex" "tilde" "macron" "breve" "dotaccent" "dieresis" nil "ring"
    "cedilla" nil "hungarumlaut" "ogonek" "caron" "emdash" nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil "AE" nil "ordfeminine"
    nil nil nil nil "Lslash" "Oslash" "OE" "ordmasculine" nil nil nil nil nil
    "ae" nil nil nil "dotlessi" nil nil "lslash" "oslash" "oe" "germandbls"
    nil nil nil nil)
  "The names of the glyphs of the standard encoding, by code, with NIL for
the codes that have none.")

(defstruct (private (:copier nil))
  "What a Private DICT gives: the local SUBRS, and the two widths."
  (subrs #() :type simple-vector)
  (default-width 0d0)
  (nominal-width 0d0))

(defstruct (cff (:copier nil))
  "An open CFF font: its DATA, the STRINGS and global subroutines (GSUBRS),
the CHARSTRINGS, the CHARSET as a vector of SIDs or CIDs by glyph, the
PRIVATES by font dictionary and the FD-SELECT that picks one for a glyph,
the TOP dictionary, the units per em, and a cache of what the glyphs draw."
  (data nil :type octets)
  (top nil)
  (strings #() :type simple-vector)
  (gsubrs #() :type simple-vector)
  (charstrings #() :type simple-vector)
  (charset #() :type simple-vector)
  (cid-p nil)
  (privates #() :type simple-vector)
  (fd-select nil)
  (encoding nil)
  (name nil)
  (units-per-em 1000)
  (names nil)
  (cache (make-hash-table)))

;;; Structures

(defun read-index (data at)
  "Read the INDEX at AT in DATA. Return a vector of (START . END) for its
objects, and the place after it."
  (let ((count (read-u16 data at)))
    (if (zerop count)
        (values (vector) (+ at 2))
        (let* ((size (read-u8 data (+ at 2)))
               (offsets (+ at 3))
               (base (+ offsets (* size (1+ count)) -1)))
          (flet ((offset (i)
                   (let ((v 0))
                     (dotimes (k size v)
                       (setf v (logior (ash v 8)
                                       (read-u8 data
                                                (+ offsets (* i size)
                                                   k))))))))
            (let ((objects (make-array count)))
              (dotimes (i count)
                (setf (aref objects i)
                      (cons (+ base (offset i)) (+ base (offset (1+ i))))))
              (values objects (+ base (offset count)))))))))

(defun real-number (data at end)
  "Read the real number that starts after the byte 30 at AT. Return it and
the place after it."
  (let ((text (make-string-output-stream)) (done nil))
    (loop :while (and (not done) (< at end))
          :do (let ((byte (read-u8 data at)))
                (incf at)
                (dolist (nibble (list (ash byte -4) (logand byte 15)))
                  (unless done
                    (cond ((<= nibble 9) (write-char (digit-char nibble)
                                                     text))
                          ((= nibble 10) (write-char #\. text))
                          ((= nibble 11) (write-string "d" text))
                          ((= nibble 12) (write-string "d-" text))
                          ((= nibble 14) (write-char #\- text))
                          ((= nibble 15) (setf done t)))))))
    (values (let ((string (get-output-stream-string text)))
              (or (ignore-errors
                   (let ((*read-default-float-format* 'double-float))
                     (let ((v (read-from-string
                               (if (find #\. string)
                                   string
                                   (concatenate 'string string ".")))))
                       (and (realp v) (float v 1d0)))))
                  0d0))
            at)))

(defun parse-dict (data start end)
  "Read the DICT in DATA from START to END as a hash table of the operator
to the list of its operands. The operators 12 n are 1200 + n."
  (let ((table (make-hash-table)) (operands '()) (at start))
    (loop :while (< at end)
          :do (let ((b (read-u8 data at)))
                (incf at)
                (cond ((<= b 21)
                       (let ((op (if (= b 12)
                                     (prog1 (+ 1200 (read-u8 data at))
                                       (incf at))
                                     b)))
                         (setf (gethash op table) (reverse operands)
                               operands '())))
                      ((= b 28) (push (read-s16 data at) operands)
                       (incf at 2))
                      ((= b 29) (push (read-s32 data at) operands)
                       (incf at 4))
                      ((= b 30)
                       (multiple-value-bind (v next) (real-number data at end)
                         (push v operands)
                         (setf at next)))
                      ((<= 32 b 246) (push (- b 139) operands))
                      ((<= 247 b 250)
                       (push (+ (* (- b 247) 256) (read-u8 data at) 108)
                             operands)
                       (incf at))
                      ((<= 251 b 254)
                       (push (- (+ (* (- b 251) 256) (read-u8 data at)
                                   108))
                             operands)
                       (incf at))
                      (t nil))))
    table))

(defun dict-ref (dict op &optional default)
  "Return the operands of OP in DICT, or DEFAULT."
  (multiple-value-bind (value found) (gethash op dict)
    (if found value default)))

(defun dict-1 (dict op default)
  "Return the one operand of OP in DICT, or DEFAULT."
  (let ((v (dict-ref dict op)))
    (if v (first v) default)))

(defun object-dict (data index i)
  "Return the DICT that is object I of INDEX."
  (let ((range (aref index i)))
    (parse-dict data (car range) (cdr range))))

(defun read-private (data dict)
  "Return the PRIVATE that the Private entry of DICT points to, or one
with no subroutines when it has none."
  (let ((entry (dict-ref dict 18)))
    (if (and entry (= (length entry) 2))
        (let* ((size (round (first entry)))
               (start (round (second entry)))
               (private (parse-dict data start (+ start size)))
               (subrs (dict-1 private 19 nil)))
          (make-private
           :default-width (float (dict-1 private 20 0) 1d0)
           :nominal-width (float (dict-1 private 21 0) 1d0)
           :subrs (if subrs
                      (read-index data (+ start (round subrs)))
                      (vector))))
        (make-private))))

(defun read-charset (data at count cid-p)
  "Return the vector of the SIDs, or CIDs, of the CHARSET at AT, for COUNT
glyphs. The three charsets that are predefined are those of ISOAdobe, and
the Expert ones are taken as the same."
  (declare (ignore cid-p))
  (let ((charset (make-array count :initial-element 0)))
    (if (<= at 2)
        (dotimes (i count) (setf (aref charset i) i))
        (let ((format (read-u8 data at)) (pos (1+ at)) (gid 1))
          (case format
            (0 (loop :while (< gid count)
                     :do (setf (aref charset gid) (read-u16 data pos))
                         (incf pos 2) (incf gid)))
            ((1 2)
             (loop :while (< gid count)
                   :do (let ((first (read-u16 data pos))
                             (left (if (= format 1)
                                       (read-u8 data (+ pos 2))
                                       (read-u16 data (+ pos 2)))))
                         (incf pos (if (= format 1) 3 4))
                         (loop :for k :from 0 :to left
                               :while (< gid count)
                               :do (setf (aref charset gid) (+ first k))
                                   (incf gid)))))
            (t (error 'font-error :message "bad charset")))))
    charset))

(defun read-fd-select (data at count)
  "Return a function of a glyph that gives its font dictionary, for the
FDSelect at AT."
  (let ((format (read-u8 data at)))
    (case format
      (0 (lambda (gid) (read-u8 data (+ at 1 gid))))
      (3 (let* ((n (read-u16 data (+ at 1)))
                (ranges (loop :for i :below n
                              :collect (cons (read-u16 data
                                                       (+ at 3 (* 3 i)))
                                             (read-u8 data
                                                      (+ at 5 (* 3 i))))))
                (sentinel count))
           (declare (ignore sentinel))
           (lambda (gid)
             (let ((fd 0))
               (dolist (r ranges fd)
                 (if (<= (car r) gid) (setf fd (cdr r)) (return fd)))))))
      (t (lambda (gid) (declare (ignore gid)) 0)))))

(defun open-cff (source)
  "Open the CFF font in SOURCE, its bytes, as the FontFile3 of a PDF or the
CFF table of an OpenType file has them. Signal FONT-ERROR when it is not
one."
  (let ((data source))
    (unless (typep data 'octets) (error 'font-error :message "not bytes"))
    (when (< (length data) 4) (error 'font-error :message "too short"))
    (unless (= 1 (read-u8 data 0))
      (error 'font-error :message "not a CFF font"))
    (let ((font (make-cff :data data)))
      (multiple-value-bind (names next) (read-index data (read-u8 data 2))
        (setf (cff-name font)
              (and (plusp (length names))
                   (map 'string #'code-char
                        (subseq data (car (aref names 0))
                                (cdr (aref names 0))))))
        (multiple-value-bind (tops next) (read-index data next)
          (multiple-value-bind (strings next) (read-index data next)
            (setf (cff-strings font) strings)
            (setf (cff-gsubrs font) (read-index data next))
            (let* ((top (object-dict data tops 0))
                   (matrix (dict-ref top 1207)))
              (setf (cff-top font) top)
              (when (and matrix (= (length matrix) 6)
                         (plusp (first matrix)))
                (setf (cff-units-per-em font)
                      (max 16 (round (/ 1d0 (first matrix))))))
              (let ((cs (dict-1 top 17 nil)))
                (unless cs (error 'font-error :message "no CharStrings"))
                (setf (cff-charstrings font)
                      (read-index data (round cs))))
              (let ((count (length (cff-charstrings font))))
                (setf (cff-cid-p font) (and (dict-ref top 1230) t))
                (setf (cff-charset font)
                      (read-charset data (round (dict-1 top 15 0)) count
                                    (cff-cid-p font)))
                (if (cff-cid-p font)
                    (let ((fds (read-index
                                data (round (dict-1 top 1236 0)))))
                      (setf (cff-privates font)
                            (map 'vector
                                 (lambda (r)
                                   (read-private
                                    data (parse-dict data (car r)
                                                     (cdr r))))
                                 fds))
                      (when (dict-ref top 1237)
                        (setf (cff-fd-select font)
                              (read-fd-select
                               data (round (dict-1 top 1237 0)) count))))
                    (setf (cff-privates font)
                          (vector (read-private data top)))))))))
      font)))

;;; Names and codes

(defun sid-string (font sid)
  "Return the string that SID stands for in FONT."
  (cond ((< sid 391) (aref *standard-strings* sid))
        ((< (- sid 391) (length (cff-strings font)))
         (let ((r (aref (cff-strings font) (- sid 391))))
           (map 'string #'code-char
                (subseq (cff-data font) (car r) (cdr r)))))
        (t nil)))

(defun cff-glyph-count (font)
  "Return the number of glyphs of FONT."
  (length (cff-charstrings font)))

(defun cff-glyph-name (font gid)
  "Return the name of glyph GID of FONT, or NIL when it is CID keyed or
has none."
  (and (not (cff-cid-p font))
       (< -1 gid (length (cff-charset font)))
       (sid-string font (aref (cff-charset font) gid))))

(defun cff-name-glyph (font name)
  "Return the glyph of FONT that has NAME, or NIL."
  (unless (cff-names font)
    (let ((table (make-hash-table :test 'equal)))
      (unless (cff-cid-p font)
        (loop :for gid :from (1- (length (cff-charset font))) :downto 0
              :do (let ((n (cff-glyph-name font gid)))
                    (when n (setf (gethash n table) gid)))))
      (setf (cff-names font) table)))
  (values (gethash name (cff-names font))))

(defun cff-cid-glyph (font cid)
  "Return the glyph of the CID keyed FONT for CID, or 0. In a font that is
not CID keyed the CID is the glyph."
  (if (cff-cid-p font)
      (or (position cid (cff-charset font)) 0)
      (if (< -1 cid (cff-glyph-count font)) cid 0)))

(defun cff-encoding-glyph (font code)
  "Return the glyph that the encoding that is in FONT gives CODE, or 0."
  (unless (cff-encoding font)
    (setf (cff-encoding font) (read-encoding font)))
  (if (< -1 code 256) (aref (cff-encoding font) code) 0))

(defun read-encoding (font)
  "Return the vector of the glyphs of FONT by code, from its encoding."
  (let* ((data (cff-data font))
         (offset (round (dict-1 (cff-top font) 16 0)))
         (table (make-array 256 :initial-element 0)))
    (unless (cff-cid-p font)
      (if (<= offset 1)
          (dotimes (code 256)
            (let ((name (aref *standard-encoding* code)))
              (when name
                (setf (aref table code) (or (cff-name-glyph font name) 0)))))
          (let* ((format (read-u8 data offset)) (at (1+ offset)) (gid 1))
            (case (logand format 127)
              (0 (dotimes (i (read-u8 data at))
                   (setf (aref table (read-u8 data (+ at 1 i))) (1+ i)))
               (incf at (1+ (read-u8 data at))))
              (1 (let ((n (read-u8 data at)))
                   (incf at)
                   (dotimes (i n)
                     (let ((first (read-u8 data at))
                           (left (read-u8 data (1+ at))))
                       (incf at 2)
                       (loop :for k :from 0 :to left
                             :do (when (< (+ first k) 256)
                                   (setf (aref table (+ first k)) gid))
                                 (incf gid)))))))
            (when (logtest format 128)
              (dotimes (i (read-u8 data at))
                (let* ((code (read-u8 data (+ at 1 (* 3 i))))
                       (sid (read-u16 data (+ at 2 (* 3 i))))
                       (gid (position sid (cff-charset font))))
                  (when gid (setf (aref table code) gid))))))))
    table))

;;; Type 2 charstrings

(defun subr-bias (count)
  "Return the number to add to a subroutine number, for COUNT of them."
  (cond ((< count 1240) 107) ((< count 33900) 1131) (t 32768)))

(defun private-of (font gid)
  "Return the PRIVATE that holds for glyph GID of FONT."
  (let ((fd (if (cff-fd-select font)
                (funcall (cff-fd-select font) gid)
                0)))
    (aref (cff-privates font) (min fd (1- (length (cff-privates font)))))))

(defun run-charstring (font gid path dx dy depth)
  "Run the charstring of glyph GID of FONT, drawing on PATH from the point
DX DY. Return the width. DEPTH is how many glyphs are inside each other."
  (let* ((data (cff-data font))
         (private (private-of font gid))
         (range (aref (cff-charstrings font) gid))
         (gsubrs (cff-gsubrs font))
         (lsubrs (private-subrs private))
         (stack (make-array 96 :initial-element 0d0))
         (transient (make-array 32 :initial-element 0d0))
         (sp 0) (x (float dx 1d0)) (y (float dy 1d0)) (stems 0)
         (open nil) (width nil) (first-op t) (steps 0))
    (declare (type fixnum sp stems steps) (type double-float x y))
    (labels ((push-value (v)
               (when (< sp 96)
                 (setf (aref stack sp) (float v 1d0))
                 (incf sp)))
             (arg (i) (aref stack i))
             (clear () (setf sp 0))
             (take-width (extra-p)
               ;; the width is the first argument when there is an extra
               (when first-op
                 (setf first-op nil)
                 (when extra-p
                   (setf width (+ (private-nominal-width private)
                                  (aref stack 0)))
                   (replace stack stack :start1 0 :start2 1 :end2 sp)
                   (decf sp))))
             (stem-op ()
               (take-width (oddp sp))
               (incf stems (floor sp 2))
               (clear))
             (move (ddx ddy)
               (when open (path-close path))
               (incf x ddx) (incf y ddy)
               (path-move-to path x y)
               (setf open t))
             (line (ddx ddy)
               (incf x ddx) (incf y ddy)
               (path-line-to path x y))
             (curve (a b c d e f)
               (let* ((x1 (+ x a)) (y1 (+ y b))
                      (x2 (+ x1 c)) (y2 (+ y1 d))
                      (x3 (+ x2 e)) (y3 (+ y2 f)))
                 (path-curve-to path x1 y1 x2 y2 x3 y3)
                 (setf x x3 y y3)))
             (finish ()
               (when open (path-close path) (setf open nil)))
             (seac ()
               (let ((adx (arg 0)) (ady (arg 1))
                     (bchar (round (arg 2))) (achar (round (arg 3))))
                 (finish)
                 (when (< depth 2)
                   (dolist (spec (list (list bchar 0d0 0d0)
                                       (list achar adx ady)))
                     (let* ((name (and (< -1 (first spec) 256)
                                       (aref *standard-encoding*
                                             (first spec))))
                            (g (and name (cff-name-glyph font name))))
                       (when g
                         (run-charstring font g path (second spec)
                                         (third spec) (1+ depth))))))))
             (run (start end level)
               (let ((at start))
                 (loop :while (< at end)
                       :do (let ((b (read-u8 data at)))
                             (incf at)
                             (when (> (incf steps) 200000)
                               (throw 'done nil))
                             (cond
                               ((= b 28) (push-value (read-s16 data at))
                                (incf at 2))
                               ((>= b 32)
                                (cond ((<= b 246) (push-value (- b 139)))
                                      ((<= b 250)
                                       (push-value
                                        (+ (* (- b 247) 256)
                                           (read-u8 data at) 108))
                                       (incf at))
                                      ((<= b 254)
                                       (push-value
                                        (- (+ (* (- b 251) 256)
                                              (read-u8 data at) 108)))
                                       (incf at))
                                      (t (push-value
                                          (/ (read-s32 data at) 65536d0))
                                         (incf at 4))))
                               (t
                                (case b
                                  ((1 3 18 23) (stem-op))
                                  ((19 20)
                                   (stem-op)
                                   (incf at (ceiling stems 8)))
                                  (21 (take-width (> sp 2))
                                   (move (arg 0) (arg 1)) (clear))
                                  (22 (take-width (> sp 1))
                                   (move (arg 0) 0d0) (clear))
                                  (4 (take-width (> sp 1))
                                   (move 0d0 (arg 0)) (clear))
                                  (5 (loop :for i :from 0 :below (1- sp)
                                           :by 2
                                           :do (line (arg i) (arg (1+ i))))
                                   (clear))
                                  ((6 7)
                                   (let ((h (= b 6)))
                                     (dotimes (i sp)
                                       (if h
                                           (line (arg i) 0d0)
                                           (line 0d0 (arg i)))
                                       (setf h (not h))))
                                   (clear))
                                  (8 (loop :for i :from 0 :below (- sp 5)
                                           :by 6
                                           :do (curve (arg i) (arg (+ i 1))
                                                      (arg (+ i 2))
                                                      (arg (+ i 3))
                                                      (arg (+ i 4))
                                                      (arg (+ i 5))))
                                   (clear))
                                  (24 (let ((i 0))
                                        (loop :while (>= (- sp i) 8)
                                              :do (curve (arg i)
                                                         (arg (+ i 1))
                                                         (arg (+ i 2))
                                                         (arg (+ i 3))
                                                         (arg (+ i 4))
                                                         (arg (+ i 5)))
                                                  (incf i 6))
                                        (when (>= (- sp i) 2)
                                          (line (arg i) (arg (1+ i)))))
                                   (clear))
                                  (25 (let ((i 0))
                                        (loop :while (>= (- sp i) 8)
                                              :do (line (arg i)
                                                        (arg (1+ i)))
                                                  (incf i 2))
                                        (when (>= (- sp i) 6)
                                          (curve (arg i) (arg (+ i 1))
                                                 (arg (+ i 2))
                                                 (arg (+ i 3))
                                                 (arg (+ i 4))
                                                 (arg (+ i 5)))))
                                   (clear))
                                  (27 (let ((i 0) (dy1 0d0))
                                        (when (oddp sp)
                                          (setf dy1 (arg 0) i 1))
                                        (loop :while (>= (- sp i) 4)
                                              :do (curve (arg i) dy1
                                                         (arg (+ i 1))
                                                         (arg (+ i 2))
                                                         (arg (+ i 3)) 0d0)
                                                  (setf dy1 0d0)
                                                  (incf i 4)))
                                   (clear))
                                  (26 (let ((i 0) (dx1 0d0))
                                        (when (oddp sp)
                                          (setf dx1 (arg 0) i 1))
                                        (loop :while (>= (- sp i) 4)
                                              :do (curve dx1 (arg i)
                                                         (arg (+ i 1))
                                                         (arg (+ i 2))
                                                         0d0 (arg (+ i 3)))
                                                  (setf dx1 0d0)
                                                  (incf i 4)))
                                   (clear))
                                  ((30 31)
                                   (let ((h (= b 31)) (i 0))
                                     (loop :while (>= (- sp i) 4)
                                           :do (let ((last (= (- sp i) 5))
                                                     (p (arg i))
                                                     (q (arg (+ i 1)))
                                                     (r (arg (+ i 2)))
                                                     (s (arg (+ i 3))))
                                                 (let ((extra
                                                         (if last
                                                             (arg (+ i 4))
                                                             0d0)))
                                                   (if h
                                                       (curve p 0d0 q r
                                                              extra s)
                                                       (curve 0d0 p q r
                                                              s extra)))
                                                 (setf h (not h))
                                                 (incf i 4)
                                                 (when last (incf i)))))
                                   (clear))
                                  (10 (when (and (plusp sp) (< level 12))
                                        (decf sp)
                                        (let* ((i (+ (round (arg sp))
                                                     (subr-bias
                                                      (length lsubrs)))))
                                          (when (< -1 i (length lsubrs))
                                            (run (car (aref lsubrs i))
                                                 (cdr (aref lsubrs i))
                                                 (1+ level))))))
                                  (29 (when (and (plusp sp) (< level 12))
                                        (decf sp)
                                        (let* ((i (+ (round (arg sp))
                                                     (subr-bias
                                                      (length gsubrs)))))
                                          (when (< -1 i (length gsubrs))
                                            (run (car (aref gsubrs i))
                                                 (cdr (aref gsubrs i))
                                                 (1+ level))))))
                                  (11 (return))
                                  (14 (take-width (or (= sp 1) (= sp 5)))
                                   (when (>= sp 4) (seac))
                                   (finish)
                                   (throw 'done nil))
                                  (12
                                   (let ((e (read-u8 data at)))
                                     (incf at)
                                     (escape e)))
                                  (t (clear)))))))))
             (escape (e)
               (case e
                 (35 (when (>= sp 12)
                       (curve (arg 0) (arg 1) (arg 2) (arg 3) (arg 4)
                              (arg 5))
                       (curve (arg 6) (arg 7) (arg 8) (arg 9) (arg 10)
                              (arg 11)))
                  (clear))
                 (34 (when (>= sp 7)
                       (curve (arg 0) 0d0 (arg 1) (arg 2) (arg 3) 0d0)
                       (curve (arg 4) 0d0 (arg 5) (- (arg 2)) (arg 6)
                              0d0))
                  (clear))
                 (36 (when (>= sp 9)
                       (curve (arg 0) (arg 1) (arg 2) (arg 3) (arg 4) 0d0)
                       (curve (arg 5) 0d0 (arg 6) (arg 7) (arg 8)
                              (- (+ (arg 1) (arg 3) (arg 7)))))
                  (clear))
                 (37 (when (>= sp 11)
                       (let ((sx (+ (arg 0) (arg 2) (arg 4) (arg 6)
                                    (arg 8)))
                             (sy (+ (arg 1) (arg 3) (arg 5) (arg 7)
                                    (arg 9))))
                         (curve (arg 0) (arg 1) (arg 2) (arg 3) (arg 4)
                                (arg 5))
                         (if (> (abs sx) (abs sy))
                             (curve (arg 6) (arg 7) (arg 8) (arg 9)
                                    (arg 10) (- sy))
                             (curve (arg 6) (arg 7) (arg 8) (arg 9)
                                    (- sx) (arg 10)))))
                  (clear))
                 (9 (when (>= sp 1)
                      (setf (aref stack (1- sp)) (abs (arg (1- sp))))))
                 (10 (when (>= sp 2)
                       (decf sp)
                       (incf (aref stack (1- sp)) (arg sp))))
                 (11 (when (>= sp 2)
                       (decf sp)
                       (decf (aref stack (1- sp)) (arg sp))))
                 (12 (when (>= sp 2)
                       (decf sp)
                       (setf (aref stack (1- sp))
                             (if (zerop (arg sp))
                                 0d0
                                 (/ (arg (1- sp)) (arg sp))))))
                 (14 (when (>= sp 1)
                       (setf (aref stack (1- sp)) (- (arg (1- sp))))))
                 (18 (when (>= sp 1) (decf sp)))
                 (24 (when (>= sp 2)
                       (decf sp)
                       (setf (aref stack (1- sp))
                             (* (arg (1- sp)) (arg sp)))))
                 (26 (when (>= sp 1)
                       (setf (aref stack (1- sp))
                             (sqrt (max 0d0 (arg (1- sp)))))))
                 (27 (when (>= sp 1) (push-value (arg (1- sp)))))
                 (28 (when (>= sp 2)
                       (rotatef (aref stack (- sp 1))
                                (aref stack (- sp 2)))))
                 (20 (when (>= sp 2)
                       (decf sp 2)
                       (let ((i (round (arg (1+ sp)))))
                         (when (< -1 i 32)
                           (setf (aref transient i) (arg sp))))))
                 (21 (when (>= sp 1)
                       (let ((i (round (arg (1- sp)))))
                         (setf (aref stack (1- sp))
                               (if (< -1 i 32) (aref transient i) 0d0)))))
                 (3 (when (>= sp 2)
                      (decf sp)
                      (setf (aref stack (1- sp))
                            (if (and (/= 0 (arg (1- sp))) (/= 0 (arg sp)))
                                1d0 0d0))))
                 (4 (when (>= sp 2)
                      (decf sp)
                      (setf (aref stack (1- sp))
                            (if (or (/= 0 (arg (1- sp))) (/= 0 (arg sp)))
                                1d0 0d0))))
                 (5 (when (>= sp 1)
                      (setf (aref stack (1- sp))
                            (if (zerop (arg (1- sp))) 1d0 0d0))))
                 (15 (when (>= sp 2)
                       (decf sp)
                       (setf (aref stack (1- sp))
                             (if (= (arg (1- sp)) (arg sp)) 1d0 0d0))))
                 (22 (when (>= sp 4)
                       (decf sp 3)
                       (setf (aref stack (1- sp))
                             (if (<= (arg (+ sp 1)) (arg (+ sp 2)))
                                 (arg (1- sp))
                                 (arg sp)))))
                 (23 (push-value 0.5d0))
                 (29 (when (>= sp 1)
                       (let* ((i (max 0 (round (arg (1- sp)))))
                              (j (- sp 2 i)))
                         (when (>= j 0)
                           (setf (aref stack (1- sp)) (arg j))))))
                 (30 (when (>= sp 2)
                       (let* ((j (round (arg (1- sp))))
                              (n (round (arg (- sp 2)))))
                         (decf sp 2)
                         (when (and (plusp n) (<= n sp))
                           (let* ((base (- sp n))
                                  (copy (subseq stack base sp)))
                             (dotimes (k n)
                               (setf (aref stack (+ base (mod (+ k j) n)))
                                     (aref copy k))))))))
                 (t (clear)))))
      (catch 'done
        (run (car range) (cdr range) 0))
      (finish)
      (or width (private-default-width private)))))

(defun glyph-entry (font gid)
  "Return what glyph GID of FONT draws, as (PATH . WIDTH), made once."
  (multiple-value-bind (entry found) (gethash gid (cff-cache font))
    (if found
        entry
        (setf (gethash gid (cff-cache font))
              (let ((path (make-path)) (width 0d0))
                (when (< -1 gid (cff-glyph-count font))
                  (handler-case
                      (setf width (run-charstring font gid path 0 0 0))
                    (font-error ()
                      (setf path (make-path)))))
                (cons path width))))))

(defun cff-glyph-path (font gid)
  "Return the outline of glyph GID of FONT as a path in font units, y up.
It is kept and must not be changed. A glyph that is wrong gives what was
drawn before the fault."
  (car (glyph-entry font gid)))

(defun cff-advance (font gid)
  "Return the advance of glyph GID of FONT, in font units."
  (cdr (glyph-entry font gid)))

(defun cff-font-name (font)
  "Return the name of FONT, or NIL."
  (cff-name font))
