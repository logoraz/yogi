(defpackage :yogi/library/truetype
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:import-from :yogi/library/path
                #:make-path
                #:path-close
                #:path-line-to
                #:path-move-to
                #:path-quad-to)
  (:export #:font-error
           #:sfnt
           #:open-sfnt
           #:sfnt-p
           #:sfnt-cff-p
           #:sfnt-has-table
           #:sfnt-table-range
           #:sfnt-data
           #:sfnt-units-per-em
           #:sfnt-ascent
           #:sfnt-descent
           #:sfnt-glyph-count
           #:sfnt-glyph-path
           #:sfnt-advance
           #:sfnt-cmaps
           #:sfnt-cmap-lookup
           #:sfnt-unicode-glyph
           #:sfnt-glyph-name
           #:sfnt-name-glyph
           #:sfnt-family-name
           #:read-u8 #:read-u16 #:read-s16 #:read-u32 #:read-s32)
  (:documentation "The files of fonts that are TrueType, and the container
that OpenType shares with them, called sfnt: the table of tables, the
character maps, the widths, the names of glyphs, and the outlines of
TrueType, simple and composite, as paths in the units of the font, with
the y axis up. A file whose outlines are CFF is opened too, so that its
tables can be read, and its outlines are the work of another file. A file
that is cut short or wrong in a table signals FONT-ERROR, and where a
glyph alone is wrong its path is empty. Nothing here needs yogi or a
window."))

(in-package :yogi/library/truetype)

;;; Code:

(define-condition font-error (error)
  ((message :initarg :message :reader font-error-message))
  (:report (lambda (condition stream)
             (format stream "Font: ~A" (font-error-message condition))))
  (:documentation "A font file that cannot be read."))

(defun font-fail (control &rest arguments)
  "Signal a FONT-ERROR with the message that CONTROL makes of ARGUMENTS."
  (error 'font-error :message (apply #'format nil control arguments)))

(declaim (inline read-u8 read-u16 read-s16 read-u32 read-s32))

(defun read-u8 (data at)
  "Return the byte at AT in DATA."
  (declare (type octets data) (type fixnum at))
  (if (and (>= at 0) (< at (length data)))
      (aref data at)
      (font-fail "read past the end, at ~D" at)))

(defun read-u16 (data at)
  "Return the unsigned 16 bit number at AT in DATA, the high byte first."
  (declare (type octets data) (type fixnum at))
  (logior (ash (read-u8 data at) 8) (read-u8 data (1+ at))))

(defun read-s16 (data at)
  "Return the signed 16 bit number at AT in DATA."
  (let ((u (read-u16 data at)))
    (if (>= u #x8000) (- u #x10000) u)))

(defun read-u32 (data at)
  "Return the unsigned 32 bit number at AT in DATA."
  (logior (ash (read-u16 data at) 16) (read-u16 data (+ at 2))))

(defun read-s32 (data at)
  "Return the signed 32 bit number at AT in DATA."
  (let ((u (read-u32 data at)))
    (if (>= u #x80000000) (- u #x100000000) u)))

(defstruct (sfnt (:copier nil))
  "An open font: its DATA, its TABLES as a hash from tag to (start . size),
the units per em, the ascent and descent, and what is read once, the
glyph count, the format of LOCA, the number of long metrics, the CMAPS,
the names of glyphs and a cache of paths."
  (data nil :type octets)
  (tables (make-hash-table :test 'equal))
  (cff-p nil)
  (units-per-em 1000)
  (ascent 800)
  (descent -200)
  (glyph-count 0)
  (loca-long nil)
  (metric-count 0)
  (cmaps '())
  (names :unread)
  (cache (make-hash-table)))

(defun tag-string (data at)
  "Return the four letters at AT in DATA."
  (let ((s (make-string 4)))
    (dotimes (i 4 s)
      (setf (char s i) (code-char (read-u8 data (+ at i)))))))

(defun sfnt-table-range (font tag)
  "Return the start and the size of the table TAG of FONT, or NIL."
  (let ((entry (gethash tag (sfnt-tables font))))
    (and entry (values (car entry) (cdr entry)))))

(defun sfnt-has-table (font tag)
  "True when FONT has the table TAG."
  (and (gethash tag (sfnt-tables font)) t))

(defun table-start (font tag)
  "Return where the table TAG of FONT starts, or signal an error."
  (or (sfnt-table-range font tag)
      (font-fail "no ~A table" tag)))

(defun read-directory (font base)
  "Fill the tables of FONT from the directory that starts at BASE."
  (let* ((data (sfnt-data font))
         (count (read-u16 data (+ base 4))))
    (dotimes (i count)
      (let* ((at (+ base 12 (* i 16)))
             (tag (tag-string data at))
             (start (read-u32 data (+ at 8)))
             (size (read-u32 data (+ at 12))))
        (when (<= start (length data))
          (setf (gethash tag (sfnt-tables font))
                (cons start (min size (- (length data) start)))))))))

(defun open-sfnt (source)
  "Open the font in SOURCE, the bytes of a file of TrueType, OpenType or a
collection, in which case the first font is the one. Return an SFNT, or
signal FONT-ERROR."
  (let ((data (if (typep source 'octets)
                  source
                  (with-open-file (in source :element-type
                                      '(unsigned-byte 8))
                    (let ((bytes (make-octets (file-length in))))
                      (read-sequence bytes in)
                      bytes)))))
    (when (< (length data) 12) (font-fail "too short"))
    (let* ((tag (tag-string data 0))
           (base (if (string= tag "ttcf") (read-u32 data 12) 0))
           (kind (read-u32 data base))
           (font (make-sfnt :data data)))
      (unless (member kind '(#x00010000 #x74727565 #x4F54544F #x74797031))
        (font-fail "not a TrueType or OpenType file"))
      (setf (sfnt-cff-p font) (= kind #x4F54544F))
      (read-directory font base)
      (read-header font)
      font)))

(defun read-header (font)
  "Read the head, maxp, hhea and OS/2 numbers of FONT."
  (let ((data (sfnt-data font)))
    (let ((head (table-start font "head")))
      (setf (sfnt-units-per-em font)
            (max 16 (read-u16 data (+ head 18)))
            (sfnt-loca-long font)
            (= 1 (read-s16 data (+ head 50)))))
    (let ((maxp (table-start font "maxp")))
      (setf (sfnt-glyph-count font) (read-u16 data (+ maxp 4))))
    (when (sfnt-has-table font "hhea")
      (let ((hhea (table-start font "hhea")))
        (setf (sfnt-ascent font) (read-s16 data (+ hhea 4))
              (sfnt-descent font) (read-s16 data (+ hhea 6))
              (sfnt-metric-count font) (read-u16 data (+ hhea 34)))))
    (read-cmap-directory font)
    (when (and (not (sfnt-cff-p font)) (sfnt-has-table font "CFF "))
      (setf (sfnt-cff-p font) t))))

;;; Widths

(defun sfnt-advance (font gid)
  "Return the advance of glyph GID of FONT, in font units, or 0."
  (let ((count (sfnt-metric-count font)))
    (if (or (zerop count) (not (sfnt-has-table font "hmtx")))
        0
        (let ((start (table-start font "hmtx")))
          (handler-case
              (read-u16 (sfnt-data font)
                        (+ start (* 4 (min gid (1- count)))))
            (font-error () 0))))))

;;; Character maps

(defun read-cmap-directory (font)
  "Make the CMAPS of FONT a list of (PLATFORM ENCODING FORMAT START), one
for each subtable of a format that is known."
  (when (sfnt-has-table font "cmap")
    (let* ((data (sfnt-data font))
           (base (table-start font "cmap"))
           (count (read-u16 data (+ base 2)))
           (found '()))
      (ignore-errors
       (dotimes (i count)
         (let* ((at (+ base 4 (* i 8)))
                (start (+ base (read-u32 data (+ at 4))))
                (format (read-u16 data start)))
           (when (member format '(0 4 6 12))
             (push (list (read-u16 data at) (read-u16 data (+ at 2))
                         format start)
                   found)))))
      (setf (sfnt-cmaps font) (nreverse found)))))

(defun lookup-format-4 (data start code)
  "Return the glyph of CODE in the format 4 subtable at START, or 0."
  (when (> code #xFFFF) (return-from lookup-format-4 0))
  (let* ((segments (ash (read-u16 data (+ start 6)) -1))
         (ends (+ start 14))
         (starts (+ ends (* 2 segments) 2))
         (deltas (+ starts (* 2 segments)))
         (offsets (+ deltas (* 2 segments)))
         (low 0) (high (1- segments)))
    (loop :while (<= low high)
          :do (let* ((mid (ash (+ low high) -1))
                     (end (read-u16 data (+ ends (* 2 mid)))))
                (cond ((> code end) (setf low (1+ mid)))
                      ((< code (read-u16 data (+ starts (* 2 mid))))
                       (setf high (1- mid)))
                      (t
                       (let ((offset (read-u16 data
                                               (+ offsets (* 2 mid))))
                             (delta (read-u16 data
                                              (+ deltas (* 2 mid))))
                             (first (read-u16 data
                                              (+ starts (* 2 mid)))))
                         (return-from lookup-format-4
                           (if (zerop offset)
                               (logand #xFFFF (+ code delta))
                               (let ((g (read-u16
                                         data
                                         (+ offsets (* 2 mid) offset
                                            (* 2 (- code first))))))
                                 (if (zerop g)
                                     0
                                     (logand #xFFFF (+ g delta)))))))))))
    0))

(defun lookup-format-12 (data start code)
  "Return the glyph of CODE in the format 12 subtable at START, or 0."
  (let ((low 0) (high (1- (read-u32 data (+ start 12)))))
    (loop :while (<= low high)
          :do (let* ((mid (ash (+ low high) -1))
                     (at (+ start 16 (* 12 mid)))
                     (first (read-u32 data at))
                     (last (read-u32 data (+ at 4))))
                (cond ((< code first) (setf high (1- mid)))
                      ((> code last) (setf low (1+ mid)))
                      (t (return-from lookup-format-12
                           (+ (read-u32 data (+ at 8))
                              (- code first)))))))
    0))

(defun sfnt-cmap-lookup (font platform encoding code)
  "Return the glyph that the map of PLATFORM and ENCODING of FONT has for
CODE, or 0 when there is none or no such map. Return NIL when FONT has no
map of that platform and encoding."
  (let ((map (find-if (lambda (m) (and (= (first m) platform)
                                       (= (second m) encoding)))
                      (sfnt-cmaps font))))
    (and map
         (let ((data (sfnt-data font)) (start (fourth map)))
           (handler-case
               (ecase (third map)
                 (0 (if (< code 256) (read-u8 data (+ start 6 code)) 0))
                 (4 (lookup-format-4 data start code))
                 (6 (let ((first (read-u16 data (+ start 6)))
                          (count (read-u16 data (+ start 8))))
                      (if (< -1 (- code first) count)
                          (read-u16 data (+ start 10 (* 2 (- code first))))
                          0)))
                 (12 (lookup-format-12 data start code)))
             (font-error () 0))))))

(defun sfnt-unicode-glyph (font code)
  "Return the glyph of FONT for the Unicode character CODE, or 0."
  (or (loop :for (platform encoding) :in '((3 10) (0 4) (0 6) (3 1) (0 3)
                                           (0 2) (0 1) (0 0))
            :for g := (sfnt-cmap-lookup font platform encoding code)
            :when (and g (plusp g)) :return g)
      0))

;;; Names of glyphs

(defparameter *standard-names*
  #(".notdef" ".null" "nonmarkingreturn" "space" "exclam" "quotedbl"
    "numbersign" "dollar" "percent" "ampersand" "quotesingle" "parenleft"
    "parenright" "asterisk" "plus" "comma" "hyphen" "period" "slash" "zero"
    "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "colon"
    "semicolon" "less" "equal" "greater" "question" "at" "A" "B" "C" "D" "E"
    "F" "G" "H" "I" "J" "K" "L" "M" "N" "O" "P" "Q" "R" "S" "T" "U" "V" "W"
    "X" "Y" "Z" "bracketleft" "backslash" "bracketright" "asciicircum"
    "underscore" "grave" "a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l" "m"
    "n" "o" "p" "q" "r" "s" "t" "u" "v" "w" "x" "y" "z" "braceleft" "bar"
    "braceright" "asciitilde" "Adieresis" "Aring" "Ccedilla" "Eacute"
    "Ntilde" "Odieresis" "Udieresis" "aacute" "agrave" "acircumflex"
    "adieresis" "atilde" "aring" "ccedilla" "eacute" "egrave" "ecircumflex"
    "edieresis" "iacute" "igrave" "icircumflex" "idieresis" "ntilde" "oacute"
    "ograve" "ocircumflex" "odieresis" "otilde" "uacute" "ugrave"
    "ucircumflex" "udieresis" "dagger" "degree" "cent" "sterling" "section"
    "bullet" "paragraph" "germandbls" "registered" "copyright" "trademark"
    "acute" "dieresis" "notequal" "AE" "Oslash" "infinity" "plusminus"
    "lessequal" "greaterequal" "yen" "mu" "partialdiff" "summation" "product"
    "pi" "integral" "ordfeminine" "ordmasculine" "Omega" "ae" "oslash"
    "questiondown" "exclamdown" "logicalnot" "radical" "florin" "approxequal"
    "Delta" "guillemotleft" "guillemotright" "ellipsis" "nonbreakingspace"
    "Agrave" "Atilde" "Otilde" "OE" "oe" "endash" "emdash" "quotedblleft"
    "quotedblright" "quoteleft" "quoteright" "divide" "lozenge" "ydieresis"
    "Ydieresis" "fraction" "currency" "guilsinglleft" "guilsinglright" "fi"
    "fl" "daggerdbl" "periodcentered" "quotesinglbase" "quotedblbase"
    "perthousand" "Acircumflex" "Ecircumflex" "Aacute" "Edieresis" "Egrave"
    "Iacute" "Icircumflex" "Idieresis" "Igrave" "Oacute" "Ocircumflex"
    "apple" "Ograve" "Uacute" "Ucircumflex" "Ugrave" "dotlessi" "circumflex"
    "tilde" "macron" "breve" "dotaccent" "ring" "cedilla" "hungarumlaut"
    "ogonek" "caron" "Lslash" "lslash" "Scaron" "scaron" "Zcaron" "zcaron"
    "brokenbar" "Eth" "eth" "Yacute" "yacute" "Thorn" "thorn" "minus"
    "multiply" "onesuperior" "twosuperior" "threesuperior" "onehalf"
    "onequarter" "threequarters" "franc" "Gbreve" "gbreve" "Idotaccent"
    "Scedilla" "scedilla" "Cacute" "cacute" "Ccaron" "ccaron" "dcroat")
  "The 258 names of glyphs that the post table of format 2 refers to by
number, in the order of the Macintosh.")

(defun read-glyph-names (font)
  "Return the names of the glyphs of FONT as a vector, or NIL when its
post table has none."
  (when (sfnt-has-table font "post")
    (let* ((data (sfnt-data font))
           (start (table-start font "post"))
           (size (nth-value 1 (sfnt-table-range font "post"))))
      (when (= (read-u32 data start) #x00020000)
        (handler-case
            (let* ((count (read-u16 data (+ start 32)))
                   (indexes (loop :for i :below count
                                  :collect (read-u16
                                            data (+ start 34 (* 2 i)))))
                   (at (+ start 34 (* 2 count)))
                   (end (+ start size))
                   (extra '()))
              (loop :while (< at end)
                    :do (let ((n (read-u8 data at)))
                          (when (> (+ at 1 n) end) (return))
                          (push (map 'string #'code-char
                                     (subseq data (1+ at) (+ at 1 n)))
                                extra)
                          (incf at (1+ n))))
              (let ((extra (coerce (nreverse extra) 'vector)))
                (map 'vector
                     (lambda (i)
                       (if (< i 258)
                           (aref *standard-names* i)
                           (let ((k (- i 258)))
                             (if (< k (length extra)) (aref extra k) nil))))
                     indexes)))
          (font-error () nil))))))

(defun glyph-names (font)
  "Return the vector of names of FONT, read once, or NIL."
  (when (eq (sfnt-names font) :unread)
    (setf (sfnt-names font) (read-glyph-names font)))
  (sfnt-names font))

(defun sfnt-glyph-name (font gid)
  "Return the name that the post table of FONT gives glyph GID, or NIL."
  (let ((names (glyph-names font)))
    (and names (< -1 gid (length names)) (aref names gid))))

(defun sfnt-name-glyph (font name)
  "Return the glyph of FONT that has the NAME, or NIL when there is none."
  (let ((names (glyph-names font)))
    (and names (position name names :test #'equal))))

(defun sfnt-family-name (font)
  "Return the family name of FONT, from its name table, or NIL."
  (when (sfnt-has-table font "name")
    (handler-case
        (let* ((data (sfnt-data font))
               (start (table-start font "name"))
               (count (read-u16 data (+ start 2)))
               (strings (+ start (read-u16 data (+ start 4)))))
          (dotimes (i count)
            (let* ((at (+ start 6 (* 12 i)))
                   (platform (read-u16 data at))
                   (id (read-u16 data (+ at 6)))
                   (length (read-u16 data (+ at 8)))
                   (offset (read-u16 data (+ at 10))))
              (when (= id 1)
                (return-from sfnt-family-name
                  (if (member platform '(0 3))
                      (let ((s (make-string (floor length 2))))
                        (dotimes (k (length s) s)
                          (setf (char s k)
                                (code-char
                                 (read-u16 data
                                           (+ strings offset (* 2 k)))))))
                      (map 'string #'code-char
                           (subseq data (+ strings offset)
                                   (+ strings offset length)))))))))
      (font-error () nil))))

;;; Outlines

(defun glyph-range (font gid)
  "Return the start and the end of the data of glyph GID in glyf, or NIL
when it has none."
  (when (and (< -1 gid (sfnt-glyph-count font)) (sfnt-has-table font "loca")
             (sfnt-has-table font "glyf"))
    (let* ((data (sfnt-data font))
           (loca (table-start font "loca"))
           (glyf (table-start font "glyf"))
           (long (sfnt-loca-long font))
           (a (if long
                  (read-u32 data (+ loca (* 4 gid)))
                  (* 2 (read-u16 data (+ loca (* 2 gid))))))
           (b (if long
                  (read-u32 data (+ loca (* 4 (1+ gid))))
                  (* 2 (read-u16 data (+ loca (* 2 (1+ gid))))))))
      (and (< a b) (values (+ glyf a) (+ glyf b))))))

(defun simple-contours (font start)
  "Return the contours of the simple glyph at START in glyf, each a list of
(X Y ON-CURVE) in font units."
  (let* ((data (sfnt-data font))
         (count (read-s16 data start))
         (ends (loop :for i :below count
                     :collect (read-u16 data (+ start 10 (* 2 i)))))
         (points (if ends (1+ (car (last ends))) 0))
         (at (+ start 10 (* 2 count)))
         (flags (make-array points :element-type '(unsigned-byte 8)))
         (xs (make-array points :initial-element 0))
         (ys (make-array points :initial-element 0)))
    (incf at (+ 2 (read-u16 data at)))
    (let ((i 0))
      (loop :while (< i points)
            :do (let ((flag (read-u8 data at)))
                  (incf at)
                  (setf (aref flags i) flag)
                  (incf i)
                  (when (logtest flag 8)
                    (let ((repeat (read-u8 data at)))
                      (incf at)
                      (dotimes (k repeat)
                        (when (< i points)
                          (setf (aref flags i) flag)
                          (incf i))))))))
    (flet ((coordinates (vector short-bit same-bit)
             (let ((value 0))
               (dotimes (i points)
                 (let ((flag (aref flags i)))
                   (cond ((logtest flag short-bit)
                          (let ((d (read-u8 data at)))
                            (incf at)
                            (incf value (if (logtest flag same-bit)
                                            d
                                            (- d)))))
                         ((not (logtest flag same-bit))
                          (incf value (read-s16 data at))
                          (incf at 2))))
                 (setf (aref vector i) value)))))
      (coordinates xs 2 16)
      (coordinates ys 4 32))
    (let ((first 0))
      (loop :for end :in ends
            :collect (prog1
                         (loop :for i :from first :to end
                               :collect (list (aref xs i) (aref ys i)
                                              (logtest (aref flags i) 1)))
                       (setf first (1+ end)))))))

(defun f2dot14 (data at)
  "Return the number of 2.14 fixed point at AT in DATA."
  (/ (read-s16 data at) 16384d0))

(defun transform-contours (contours a b c d e f)
  "Return CONTOURS moved by the matrix A B C D E F."
  (mapcar (lambda (contour)
            (mapcar (lambda (p)
                      (destructuring-bind (x y on) p
                        (list (+ (* a x) (* c y) e)
                              (+ (* b x) (* d y) f)
                              on)))
                    contour))
          contours))

(defun glyph-contours (font gid depth)
  "Return the contours of glyph GID of FONT, those of the parts of a
composite put where they go. DEPTH is how deep the parts are."
  (when (> depth 8) (return-from glyph-contours '()))
  (multiple-value-bind (start end) (glyph-range font gid)
    (when start
      (let* ((data (sfnt-data font))
             (count (read-s16 data start)))
        (if (>= count 0)
            (simple-contours font start)
            (let ((at (+ start 10)) (result '()))
              (loop
                (let* ((flags (read-u16 data at))
                       (part (read-u16 data (+ at 2)))
                       (a 1d0) (b 0d0) (c 0d0) (d 1d0) (e 0) (f 0))
                  (incf at 4)
                  (if (logtest flags 1)
                      (progn (setf e (read-s16 data at)
                                   f (read-s16 data (+ at 2)))
                             (incf at 4))
                      (progn (setf e (let ((u (read-u8 data at)))
                                       (if (>= u 128) (- u 256) u))
                                   f (let ((u (read-u8 data (1+ at))))
                                       (if (>= u 128) (- u 256) u)))
                             (incf at 2)))
                  (unless (logtest flags 2) (setf e 0 f 0))
                  (cond ((logtest flags 8)
                         (setf a (f2dot14 data at) d a)
                         (incf at 2))
                        ((logtest flags #x40)
                         (setf a (f2dot14 data at)
                               d (f2dot14 data (+ at 2)))
                         (incf at 4))
                        ((logtest flags #x80)
                         (setf a (f2dot14 data at)
                               b (f2dot14 data (+ at 2))
                               c (f2dot14 data (+ at 4))
                               d (f2dot14 data (+ at 6)))
                         (incf at 8)))
                  (setf result
                        (append result
                                (transform-contours
                                 (glyph-contours font part (1+ depth))
                                 a b c d e f)))
                  (unless (logtest flags #x20) (return))
                  (when (>= at end) (return))))
              result))))))

(defun contour-path (path contour)
  "Add CONTOUR, a list of (X Y ON-CURVE), to PATH as lines and quadratic
curves: two curve points in a row have the point between them on the
curve, and a contour that begins off the curve begins at such a point."
  (let* ((points (coerce contour 'vector))
         (n (length points)))
    (when (< n 2) (return-from contour-path))
    (flet ((x (i) (first (aref points (mod i n))))
           (y (i) (second (aref points (mod i n))))
           (on (i) (third (aref points (mod i n)))))
      (let (start-x start-y first)
        (cond ((on 0) (setf start-x (x 0) start-y (y 0) first 1))
              ((on (1- n)) (setf start-x (x (1- n)) start-y (y (1- n))
                                 first 0 n (1- n)))
              (t (setf start-x (/ (+ (x 0) (x (1- n))) 2d0)
                       start-y (/ (+ (y 0) (y (1- n))) 2d0)
                       first 0)))
        (path-move-to path (float start-x 1d0) (float start-y 1d0))
        (let ((pending nil))
          (loop :for i :from first :below (+ first (if (on 0) (1- n) n))
                :do (if (on i)
                        (progn
                          (if pending
                              (path-quad-to path (car pending)
                                            (cdr pending)
                                            (float (x i) 1d0)
                                            (float (y i) 1d0))
                              (path-line-to path (float (x i) 1d0)
                                            (float (y i) 1d0)))
                          (setf pending nil))
                        (progn
                          (when pending
                            (let ((mx (/ (+ (car pending) (x i)) 2d0))
                                  (my (/ (+ (cdr pending) (y i)) 2d0)))
                              (path-quad-to path (car pending)
                                            (cdr pending) mx my)))
                          (setf pending (cons (float (x i) 1d0)
                                              (float (y i) 1d0))))))
          (when pending
            (path-quad-to path (car pending) (cdr pending)
                          (float start-x 1d0) (float start-y 1d0))))
        (path-close path)))))

(defun sfnt-glyph-path (font gid)
  "Return the outline of glyph GID of FONT as a path in font units, with
the y axis up. The path is kept, and must not be changed. A glyph with no
outline, or one that is wrong, gives an empty path. A font with CFF
outlines is not read here."
  (multiple-value-bind (path found) (gethash gid (sfnt-cache font))
    (if found
        path
        (setf (gethash gid (sfnt-cache font))
              (let ((path (make-path)))
                (handler-case
                    (dolist (contour (glyph-contours font gid 0))
                      (contour-path path contour))
                  (font-error () (setf path (make-path))))
                path)))))
