(defpackage :yogi/library/pdf-font
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:zlib-inflate)
  (:import-from :yogi/library/path
                #:make-path)
  (:import-from :yogi/library/truetype
                #:font-error
                #:open-sfnt
                #:sfnt-advance
                #:sfnt-cmap-lookup
                #:sfnt-data
                #:sfnt-glyph-path
                #:sfnt-name-glyph
                #:sfnt-table-range
                #:sfnt-units-per-em
                #:sfnt-unicode-glyph)
  (:import-from :yogi/library/cff
                #:cff-advance
                #:cff-cid-glyph
                #:cff-cid-p
                #:cff-encoding-glyph
                #:cff-glyph-path
                #:cff-name-glyph
                #:cff-units-per-em
                #:open-cff)
  (:import-from :yogi/library/type1
                #:open-type1
                #:type1-advance
                #:type1-encoding-names
                #:type1-glyph-names
                #:type1-glyph-path
                #:type1-units-per-em)
  (:import-from :yogi/library/glyphlist
                #:glyph-unicode)
  (:import-from :yogi/library/pdf-encoding
                #:*mac-roman-encoding*
                #:*symbol-encoding*
                #:*symbol-widths*
                #:*zapf-dingbats-encoding*
                #:*zapf-dingbats-widths*
                #:zapf-dingbats-unicode
                #:*win-ansi-encoding*
                #:encoding-named)
  (:import-from :yogi/library/cff
                #:*standard-encoding*)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:make-lexer
                #:parse-object
                #:pdf-dict-p
                #:pdf-operator-p
                #:pdf-stream-dict
                #:pdf-stream-p
                #:pdf-string-p
                #:pdf-eof-p)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:export #:pdf-font
           #:pdf-font-p
           #:pdf-font-kind
           #:pdf-font-name
           #:pdf-font-matrix
           #:pdf-font-vertical-p
           #:font-vertical-metrics
           #:load-pdf-font
           #:font-codes
           #:font-width
           #:font-outline
           #:font-unicode
           #:font-box
           #:font-char-proc
           #:font-char-resources
           #:*font-directory*
           #:*system-font-directories*)
  (:documentation "The fonts of PDF, made ready to draw: a font dictionary
becomes a PDF-FONT that splits the bytes of a string into codes, says how
wide each code is, and gives the outline of its glyph as a path.

Simple fonts, Type 1 and TrueType, take a code to a glyph by the names of
an encoding and the Differences array; composite fonts, Type 0, by a CMap
to a CID and then to a glyph. The CMaps may be embedded or predefined, the
latter read from the directory of CMaps, with vertical writing and its
metrics. Fonts that are embedded are read as TrueType, OpenType, CFF or
Type 1. A font that is not embedded is replaced by the Liberation font that
is closest, from the directory of fonts, and its widths are those of the
PDF; Symbol is drawn with a system font that has the characters, if there
is one, and ZapfDingbats with the bundled DejaVu dingbats. Type 3 fonts
are not outlines but small programs, so they give the stream of the glyph.
Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-font)

;;; Code:

(defvar *font-directory* nil
  "The directory of the bundled fonts, or NIL to look for data/fonts next
to the system yogi.")

(defvar *system-font-directories*
  (list "/usr/share/fonts/" "/usr/local/share/fonts/"
        "~/.local/share/fonts/" "~/.guix-profile/share/fonts/"
        "/run/current-system/profile/share/fonts/")
  "Where fonts of the system are looked for, when the bundled ones do not
have a character.")

(defvar *font-files* (make-hash-table :test 'equal)
  "The fonts that were opened from files, by name, so that each is read
once. A name with no file keeps NIL.")

(defstruct (program (:copier nil))
  "The outlines of a font: a SFNT, a CFF or a Type 1 font T1, with its
units per em. For a Type 1 font a glyph is its place in T1-NAMES plus 1,
and T1-INDEX gives that place by name."
  sfnt cff t1 (t1-names nil) (t1-index nil) (units 1000))

(defstruct (pdf-font (:copier nil))
  "A font of PDF, made ready. KIND is :SIMPLE, :COMPOSITE or :TYPE3, NAME
its BaseFont. PROGRAM holds the outlines. For simple fonts GLYPHS is the
glyph by code and WIDTHS the width by code; for composite ones CMAP turns
a string into codes, CID-GID is the map of CIDs to glyphs, and WIDTH-TABLE,
DEFAULT-WIDTH the widths of CIDs. TYPE3 holds the char procs."
  (doc nil) (dict nil) (kind :simple) (name "") (program nil)
  (glyphs (make-array 256 :initial-element nil))
  (widths (make-array 256 :initial-element nil))
  (missing-width 0)
  (cmap nil) (cid-gid nil) (cid-p nil)
  (width-table (make-hash-table)) (default-width 1000)
  (vertical-p nil) (dw2 (list 880 -1000)) (w2-table (make-hash-table))
  (matrix nil) (char-procs nil) (names nil) (resources nil)
  (tounicode :unloaded) (box :unloaded))

(defun name-string (name)
  "Return the PDF name NAME, a keyword, as a string."
  (if (symbolp name) (symbol-name name) ""))

;;; Files of fonts

(defun font-directory ()
  "Return the directory of the bundled fonts, or NIL."
  (or *font-directory*
      (ignore-errors
       (asdf:system-relative-pathname :yogi "data/fonts/"))))

(defun open-font-file (path)
  "Open the SFNT in the file PATH, once, or return NIL."
  (multiple-value-bind (font found) (gethash (namestring path) *font-files*)
    (if found
        font
        (setf (gethash (namestring path) *font-files*)
              (ignore-errors (and (probe-file path) (open-sfnt path)))))))

(defun find-system-font (file)
  "Return the SFNT of the font that has the name FILE, from the system
directories, or NIL."
  (multiple-value-bind (font found) (gethash file *font-files*)
    (if found
        font
        (setf (gethash file *font-files*)
              (dolist (directory *system-font-directories* nil)
                (let ((hit (ignore-errors
                            (first (directory
                                    (merge-pathnames
                                     (concatenate 'string "**/" file)
                                     (uiop:ensure-directory-pathname
                                      (merge-pathnames directory))))))))
                  (when hit
                    (return (open-font-file hit)))))))))

;;; Choosing a stand in

(defun bare-name (name)
  "Return the font name NAME in lower case, with the subset tag and the
spaces taken out."
  (let* ((s (if (and (> (length name) 7) (char= #\+ (char name 6))
                     (every #'upper-case-p (subseq name 0 6)))
                (subseq name 7)
                name)))
    (string-downcase (remove-if (lambda (c) (member c '(#\Space #\, #\-
                                                        #\_)))
                                s))))

(defun has (name &rest parts)
  "True when the string NAME has any of PARTS in it."
  (some (lambda (part) (search part name)) parts))

(defun standard-family (name flags)
  "Return :SANS, :SERIF, :MONO, :SYMBOL or :DINGBATS for the font NAME,
lower case, and the descriptor FLAGS."
  (cond ((has name "zapfdingbats" "dingbats") :dingbats)
        ((or (string= name "symbol") (has name "symbolmt")) :symbol)
        ((has name "courier" "mono" "consolas" "typewriter" "lucidaconsole")
         :mono)
        ((has name "sans" "helvetica" "arial" "calibri" "verdana" "tahoma"
              "gothic" "segoe")
         :sans)
        ((has name "times" "serif" "georgia" "palatino" "garamond"
              "bookman" "century" "cambria" "minion" "roman" "charter"
              "baskerville" "didot")
         :serif)
        ((logtest flags 1) :mono)
        ((logtest flags 2) :serif)
        (t :sans)))

(defun standard-style (name flags weight angle)
  "Return whether the font is bold and whether it is italic."
  (values (or (has name "bold" "black" "heavy" "demi")
              (logtest flags #x40000)
              (and weight (>= weight 700)))
          (or (has name "italic" "oblique" "slanted")
              (logtest flags 64)
              (and angle (/= angle 0)))))

(defun bundled-font (file)
  "Return the SFNT of the font FILE of the directory of the bundled fonts,
or NIL."
  (let ((directory (font-directory)))
    (and directory
         (open-font-file
          (merge-pathnames file (uiop:ensure-directory-pathname
                                 directory))))))

(defun liberation (family bold italic)
  "Return the SFNT of the Liberation font of FAMILY, :SANS, :SERIF or
:MONO, in the style that BOLD and ITALIC say."
  (let ((directory (font-directory)))
    (and directory
         (open-font-file
          (merge-pathnames
           (format nil "Liberation~A-~A.ttf"
                   (ecase family (:sans "Sans") (:serif "Serif")
                     (:mono "Mono"))
                   (cond ((and bold italic) "BoldItalic") (bold "Bold")
                         (italic "Italic") (t "Regular")))
           (uiop:ensure-directory-pathname directory))))))

(defun substitute-program (name flags weight angle)
  "Return a PROGRAM, and its family, that stands for a font that is not
there: Liberation for the fonts of text, a system font for Symbol."
  (let ((family (standard-family name flags)))
    (multiple-value-bind (bold italic) (standard-style name flags weight
                                                       angle)
      (let ((sfnt (case family
                    (:dingbats
                     (or (bundled-font "DejaVuDingbats.ttf")
                         (find-system-font "DejaVuSans.ttf")))
                    (:symbol
                     (or (find-system-font "DejaVuSans.ttf")
                         (find-system-font "Symbola.ttf")))
                    (t (liberation family bold italic)))))
        (values (and sfnt (make-program :sfnt sfnt
                                        :units (sfnt-units-per-em sfnt)))
                family)))))

;;; Reading the program of a font

(defun cff-of-sfnt (sfnt)
  "Return the CFF font that is the CFF table of SFNT, or NIL."
  (multiple-value-bind (start size) (sfnt-table-range sfnt "CFF ")
    (and start
         (open-cff (subseq (sfnt-data sfnt) start (+ start size))))))

(defun type1-program (font)
  "Return the PROGRAM for the Type 1 FONT."
  (let* ((names (coerce (type1-glyph-names font) 'vector))
         (index (make-hash-table :test 'equal)))
    (dotimes (i (length names))
      (setf (gethash (aref names i) index) (1+ i)))
    (make-program :t1 font :t1-names names :t1-index index
                  :units (type1-units-per-em font))))

(defun embedded-program (doc descriptor)
  "Return the PROGRAM that the FontFile entries of the DESCRIPTOR hold, or
NIL when there is none that can be read."
  (when (pdf-dict-p descriptor)
    (flet ((data (key)
             (let ((s (ref doc descriptor key)))
               (and (pdf-stream-p s)
                    (let ((d (ignore-errors (stream-data doc s))))
                      (and (typep d 'octets) (plusp (length d)) d))))))
      (ignore-errors
       (let ((ttf (data :|FontFile2|)) (f3 (data :|FontFile3|))
             (t1 (data :|FontFile|)))
         (cond
           (t1 (type1-program (open-type1 t1)))
           (ttf (let ((sfnt (open-sfnt ttf)))
                  (make-program :sfnt sfnt
                                :units (sfnt-units-per-em sfnt))))
           (f3 (if (and (> (length f3) 4)
                        (member (aref f3 0) '(0 79 116 1)) ; OTTO true 0 1
                        (not (and (= (aref f3 0) 1) (< (aref f3 1) 4)
                                  (< (aref f3 2) 8))))
                   (let ((sfnt (open-sfnt f3)))
                     (let ((cff (cff-of-sfnt sfnt)))
                       (make-program :sfnt sfnt :cff cff
                                     :units (sfnt-units-per-em sfnt))))
                   (let ((cff (open-cff f3)))
                     (make-program :cff cff
                                   :units (cff-units-per-em cff)))))
           (t nil)))))))

(defun program-path (program gid)
  "Return the outline of glyph GID of PROGRAM, or NIL."
  (and program gid (plusp gid)
       (ignore-errors
        (cond ((program-t1 program)
               (type1-glyph-path (program-t1 program)
                                 (aref (program-t1-names program)
                                       (1- gid))))
              ((program-cff program)
               (cff-glyph-path (program-cff program) gid))
              (t (sfnt-glyph-path (program-sfnt program) gid))))))

(defun program-advance (program gid)
  "Return the advance of glyph GID of PROGRAM in thousandths of an em."
  (and program gid
       (ignore-errors
        (* 1000d0 (/ (cond ((program-t1 program)
                            (type1-advance (program-t1 program)
                                           (aref (program-t1-names program)
                                                 (1- gid))))
                           ((program-cff program)
                            (cff-advance (program-cff program) gid))
                           (t (sfnt-advance (program-sfnt program) gid)))
                     (program-units program))))))

;;; Encodings of simple fonts

(defun differences (doc encoding names)
  "Put the Differences of the dictionary ENCODING into NAMES."
  (let ((array (ref-array doc encoding :|Differences|)) (code 0))
    (when array
      (loop :for item :across array
            :do (cond ((realp item) (setf code (round item)))
                      ((symbolp item)
                       (when (< -1 code 256)
                         (setf (aref names code) (name-string item)))
                       (incf code)))))))

(defun simple-names (doc dict builtin)
  "Return the vector of the names of the glyphs by code for the simple
font DICT: the base encoding, or BUILTIN, the vector the font has itself,
with the Differences put on it. The second value is true when the font
gave an encoding."
  (let* ((encoding (ref doc dict :|Encoding|))
         (names (make-array 256 :initial-element nil))
         (base (cond ((symbolp encoding) (encoding-named encoding))
                     ((pdf-dict-p encoding)
                      (encoding-named (ref doc encoding :|BaseEncoding|)))))
         (start (or base builtin)))
    (when start (replace names start))
    (when (pdf-dict-p encoding) (differences doc encoding names))
    (values names (and encoding t))))

(defun builtin-names (program)
  "Return the names by code that the CFF font of PROGRAM has, or NIL."
  (when (and program (program-t1 program))
    (return-from builtin-names (type1-encoding-names (program-t1 program))))
  (when (and program (program-cff program)
             (not (cff-cid-p (program-cff program))))
    (let ((cff (program-cff program)) (names (make-array 256)))
      (dotimes (code 256 names)
        (setf (aref names code)
              (let ((gid (cff-encoding-glyph cff code)))
                (and (plusp gid)
                     (yogi/library/cff:cff-glyph-name cff gid))))))))

(defun glyph-by-name (program name family)
  "Return the glyph of PROGRAM that the glyph NAME stands for, or NIL."
  (when (and name program)
    (let ((cff (program-cff program)) (sfnt (program-sfnt program)))
      (or (and (program-t1 program)
               (values (gethash name (program-t1-index program))))
          (and cff (cff-name-glyph cff name))
          (and sfnt (not cff)
               (or (sfnt-name-glyph sfnt name)
                   (let ((u (glyph-unicode name)))
                     (and u (let ((g (sfnt-unicode-glyph sfnt u)))
                              (and (plusp g) g))))))
          (and sfnt cff
               (let ((u (glyph-unicode name)))
                 (and u (let ((g (sfnt-unicode-glyph sfnt u)))
                          (and (plusp g) g)))))
          (and (eq family :dingbats) sfnt
               (let* ((u (zapf-dingbats-unicode name))
                      (g (and u (sfnt-unicode-glyph sfnt u))))
                 (and g (plusp g) g)))))))

(defun truetype-glyph (sfnt code name symbolic)
  "Return the glyph of the TrueType font SFNT for CODE, which the encoding
calls NAME, by the rules of PDF: through Unicode for a font that is not
symbolic, and through the maps that have the code itself for one that
is."
  (flet ((good (g) (and g (plusp g) g)))
    (or (and (not symbolic) name
             (or (let ((u (glyph-unicode name)))
                   (and u (good (sfnt-cmap-lookup sfnt 3 1 u))))
                 (let ((m (position name *mac-roman-encoding*
                                    :test #'equal)))
                   (and m (good (sfnt-cmap-lookup sfnt 1 0 m))))
                 (let ((g (sfnt-name-glyph sfnt name))) (good g))))
        (good (sfnt-cmap-lookup sfnt 3 0 code))
        (good (sfnt-cmap-lookup sfnt 3 0 (+ #xF000 code)))
        (good (sfnt-cmap-lookup sfnt 1 0 code))
        (and name (let ((u (glyph-unicode name)))
                    (and u (good (sfnt-unicode-glyph sfnt u)))))
        (good (sfnt-cmap-lookup sfnt 3 1 code)))))

;;; Simple fonts

(defun load-widths (doc dict font descriptor)
  "Put the widths of the Widths array of DICT into FONT."
  (let ((first (round (ref-number doc dict :|FirstChar| 0)))
        (array (ref-array doc dict :|Widths|)))
    (setf (pdf-font-missing-width font)
          (if (pdf-dict-p descriptor)
              (ref-number doc descriptor :|MissingWidth| 0)
              0))
    (when array
      (loop :for w :across array :for code :from first
            :do (when (and (realp w) (< -1 code 256))
                  (setf (aref (pdf-font-widths font) code) w))))))

(defun load-simple-font (doc dict font)
  "Fill FONT from the simple font DICT."
  (let* ((descriptor (ref doc dict :|FontDescriptor|))
         (flags (if (pdf-dict-p descriptor)
                    (round (ref-number doc descriptor :|Flags| 0))
                    0))
         (weight (and (pdf-dict-p descriptor)
                      (ref-number doc descriptor :|FontWeight|)))
         (angle (and (pdf-dict-p descriptor)
                     (ref-number doc descriptor :|ItalicAngle|)))
         (embedded (embedded-program doc descriptor))
         (bare (bare-name (pdf-font-name font)))
         (family (standard-family bare flags))
         (symbolic (or (logtest flags 4) (member family '(:symbol
                                                          :dingbats))))
         (true-type (eq (ref doc dict :|Subtype|) :|TrueType|))
         (program embedded))
    (unless program
      (multiple-value-bind (p f) (substitute-program bare flags weight
                                                     angle)
        (setf program p family f)))
    (setf (pdf-font-program font) program)
    (load-widths doc dict font descriptor)
    (let* ((builtin (cond (embedded (builtin-names embedded))
                          ((eq family :symbol) *symbol-encoding*)
                          ((eq family :dingbats) *zapf-dingbats-encoding*)
                          (true-type *win-ansi-encoding*)
                          (t *standard-encoding*))))
      (multiple-value-bind (names given) (simple-names doc dict builtin)
        (setf (pdf-font-names font) names)
        (dotimes (code 256)
          (let ((name (aref names code)))
            (setf (aref (pdf-font-glyphs font) code)
                  (and program
                       (cond
                         ((and embedded (program-t1 embedded))
                          (glyph-by-name program name family))
                         ((and embedded (program-cff embedded))
                          (or (glyph-by-name program name family)
                              (and (not given)
                                   (let ((g (cff-encoding-glyph
                                             (program-cff program) code)))
                                     (and (plusp g) g)))
                              (and (null name)
                                   (let ((g (cff-encoding-glyph
                                             (program-cff program) code)))
                                     (and (plusp g) g)))))
                         ((and embedded (program-sfnt embedded))
                          (truetype-glyph (program-sfnt program) code name
                                          (and symbolic (not given))))
                         (t (glyph-by-name program name family)))))))))
    (unless (or embedded (pdf-font-widths-given-p font))
      (setf (pdf-font-widths font) (standard-widths font family program)))))

(defun pdf-font-widths-given-p (font)
  "True when the PDF gave widths for any code of FONT."
  (some #'identity (pdf-font-widths font)))

(defun standard-widths (font family program)
  "Return the vector of widths by code of the stand in for a font with no
Widths: those of the AFM for Symbol and ZapfDingbats, the advances of the
stand in otherwise."
  (let ((widths (make-array 256 :initial-element nil)))
    (case family
      (:symbol (dotimes (i 256) (setf (aref widths i)
                                      (aref *symbol-widths* i))))
      (:dingbats (dotimes (i 256) (setf (aref widths i)
                                        (aref *zapf-dingbats-widths* i))))
      (t (dotimes (i 256)
           (let ((gid (aref (pdf-font-glyphs font) i)))
             (setf (aref widths i) (and gid (program-advance program gid)))))))
    widths))

;;; Composite fonts

;;; CMaps

(defstruct (cmap (:copier nil))
  "The codespaces and the maps to CIDs of a CMap: SPACES is a list of
(BYTES LOW HIGH), RANGES a vector of (BYTES LOW HIGH CID) sorted by bytes
and then LOW. PARENT is the CMap that this one adds to, and VERTICAL is true
for writing mode 1."
  (spaces '()) (ranges (vector)) (identity t) (parent nil) (vertical nil))

(defvar *cmap-directory* nil
  "The directory of the predefined CMaps, or NIL to look for data/cmaps
next to the system yogi.")

(defvar *predefined-cmaps* (make-hash-table :test 'equal)
  "The predefined CMaps that have been read, by name.")

(defun cmap-directory ()
  "Return the directory of the predefined CMaps, or NIL."
  (or *cmap-directory*
      (ignore-errors
       (asdf:system-relative-pathname :yogi "data/cmaps/"))))

(defun identity-cmap (&optional vertical)
  "Return the CMap of Identity-H, or of Identity-V when VERTICAL: two
bytes, and the code is the CID."
  (make-cmap :spaces (list (list 2 0 #xFFFF)) :identity t
             :vertical vertical))

(defun octets-integer (octets)
  "Return the number that the bytes OCTETS write, the high byte first."
  (let ((v 0)) (loop :for b :across octets :do (setf v (+ (* v 256) b))) v))

(defun read-cmap-file (name)
  "Return the CMAP that the file of the predefined CMap NAME holds, with
the CMap it builds on, or NIL."
  (let ((directory (cmap-directory)))
    (when (and directory (plusp (length name))
               (every (lambda (c) (or (alphanumericp c) (char= c #\-)))
                      name))
      (let ((path (merge-pathnames (format nil "~A.cmap" name)
                                   (uiop:ensure-directory-pathname
                                    directory))))
        (when (probe-file path)
          (let* ((file (with-open-file (in path :element-type
                                           '(unsigned-byte 8))
                         (let ((v (make-array (file-length in)
                                              :element-type
                                              '(unsigned-byte 8))))
                           (read-sequence v in) v)))
                 (data (zlib-inflate file)) (at 4))
            (when (and (> (length data) 8)
                       (equalp (subseq data 0 4) #(89 67 77 49)))
              (flet ((int (n)
                       (prog1 (octets-integer (subseq data at (+ at n)))
                         (incf at n))))
                (let* ((vertical (= 1 (int 1)))
                       (use (let ((n (int 1)))
                              (prog1 (map 'string #'code-char
                                          (subseq data at (+ at n)))
                                (incf at n))))
                       (spaces (loop :repeat (int 2)
                                     :collect (list (int 1) (int 4)
                                                    (int 4))))
                       (count (int 4))
                       (ranges (make-array count)))
                  (dotimes (i count)
                    (setf (aref ranges i) (list (int 1) (int 4) (int 4)
                                                (int 4))))
                  (let ((cmap (make-cmap :identity nil :vertical vertical
                                         :spaces spaces :ranges ranges)))
                    (when (plusp (length use))
                      (link-parent cmap (predefined-cmap use)))
                    cmap))))))))))

(defun predefined-cmap (name)
  "Return the predefined CMap that the name NAME, a string, stands for, or
NIL. Identity-H and Identity-V are made here, the others read once."
  (cond ((string= name "Identity-H") (identity-cmap))
        ((string= name "Identity-V") (identity-cmap t))
        (t (multiple-value-bind (cmap found)
               (gethash name *predefined-cmaps*)
             (if found
                 cmap
                 (setf (gethash name *predefined-cmaps*)
                       (ignore-errors (read-cmap-file name))))))))

(defun link-parent (cmap parent)
  "Make PARENT the CMap that CMAP adds to: what CMAP does not map, PARENT
does, and the codespaces of both hold."
  (when parent
    (setf (cmap-parent cmap) parent
          (cmap-spaces cmap) (append (cmap-spaces cmap)
                                     (cmap-spaces parent))))
  cmap)

(defun parse-cmap (data &optional parent)
  "Return the CMAP that the CMap program DATA makes, adding to PARENT, or
to the CMap that the program names with usecmap."
  (let ((lexer (make-lexer data)) (cmap (make-cmap :identity nil))
        (mode nil) (stack '()) (last-name nil))
    (loop
      (let ((object (handler-case (parse-object lexer)
                      (error () 'stop))))
        (cond
          ((eq object 'stop) (return))
          ((pdf-eof-p object)
           (when (>= (yogi/library/pdf-object:lexer-pos lexer)
                     (yogi/library/pdf-object:lexer-end lexer))
             (return)))
          ((pdf-operator-p object)
           (let ((op (symbol-name object)))
             (cond ((string= op "begincodespacerange") (setf mode :space
                                                           stack '()))
                   ((string= op "begincidrange") (setf mode :range
                                                      stack '()))
                   ((string= op "begincidchar") (setf mode :char
                                                     stack '()))
                   ((string= op "usecmap")
                    (when last-name
                      (setf parent (or (predefined-cmap
                                        (name-string last-name))
                                       parent))))
                   ((search "end" op) (setf mode nil stack '()))))
           )
          ((and (symbolp object) object (not (pdf-eof-p object)))
           (setf last-name object))
          ((and mode (or (pdf-string-p object) (integerp object)))
           (push object stack)
           (case mode
             (:space (when (= (length stack) 2)
                       (destructuring-bind (high low) stack
                         (push (list (length low) (octets-integer low)
                                     (octets-integer high))
                               (cmap-spaces cmap)))
                       (setf stack '())))
             (:range (when (= (length stack) 3)
                       (destructuring-bind (cid high low) stack
                         (when (and (integerp cid) (pdf-string-p low))
                           (push (list (length low) (octets-integer low)
                                       (octets-integer high) cid)
                                 (cmap-ranges cmap))))
                       (setf stack '())))
             (:char (when (= (length stack) 2)
                      (destructuring-bind (cid code) stack
                        (when (and (integerp cid) (pdf-string-p code))
                          (let ((c (octets-integer code)))
                            (push (list (length code) c c cid)
                                  (cmap-ranges cmap)))))
                      (setf stack '())))))
          (t nil))))
    (setf (cmap-spaces cmap) (nreverse (cmap-spaces cmap))
          (cmap-ranges cmap) (coerce (stable-sort
                                      (copy-list (cmap-ranges cmap))
                                      (lambda (a b)
                                        (or (< (first a) (first b))
                                            (and (= (first a) (first b))
                                                 (< (second a)
                                                    (second b))))))
                                     'vector))
    (link-parent cmap parent)
    (unless (cmap-spaces cmap)
      (setf (cmap-spaces cmap) (list (list 2 0 #xFFFF))))
    cmap))

(defun cmap-range-cid (cmap bytes code)
  "Return the CID that the ranges of CMAP itself give CODE of BYTES bytes,
or NIL."
  (let* ((ranges (cmap-ranges cmap)) (low 0)
         (high (1- (length ranges))) (found -1))
    (loop :while (<= low high)
          :do (let* ((mid (ash (+ low high) -1)) (r (aref ranges mid)))
                (if (or (< (first r) bytes)
                        (and (= (first r) bytes) (<= (second r) code)))
                    (setf found mid low (1+ mid))
                    (setf high (1- mid)))))
    (loop :for i :from found :downto (max 0 (- found 32))
          :for r := (aref ranges i)
          :while (= (first r) bytes)
          :do (when (<= (second r) code (third r))
                (return-from cmap-range-cid
                  (+ (fourth r) (- code (second r))))))
    nil))

(defun cmap-cid (cmap bytes code)
  "Return the CID that CMAP gives the CODE of BYTES bytes, or 0."
  (if (cmap-identity cmap)
      code
      (or (loop :for c := cmap :then (cmap-parent c) :while c
                :do (when (cmap-identity c) (return code))
                    (let ((cid (cmap-range-cid c bytes code)))
                      (when cid (return cid))))
          0)))

(defun in-codespace-p (octets at bytes low high)
  "Return true when the BYTES bytes of OCTETS from AT are inside the
codespace from LOW to HIGH byte by byte."
  (loop :for i :from 0 :below bytes
        :for shift := (* 8 (- bytes i 1))
        :always (<= (ldb (byte 8 shift) low)
                    (aref octets (+ at i))
                    (ldb (byte 8 shift) high))))

(defun cmap-decode (cmap octets)
  "Split OCTETS into codes by the codespaces of CMAP. Return a list of
(CODE BYTES)."
  (let ((result '()) (at 0) (n (length octets)))
    (loop :while (< at n)
          :do (let ((hit nil))
                (loop :for (bytes low high) :in (cmap-spaces cmap)
                      :do (when (and (<= (+ at bytes) n)
                                     (in-codespace-p octets at bytes
                                                     low high))
                            (setf hit (list (octets-integer
                                             (subseq octets at (+ at bytes)))
                                            bytes))
                            (return)))
                (unless hit
                  (let ((bytes (min (- n at)
                                    (reduce #'min (cmap-spaces cmap)
                                            :key #'first
                                            :initial-value 4))))
                    (setf hit (list (octets-integer
                                     (subseq octets at (+ at bytes)))
                                    bytes))))
                (push hit result)
                (incf at (second hit))))
    (nreverse result)))

(defun load-cid-widths (doc cid font)
  "Read DW and W of the CIDFont dictionary CID into FONT."
  (setf (pdf-font-default-width font) (ref-number doc cid :|DW| 1000))
  (let ((w (ref-array doc cid :|W|)) (i 0))
    (when w
      (loop :while (< i (length w))
            :do (let ((first (aref w i)) (next (and (< (1+ i) (length w))
                                                     (aref w (1+ i)))))
                  (cond ((and (realp first) (simple-vector-p next))
                         (loop :for width :across next :for k :from 0
                               :do (setf (gethash (+ (round first) k)
                                                  (pdf-font-width-table
                                                   font))
                                         (let ((v (resolve doc width)))
                                           (and (realp v) v))))
                         (incf i 2))
                        ((and (realp first) (realp next)
                              (< (+ i 2) (length w))
                              (realp (aref w (+ i 2))))
                         (loop :for c :from (round first)
                                 :to (min (round next)
                                          (+ (round first) 70000))
                               :do (setf (gethash c (pdf-font-width-table
                                                     font))
                                         (aref w (+ i 2))))
                         (incf i 3))
                        (t (incf i))))))))

(defun load-cid-vertical (doc cid font)
  "Read DW2 and W2 of the CIDFont dictionary CID into FONT."
  (let ((dw2 (ref-array doc cid :|DW2|)))
    (when (and dw2 (= (length dw2) 2) (every #'realp dw2))
      (setf (pdf-font-dw2 font) (list (aref dw2 0) (aref dw2 1)))))
  (let ((w (ref-array doc cid :|W2|)) (i 0))
    (when w
      (loop :while (< i (length w))
            :do (let ((first (aref w i))
                      (next (and (< (1+ i) (length w)) (aref w (1+ i)))))
                  (cond ((and (realp first) (simple-vector-p next))
                         (loop :for k :from 0 :by 3
                               :while (< (+ k 2) (length next))
                               :do (setf (gethash (+ (round first) (/ k 3))
                                                  (pdf-font-w2-table font))
                                         (list (aref next k)
                                               (aref next (+ k 1))
                                               (aref next (+ k 2)))))
                         (incf i 2))
                        ((and (realp first) (realp next)
                              (< (+ i 4) (length w)))
                         (loop :for c :from (round first)
                                 :to (min (round next)
                                          (+ (round first) 70000))
                               :do (setf (gethash c (pdf-font-w2-table font))
                                         (list (aref w (+ i 2))
                                               (aref w (+ i 3))
                                               (aref w (+ i 4)))))
                         (incf i 5))
                        (t (incf i))))))))

(defun font-vertical-metrics (font code bytes)
  "Return the vertical advance, which is negative, and the x and y of the
position vector of the glyph of CODE of BYTES bytes in the composite FONT,
in em: the glyph origin of vertical writing lies that far from the
horizontal one."
  (let* ((cid (cmap-cid (pdf-font-cmap font) bytes code))
         (entry (gethash cid (pdf-font-w2-table font))))
    (if entry
        (values (/ (first entry) 1000d0) (/ (second entry) 1000d0)
                (/ (third entry) 1000d0))
        (values (/ (second (pdf-font-dw2 font)) 1000d0)
                (/ (font-width font code bytes) 2)
                (/ (first (pdf-font-dw2 font)) 1000d0)))))

(defun load-composite-font (doc dict font)
  "Fill FONT from the Type 0 font DICT."
  (let* ((descendants (ref-array doc dict :|DescendantFonts|))
         (cid (and descendants (plusp (length descendants))
                   (aref descendants 0)))
         (encoding (ref doc dict :|Encoding|)))
    (let ((cmap
            (cond
              ((pdf-stream-p encoding)
               (let* ((dict (pdf-stream-dict encoding))
                      (use (ref doc dict :|UseCMap|))
                      (parent (cond ((symbolp use)
                                     (and use (predefined-cmap
                                               (name-string use))))
                                    ((pdf-stream-p use)
                                     (ignore-errors
                                      (parse-cmap (stream-data doc use)))))))
                 (let ((cmap (or (ignore-errors
                                  (parse-cmap (stream-data doc encoding)
                                              parent))
                                 (identity-cmap))))
                   (when (eql 1 (ref-number doc dict :|WMode| 0))
                     (setf (cmap-vertical cmap) t))
                   cmap)))
              ((and encoding (symbolp encoding))
               (or (predefined-cmap (name-string encoding))
                   (identity-cmap (and (search "-V" (name-string encoding))
                                       t))))
              (t (identity-cmap)))))
      (setf (pdf-font-cmap font) cmap
            (pdf-font-vertical-p font)
            (and (or (cmap-vertical cmap)
                     (and (symbolp encoding) encoding
                          (let ((n (name-string encoding)))
                            (and (> (length n) 2)
                                 (string= "-V" (subseq n (- (length n) 2)))))))
                 t)))
    (when (pdf-dict-p cid)
      (let* ((descriptor (ref doc cid :|FontDescriptor|))
             (program (embedded-program doc descriptor))
             (map (ref doc cid :|CIDToGIDMap|)))
        (load-cid-widths doc cid font)
        (load-cid-vertical doc cid font)
        (setf (pdf-font-program font) program)
        (when (pdf-stream-p map)
          (setf (pdf-font-cid-gid font)
                (ignore-errors (stream-data doc map))))
        (setf (pdf-font-cid-p font)
              (and program (program-cff program)
                   (cff-cid-p (program-cff program))))))))

(defun cid-glyph (font cid)
  "Return the glyph of the composite FONT for CID, or NIL."
  (let ((program (pdf-font-program font)))
    (when program
      (let ((gid
              (cond ((pdf-font-cid-gid font)
                     (let ((map (pdf-font-cid-gid font)))
                       (and (< (1+ (* 2 cid)) (length map))
                            (+ (ash (aref map (* 2 cid)) 8)
                               (aref map (1+ (* 2 cid)))))))
                    ((and (program-cff program) (pdf-font-cid-p font))
                     (cff-cid-glyph (program-cff program) cid))
                    (t cid))))
        (and gid (plusp gid) gid)))))

;;; Type 3

(defun load-type3-font (doc dict font)
  "Fill FONT from the Type 3 font DICT."
  (let ((matrix (ref-array doc dict :|FontMatrix|)))
    (setf (pdf-font-matrix font)
          (if (and matrix (= (length matrix) 6) (every #'realp matrix))
              (map 'list (lambda (x) (float x 1d0)) matrix)
              (list 0.001d0 0d0 0d0 0.001d0 0d0 0d0))
          (pdf-font-char-procs font) (ref doc dict :|CharProcs|)
          (pdf-font-resources font) (ref doc dict :|Resources|)))
  (load-widths doc dict font nil)
  (let ((names (make-array 256 :initial-element nil)))
    (let ((encoding (ref doc dict :|Encoding|)))
      (cond ((symbolp encoding)
             (let ((base (encoding-named encoding)))
               (when base (replace names base))))
            ((pdf-dict-p encoding)
             (let ((base (encoding-named
                          (ref doc encoding :|BaseEncoding|))))
               (when base (replace names base)))
             (differences doc encoding names))))
    (setf (pdf-font-names font) names)))

;;; Loading

(defun load-pdf-font (doc dict)
  "Return the PDF-FONT for the font dictionary DICT of DOC."
  (let* ((subtype (ref doc dict :|Subtype|))
         (font (make-pdf-font
                :doc doc :dict dict
                :name (let ((n (ref doc dict :|BaseFont|)))
                        (if (symbolp n) (name-string n) "")))))
    (case subtype
      (:|Type0| (setf (pdf-font-kind font) :composite)
       (load-composite-font doc dict font))
      (:|Type3| (setf (pdf-font-kind font) :type3)
       (load-type3-font doc dict font))
      (t (setf (pdf-font-kind font) :simple)
       (load-simple-font doc dict font)))
    font))

;;; Using

(defun font-codes (font octets)
  "Split the string OCTETS into the codes of FONT. Return a list of
(CODE BYTES)."
  (if (eq (pdf-font-kind font) :composite)
      (cmap-decode (pdf-font-cmap font) octets)
      (map 'list (lambda (b) (list b 1)) octets)))

(defun font-width (font code bytes)
  "Return the width of CODE in FONT, of BYTES bytes, in em, that is in
units of the text space with a font size of one."
  (ecase (pdf-font-kind font)
    (:simple (/ (or (and (< -1 code 256) (aref (pdf-font-widths font) code))
                    (pdf-font-missing-width font))
                1000d0))
    (:type3 (* (or (and (< -1 code 256)
                        (aref (pdf-font-widths font) code))
                   0)
               (first (pdf-font-matrix font))))
    (:composite
     (let ((cid (cmap-cid (pdf-font-cmap font) bytes code)))
       (/ (or (gethash cid (pdf-font-width-table font))
              (pdf-font-default-width font))
          1000d0)))))

(defun font-outline (font code bytes)
  "Return the outline of CODE in FONT as a path, and the number that turns
its units into em, or NIL when there is nothing to draw."
  (let ((program (pdf-font-program font)))
    (when program
      (let ((gid (ecase (pdf-font-kind font)
                   (:simple (and (< -1 code 256)
                                 (aref (pdf-font-glyphs font) code)))
                   (:composite
                    (cid-glyph font (cmap-cid (pdf-font-cmap font) bytes
                                              code)))
                   (:type3 nil))))
        (let ((path (program-path program gid)))
          (and path (values path (/ 1d0 (program-units program)))))))))

(defun font-char-proc (font code)
  "Return the stream of the glyph of CODE in the Type 3 FONT, or NIL."
  (let ((name (and (< -1 code 256) (aref (pdf-font-names font) code)))
        (procs (pdf-font-char-procs font)))
    (and name (pdf-dict-p procs)
         (let ((s (ref (pdf-font-doc font) procs (intern name :keyword))))
           (and (pdf-stream-p s) s)))))

(defun font-char-resources (font)
  "Return the resources of the Type 3 FONT, or NIL."
  (let ((r (pdf-font-resources font)))
    (and (pdf-dict-p r) r)))

;;; The characters of the codes

(defun utf16-string (octets &optional (start 0) (end (length octets)))
  "Return the string that the UTF-16BE bytes of OCTETS from START to END
write; a lone surrogate is left out."
  (let ((out (make-string-output-stream)) (i start))
    (loop :while (< (1+ i) end)
          :do (let ((u (+ (* 256 (aref octets i)) (aref octets (1+ i)))))
                (incf i 2)
                (cond ((<= #xD800 u #xDBFF)
                       (when (< (1+ i) end)
                         (let ((l (+ (* 256 (aref octets i))
                                     (aref octets (1+ i)))))
                           (when (<= #xDC00 l #xDFFF)
                             (incf i 2)
                             (write-char
                              (code-char (+ #x10000
                                            (ash (- u #xD800) 10)
                                            (- l #xDC00)))
                              out)))))
                      ((<= #xDC00 u #xDFFF) nil)
                      (t (write-char (code-char u) out)))))
    (get-output-stream-string out)))

(defun offset-string (text k)
  "Return TEXT with its last character moved on by K code points."
  (let ((copy (copy-seq text)) (last (1- (length text))))
    (setf (char copy last)
          (code-char (min (1- char-code-limit)
                          (+ (char-code (char text last)) k))))
    copy))

(defun parse-tounicode (data)
  "Return the table that the ToUnicode CMap program DATA makes: a hash
table with the key (BYTES . CODE) of the code and its string for a value.
Ranges are put in as they are read, so that they cost one entry for each
code, up to 65536 of them for a range."
  (let ((lexer (make-lexer data)) (table (make-hash-table :test 'equal))
        (mode nil) (stack '()))
    (flet ((put (bytes code text)
             (setf (gethash (cons bytes code) table) text)))
      (loop
        (let ((object (handler-case (parse-object lexer)
                        (error () 'stop))))
          (cond
            ((eq object 'stop) (return))
            ((pdf-eof-p object)
             (when (>= (yogi/library/pdf-object:lexer-pos lexer)
                       (yogi/library/pdf-object:lexer-end lexer))
               (return)))
            ((pdf-operator-p object)
             (let ((op (symbol-name object)))
               (cond ((string= op "beginbfchar") (setf mode :char
                                                      stack '()))
                     ((string= op "beginbfrange") (setf mode :range
                                                       stack '()))
                     ((search "end" op) (setf mode nil stack '())))))
            ((and (eq mode :char)
                  (or (pdf-string-p object) (symbolp object)))
             (when (pdf-string-p object) (push object stack))
             (when (= (length stack) 2)
               (destructuring-bind (dst src) stack
                 (put (length src) (octets-integer src) (utf16-string dst)))
               (setf stack '())))
            ((eq mode :range)
             (when (or (pdf-string-p object) (simple-vector-p object))
               (push object stack))
             (when (= (length stack) 3)
               (destructuring-bind (dst high low) stack
                 (when (and (pdf-string-p low) (pdf-string-p high))
                   (let ((lo (octets-integer low))
                         (hi (min (octets-integer high)
                                  (+ (octets-integer low) 65535)))
                         (bytes (length low)))
                     (cond
                       ((pdf-string-p dst)
                        (let ((base (utf16-string dst)))
                          (when (plusp (length base))
                            (loop :for code :from lo :to hi
                                  :for k :from 0
                                  :do (put bytes code
                                           (offset-string base k))))))
                       ((simple-vector-p dst)
                        (loop :for code :from lo :to hi
                              :for item :across dst
                              :do (when (pdf-string-p item)
                                    (put bytes code
                                         (utf16-string item)))))))))
               (setf stack '())))
            (t nil)))))
    table))

(defun font-tounicode (font)
  "Return the ToUnicode table of FONT, read once, or NIL when it has none."
  (when (eq (pdf-font-tounicode font) :unloaded)
    (setf (pdf-font-tounicode font)
          (let* ((doc (pdf-font-doc font))
                 (stream (and doc (ref doc (pdf-font-dict font)
                                       :|ToUnicode|))))
            (and (pdf-stream-p stream)
                 (ignore-errors
                  (parse-tounicode (stream-data doc stream)))))))
  (pdf-font-tounicode font))

(defun unicode-encoding-p (font)
  "True when the Type 0 FONT has an encoding whose codes are Unicode."
  (let* ((doc (pdf-font-doc font))
         (encoding (and doc (ref doc (pdf-font-dict font) :|Encoding|))))
    (and (symbolp encoding) encoding
         (let ((n (name-string encoding)))
           (or (search "UCS2" n) (search "UTF16" n)))
         t)))

(defun font-unicode (font code bytes)
  "Return the string that CODE of BYTES bytes in FONT stands for, or NIL
when it is not known. The ToUnicode CMap is used when there is one; then
the names of the glyphs of a simple font, and the code itself in a
CMap that is of Unicode."
  (let ((table (font-tounicode font)))
    (or (and table (values (gethash (cons bytes code) table)))
        (case (pdf-font-kind font)
          ((:simple :type3)
           (let* ((names (pdf-font-names font))
                  (name (and names (< -1 code 256) (aref names code))))
             (and name
                  (let ((u (or (glyph-unicode name)
                               (zapf-dingbats-unicode name))))
                    (and u (string (code-char u)))))))
          (:composite
           (and (unicode-encoding-p font)
                (utf16-string (coerce (list (ldb (byte 8 8) code)
                                            (ldb (byte 8 0) code))
                                      '(vector (unsigned-byte 8))))))))))

(defun font-box (font)
  "Return the ascent and the descent of FONT in em, the descent being
negative: from the descriptor of the font, or 0.8 and -0.2."
  (when (eq (pdf-font-box font) :unloaded)
    (setf (pdf-font-box font)
          (let* ((doc (pdf-font-doc font)) (dict (pdf-font-dict font))
                 (cid (and (eq (pdf-font-kind font) :composite)
                           (let ((d (ref-array doc dict :|DescendantFonts|)))
                             (and d (plusp (length d))
                                  (let ((x (resolve doc (aref d 0))))
                                    (and (pdf-dict-p x) x))))))
                 (descriptor (ref doc (or cid dict) :|FontDescriptor|))
                 (ascent (and (pdf-dict-p descriptor)
                              (ref-number doc descriptor :|Ascent|)))
                 (descent (and (pdf-dict-p descriptor)
                               (ref-number doc descriptor :|Descent|))))
            (if (and ascent descent (plusp ascent) (minusp descent)
                     (< ascent 2000) (> descent -2000))
                (cons (/ ascent 1000d0) (/ descent 1000d0))
                (cons 0.8d0 -0.2d0)))))
  (values (car (pdf-font-box font)) (cdr (pdf-font-box font))))
