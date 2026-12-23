(defpackage :yogi/library/type1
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
                #:font-error)
  (:import-from :yogi/library/cff
                #:*standard-encoding*)
  (:export #:type1
           #:open-type1
           #:type1-units-per-em
           #:type1-font-name
           #:type1-has-glyph
           #:type1-glyph-names
           #:type1-glyph-path
           #:type1-advance
           #:type1-encoding-names)
  (:documentation "Type 1 font programs, the FontFile of a PDF: the clear
text with the font matrix and the encoding, the part that is encrypted with
eexec, in binary or in hex, and in it the subroutines and the charstrings,
each encrypted again. The charstrings are run to draw a path: hsbw and sbw,
the lines and curves, closepath, calls of subroutines, flex through the
other subroutines 0 to 3, div, and seac for accented letters. Hints are
skipped. The outlines are in units of the font with the y axis up. Nothing
here needs yogi or a window."))

(in-package :yogi/library/type1)

;;; Code:

(defstruct (type1 (:copier nil))
  "An open Type 1 font: its NAME, the MATRIX, the ENCODING as a vector of
names by code or :STANDARD, the SUBRS, the CHARSTRINGS by name, and a cache
of what the glyphs draw."
  (name nil)
  (matrix (list 0.001d0 0d0 0d0 0.001d0 0d0 0d0))
  (encoding :standard)
  (subrs (vector))
  (charstrings (make-hash-table :test 'equal))
  (names '())
  (cache (make-hash-table :test 'equal)))

(defun fail (message)
  "Signal a FONT-ERROR with MESSAGE."
  (error 'font-error :message message))

;;; Encryption

(defun decrypt (data start end key skip)
  "Return the bytes of DATA from START to END, decrypted with the KEY of
the Type 1 cipher, without the first SKIP of them."
  (let ((r key) (n (max 0 (- end start))))
    (let ((out (make-octets (max 0 (- n skip)))))
      (loop :for i :from 0 :below n
            :do (let* ((c (aref data (+ start i)))
                       (p (logand 255 (logxor c (ash r -8)))))
                  (setf r (logand #xFFFF (+ (* (+ c r) 52845) 22719)))
                  (when (>= i skip) (setf (aref out (- i skip)) p))))
      out)))

(defun hex-digit-p (byte)
  "True when BYTE is the code of a hex digit."
  (digit-char-p (code-char byte) 16))

(defun white-byte-p (byte)
  "True when BYTE is a white space character."
  (member byte '(0 9 10 12 13 32)))

(defun unhex (data start)
  "Return the bytes that the hex digits of DATA from START write, with the
white space left out."
  (let ((out (make-octets (ceiling (- (length data) start) 2))) (n 0) (hi nil))
    (loop :for i :from start :below (length data)
          :do (let ((b (aref data i)))
                (cond ((hex-digit-p b)
                       (let ((d (digit-char-p (code-char b) 16)))
                         (if hi
                             (progn (setf (aref out n) (+ (* hi 16) d))
                                    (incf n) (setf hi nil))
                             (setf hi d))))
                      ((white-byte-p b) nil)
                      (t (return)))))
    (subseq out 0 n)))

(defun join-pfb (data)
  "Return the bytes of the PFB file DATA as one string of segments of text
and binary, with the headers taken out, and the place where the binary
part begins."
  (let ((at 0) (out '()) (binary nil) (total 0))
    (loop :while (and (< (+ at 6) (length data)) (= (aref data at) 128))
          :do (let ((kind (aref data (1+ at)))
                    (size (logior (aref data (+ at 2))
                                  (ash (aref data (+ at 3)) 8)
                                  (ash (aref data (+ at 4)) 16)
                                  (ash (aref data (+ at 5)) 24))))
                (when (= kind 3) (return))
                (when (and (= kind 2) (not binary)) (setf binary total))
                (push (subseq data (+ at 6) (min (length data)
                                                 (+ at 6 size)))
                      out)
                (incf total size)
                (incf at (+ 6 size))))
    (let ((joined (make-octets total)) (p 0))
      (dolist (piece (nreverse out))
        (replace joined piece :start1 p)
        (incf p (length piece)))
      (values joined binary))))

;;; Reading the text

(defun search-octets (needle data &optional (start 0))
  "Return where the string NEEDLE first is in DATA at or after START."
  (let ((n (length needle)))
    (loop :for i :from start :to (- (length data) n)
          :do (when (loop :for k :below n
                          :always (= (aref data (+ i k))
                                     (char-code (char needle k))))
                (return i)))))

(defun token-at (data at)
  "Read the token that starts at or after AT in DATA: skip white space,
then take the bytes up to white space or a delimiter that is not a slash.
Return the token as a string, and the place after it, or NIL at the end."
  (let ((n (length data)))
    (loop :while (and (< at n) (white-byte-p (aref data at))) :do (incf at))
    (when (< at n)
      (let ((start at))
        (incf at)
        (unless (member (aref data start) '(91 93 123 125 40 41 60 62))
          (loop :while (and (< at n)
                            (not (white-byte-p (aref data at)))
                            (not (member (aref data at)
                                         '(47 91 93 123 125 40 41 60 62))))
                :do (incf at)))
        (values (map 'string #'code-char (subseq data start at)) at)))))

(defun parse-number-token (token)
  "Return the number that TOKEN writes, or NIL."
  (and token
       (let ((*read-default-float-format* 'double-float))
         (ignore-errors
          (let ((v (let ((*read-eval* nil)) (read-from-string token))))
            (and (realp v) v))))))

(defun read-clear-text (font text)
  "Read the name, the matrix and the encoding of FONT from the clear TEXT."
  (let ((at (search-octets "/FontName" text)))
    (when at
      (let ((token (token-at text (+ at 9))))
        (when (and token (> (length token) 1) (char= (char token 0) #\/))
          (setf (type1-name font) (subseq token 1))))))
  (let ((at (search-octets "/FontMatrix" text)))
    (when at
      (let ((numbers '()) (p (+ at 11)))
        (loop
          (multiple-value-bind (token next) (token-at text p)
            (unless token (return))
            (setf p next)
            (cond ((string= token "[") nil)
                  ((string= token "]") (return))
                  ((string= token "{") nil)
                  ((string= token "}") (return))
                  (t (let ((v (parse-number-token token)))
                       (if v (push (float v 1d0) numbers) (return)))))))
        (when (= (length numbers) 6)
          (setf (type1-matrix font) (nreverse numbers))))))
  (let ((at (search-octets "/Encoding" text)))
    (when at
      (multiple-value-bind (token p) (token-at text (+ at 9))
        (if (and token (string= token "StandardEncoding"))
            (setf (type1-encoding font) :standard)
            (let ((names (make-array 256 :initial-element nil)))
              (loop
                (multiple-value-bind (tk next) (token-at text p)
                  (unless tk (return))
                  (setf p next)
                  (cond
                    ((string= tk "dup")
                     (multiple-value-bind (code n1) (token-at text p)
                       (multiple-value-bind (name n2) (token-at text n1)
                         (let ((c (parse-number-token code)))
                           (when (and (integerp c) (< -1 c 256)
                                      name (plusp (length name))
                                      (char= (char name 0) #\/))
                             (setf (aref names c) (subseq name 1)))
                           (setf p n2)))))
                    ((or (string= tk "def") (string= tk "readonly"))
                     (return)))))
              (setf (type1-encoding font) names)))))))

;;; Reading the private part

(defun read-binary-string (data at length)
  "Return the LENGTH bytes of DATA after one separator at AT, and the place
after them."
  (let ((start (1+ at)))
    (when (> (+ start length) (length data)) (fail "string past the end"))
    (values (subseq data start (+ start length)) (+ start length))))

(defun read-private (font data)
  "Read the subroutines and the charstrings from the decrypted DATA."
  (let* ((len-iv (let ((at (search-octets "/lenIV" data)))
                   (or (and at (let ((v (parse-number-token
                                         (token-at data (+ at 6)))))
                                 (and (integerp v) v)))
                       4)))
         (subrs-at (search-octets "/Subrs" data))
         (chars-at (search-octets "/CharStrings" data)))
    (unless chars-at (fail "no CharStrings"))
    (flet ((unlock (bytes)
             (if (minusp len-iv)
                 bytes
                 (decrypt bytes 0 (length bytes) 4330 len-iv))))
      (when subrs-at
        (let* ((count (or (parse-number-token (token-at data (+ subrs-at 6)))
                          0))
               (subrs (make-array (if (integerp count) count 0)
                                  :initial-element nil))
               (p (+ subrs-at 6)))
          (loop
            (multiple-value-bind (tk next) (token-at data p)
              (unless tk (return))
              (setf p next)
              (cond
                ((string= tk "/CharStrings") (return))
                ((string= tk "dup")
                 (multiple-value-bind (i n1) (token-at data p)
                   (multiple-value-bind (len n2) (token-at data n1)
                     (multiple-value-bind (rd n3) (token-at data n2)
                       (declare (ignore rd))
                       (let ((index (parse-number-token i))
                             (size (parse-number-token len)))
                         (when (and (integerp index) (integerp size)
                                    (< -1 index (length subrs)))
                           (multiple-value-bind (bytes after)
                               (read-binary-string data n3 size)
                             (setf (aref subrs index) (unlock bytes)
                                   p after)))))))))))
          (setf (type1-subrs font) subrs)))
      (let ((p (+ chars-at 12)))
        (loop
          (multiple-value-bind (tk next) (token-at data p)
            (unless tk (return))
            (setf p next)
            (cond
              ((and (plusp (length tk)) (char= (char tk 0) #\/))
               (multiple-value-bind (len n1) (token-at data p)
                 (let ((size (parse-number-token len)))
                   (when (integerp size)
                     (multiple-value-bind (rd n2) (token-at data n1)
                       (declare (ignore rd))
                       (multiple-value-bind (bytes after)
                           (read-binary-string data n2 size)
                         (let ((name (subseq tk 1)))
                           (setf (gethash name (type1-charstrings font))
                                 (unlock bytes))
                           (push name (type1-names font)))
                         (setf p after)))))))
              ((string= tk "end") (return)))))
        (setf (type1-names font) (nreverse (type1-names font)))))))

(defun open-type1 (data)
  "Open the Type 1 program in DATA, the bytes of the FontFile of a PDF or
of a PFB file. Signal FONT-ERROR when it is not one."
  (unless (typep data 'octets) (fail "not bytes"))
  (multiple-value-bind (all binary)
      (if (and (plusp (length data)) (= (aref data 0) 128))
          (join-pfb data)
          (values data nil))
    (let* ((exec (search-octets "eexec" all))
           (font (make-type1)))
      (unless exec (fail "no eexec"))
      (read-clear-text font (subseq all 0 exec))
      (let* ((start (or binary
                        (let ((p (+ exec 5)))
                          (loop :while (and (< p (length all))
                                            (white-byte-p (aref all p)))
                                :do (incf p))
                          p)))
             (hex (and (<= (+ start 4) (length all))
                       (loop :for i :from start :below (+ start 4)
                             :always (hex-digit-p (aref all i)))))
             (cipher (if hex (unhex all start) (subseq all start))))
        (read-private font (decrypt cipher 0 (length cipher) 55665 4)))
      font)))

;;; Charstrings

(defun type1-has-glyph (font name)
  "True when FONT has a glyph that is called NAME."
  (and (gethash name (type1-charstrings font)) t))

(defun type1-glyph-names (font)
  "Return the names of the glyphs of FONT, in the order of the file."
  (type1-names font))

(defun type1-units-per-em (font)
  "Return the units to the em of FONT, from its matrix."
  (let ((a (first (type1-matrix font))))
    (if (plusp a) (max 16 (round (/ 1d0 a))) 1000)))

(defun type1-font-name (font)
  "Return the name of FONT, or NIL."
  (type1-name font))

(defun type1-encoding-name (font code)
  "Return the name that the encoding of FONT gives CODE, or NIL."
  (and (< -1 code 256)
       (if (eq (type1-encoding font) :standard)
           (aref *standard-encoding* code)
           (aref (type1-encoding font) code))))

(defun run-charstring (font name path ox oy depth)
  "Run the charstring NAME of FONT drawing on PATH moved by OX and OY.
Return the width, and the left side bearing."
  (let* ((code (gethash name (type1-charstrings font)))
         (subrs (type1-subrs font))
         (stack (make-array 64 :initial-element 0d0)) (sp 0)
         (ps '()) (x 0d0) (y 0d0) (width 0d0) (sbx 0d0)
         (open nil) (flex nil) (flex-points '()) (flex-start nil)
         (steps 0))
    (declare (type fixnum sp steps) (type double-float x y))
    (unless code (return-from run-charstring (values 0d0 0d0)))
    (labels ((push-value (v)
               (when (< sp 64)
                 (setf (aref stack sp) (float v 1d0))
                 (incf sp)))
             (pop-value ()
               (if (plusp sp) (aref stack (decf sp)) 0d0))
             (arg (i) (aref stack i))
             (clear () (setf sp 0))
             (start-point ()
               (unless open
                 (path-move-to path (+ x ox) (+ y oy))
                 (setf open t)))
             (move (dx dy)
               (incf x dx) (incf y dy)
               (if flex
                   (push (cons x y) flex-points)
                   (progn (when open (path-close path))
                          (setf open nil))))
             (line (dx dy)
               (start-point)
               (incf x dx) (incf y dy)
               (path-line-to path (+ x ox) (+ y oy)))
             (curve (a b c d e f)
               (start-point)
               (let* ((x1 (+ x a)) (y1 (+ y b))
                      (x2 (+ x1 c)) (y2 (+ y1 d))
                      (x3 (+ x2 e)) (y3 (+ y2 f)))
                 (path-curve-to path (+ x1 ox) (+ y1 oy) (+ x2 ox)
                                (+ y2 oy) (+ x3 ox) (+ y3 oy))
                 (setf x x3 y y3)))
             (finish-flex (fx fy)
               (let ((pts (reverse flex-points)))
                 (setf flex nil flex-points '())
                 (when (= (length pts) 7)
                   (unless open
                     (path-move-to path (+ (car flex-start) ox)
                                   (+ (cdr flex-start) oy))
                     (setf open t))
                   (flet ((pt (i) (nth i pts)))
                     (path-curve-to path
                                    (+ (car (pt 1)) ox) (+ (cdr (pt 1)) oy)
                                    (+ (car (pt 2)) ox) (+ (cdr (pt 2)) oy)
                                    (+ (car (pt 3)) ox) (+ (cdr (pt 3)) oy))
                     (path-curve-to path
                                    (+ (car (pt 4)) ox) (+ (cdr (pt 4)) oy)
                                    (+ (car (pt 5)) ox) (+ (cdr (pt 5)) oy)
                                    (+ (car (pt 6)) ox) (+ (cdr (pt 6)) oy))
                     (setf x (car (pt 6)) y (cdr (pt 6)))))
                 (setf ps (list fx fy))))
             (seac (asb adx ady bchar achar)
               (when open (path-close path) (setf open nil))
               (when (< depth 2)
                 (let ((base (and (< -1 bchar 256)
                                  (aref *standard-encoding* bchar)))
                       (accent (and (< -1 achar 256)
                                    (aref *standard-encoding* achar))))
                   (when base
                     (run-charstring font base path ox oy (1+ depth)))
                   (when accent
                     (run-charstring font accent path
                                     (+ ox (- (+ sbx adx) asb))
                                     (+ oy ady) (1+ depth))))))
             (run (bytes level)
               (let ((at 0) (end (length bytes)))
                 (loop :while (< at end)
                       :do (let ((b (aref bytes at)))
                             (incf at)
                             (when (> (incf steps) 100000)
                               (throw 'done nil))
                             (cond
                               ((>= b 32)
                                (cond ((<= b 246) (push-value (- b 139)))
                                      ((<= b 250)
                                       (push-value
                                        (+ (* (- b 247) 256)
                                           (aref bytes at) 108))
                                       (incf at))
                                      ((<= b 254)
                                       (push-value
                                        (- (+ (* (- b 251) 256)
                                              (aref bytes at) 108)))
                                       (incf at))
                                      (t (let ((v (logior
                                                   (ash (aref bytes at) 24)
                                                   (ash (aref bytes
                                                              (+ at 1)) 16)
                                                   (ash (aref bytes
                                                              (+ at 2)) 8)
                                                   (aref bytes (+ at 3)))))
                                           (push-value
                                            (if (>= v #x80000000)
                                                (- v #x100000000)
                                                v))
                                           (incf at 4)))))
                               (t
                                (case b
                                  ((1 3) (clear))
                                  (4 (move 0d0 (arg 0)) (clear))
                                  (5 (line (arg 0) (arg 1)) (clear))
                                  (6 (line (arg 0) 0d0) (clear))
                                  (7 (line 0d0 (arg 0)) (clear))
                                  (8 (curve (arg 0) (arg 1) (arg 2)
                                            (arg 3) (arg 4) (arg 5))
                                   (clear))
                                  (9 (when open (path-close path)
                                       (setf open nil))
                                   (clear))
                                  (10 (when (and (plusp sp) (< level 12))
                                        (let ((i (round (pop-value))))
                                          (when (and (< -1 i (length subrs))
                                                     (aref subrs i))
                                            (run (aref subrs i)
                                                 (1+ level))))))
                                  (11 (return))
                                  (13 (setf sbx (arg 0) width (arg 1)
                                            x (arg 0) y 0d0)
                                   (clear))
                                  (14 (when open (path-close path)
                                        (setf open nil))
                                   (throw 'done nil))
                                  (21 (move (arg 0) (arg 1)) (clear))
                                  (22 (move (arg 0) 0d0) (clear))
                                  (30 (curve 0d0 (arg 0) (arg 1) (arg 2)
                                             (arg 3) 0d0)
                                   (clear))
                                  (31 (curve (arg 0) 0d0 (arg 1) (arg 2)
                                             0d0 (arg 3))
                                   (clear))
                                  (12
                                   (let ((e (aref bytes at)))
                                     (incf at)
                                     (case e
                                       ((0 1 2) (clear))
                                       (6 (seac (arg 0) (arg 1) (arg 2)
                                                (round (arg 3))
                                                (round (arg 4)))
                                        (clear)
                                        (throw 'done nil))
                                       (7 (setf sbx (arg 0) width (arg 2)
                                                x (arg 0) y (arg 1))
                                        (clear))
                                       (12 (let ((d (pop-value))
                                                 (n (pop-value)))
                                             (push-value
                                              (if (zerop d) 0d0
                                                  (/ n d)))))
                                       (16 (let* ((number (round
                                                           (pop-value)))
                                                  (count (round
                                                          (pop-value)))
                                                  (args (loop :repeat count
                                                              :collect
                                                              (pop-value))))
                                             (case number
                                               (1 (setf flex t
                                                        flex-start (cons x y)
                                                        flex-points '()))
                                               (2 nil)
                                               (0 (finish-flex
                                                   (second args)
                                                   (first args)))
                                               (t (setf ps args)))))
                                       (17 (push-value
                                            (if ps (pop ps) 0d0)))
                                       (33 (setf x (arg 0) y (arg 1))
                                        (clear))
                                       (t (clear)))))
                                  (t (clear))))))))))
      (catch 'done (run code 0))
      (when open (path-close path))
      (values width sbx))))

(defun glyph-entry (font name)
  "Return (PATH . WIDTH) of the glyph NAME of FONT, made once."
  (multiple-value-bind (entry found) (gethash name (type1-cache font))
    (if found
        entry
        (setf (gethash name (type1-cache font))
              (let ((path (make-path)) (width 0d0))
                (handler-case
                    (setf width (run-charstring font name path 0d0 0d0 0))
                  (error () nil))
                (cons path width))))))

(defun type1-glyph-path (font name)
  "Return the outline of the glyph NAME of FONT as a path in font units,
y up. It is kept and must not be changed."
  (car (glyph-entry font name)))

(defun type1-advance (font name)
  "Return the advance of the glyph NAME of FONT in font units."
  (cdr (glyph-entry font name)))

(defun type1-encoding-names (font)
  "Return the built in encoding of FONT as a vector of 256 names or NIL."
  (let ((names (make-array 256 :initial-element nil)))
    (dotimes (code 256 names)
      (setf (aref names code) (type1-encoding-name font code)))))
