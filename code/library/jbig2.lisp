(defpackage :yogi/library/jbig2
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:import-from :yogi/library/ccitt
                #:decode-ccitt)
  (:import-from :yogi/library/mq
                #:make-mq
                #:mq-decode
                #:mq-position
                #:make-contexts)
  (:export #:decode-jbig2
           #:jbig2-error)
  (:documentation "A JBIG2 decoder, the JBIG2Decode filter of PDF. It reads
the segments of the embedded form, and of a file when there is a header:
generic regions, arithmetic or MMR, with the four templates, adaptive
pixels and typical prediction; refinement regions; symbol dictionaries and
text regions, arithmetic or Huffman coded, with refinement and aggregates,
all corners and transposed; pattern dictionaries and halftone regions; the
custom and the standard Huffman tables; stripes, and pages of unknown
height. The page comes back as one bit to a pixel the way the filter of
PDF has it, black as 0. Nothing here needs yogi or a window."))

(in-package :yogi/library/jbig2)

;;; Code:

(define-condition jbig2-error (error)
  ((message :initarg :message :reader jbig2-error-message))
  (:report (lambda (condition stream)
             (format stream "JBIG2: ~A" (jbig2-error-message condition))))
  (:documentation "Data that is not JBIG2 that can be read here."))

(defun fail (control &rest arguments)
  "Signal a JBIG2-ERROR with the message made by CONTROL and ARGUMENTS."
  (error 'jbig2-error :message (apply #'format nil control arguments)))

(deftype pixels ()
  "The pixels of a bitmap, one byte for each, 0 or 1."
  '(simple-array (unsigned-byte 8) (*)))

;;; Bytes

(defun u8 (data pos)
  "Return the byte of DATA at POS, or fail when it is not there."
  (if (< -1 pos (length data))
      (aref data pos)
      (fail "data ends early")))

(defun u16 (data pos)
  "Return the big endian 16 bit number of DATA at POS."
  (logior (ash (u8 data pos) 8) (u8 data (+ pos 1))))

(defun u32 (data pos)
  "Return the big endian 32 bit number of DATA at POS."
  (logior (ash (u16 data pos) 16) (u16 data (+ pos 2))))

(defun s8 (data pos)
  "Return the signed byte of DATA at POS."
  (let ((v (u8 data pos))) (if (> v 127) (- v 256) v)))

(defun s32 (data pos)
  "Return the signed 32 bit number of DATA at POS."
  (let ((v (u32 data pos))) (if (> v #x7FFFFFFF) (- v #x100000000) v)))

;;; Bitmaps

(defstruct (bm (:constructor %make-bm))
  "A bitmap: WIDTH and HEIGHT, and DATA, a row at a time."
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (data (make-octets 0) :type pixels))

(defun make-bm (width height &optional (fill 0))
  "Return a bitmap of WIDTH by HEIGHT with every pixel FILL."
  (when (or (< width 0) (< height 0) (> (* width height) 150000000))
    (fail "bitmap of ~D by ~D" width height))
  (%make-bm :width width :height height
            :data (make-array (* width height)
                              :element-type '(unsigned-byte 8)
                              :initial-element fill)))

(declaim (inline bm-ref))
(defun bm-ref (bm x y)
  "Return the pixel of BM at X, Y, 0 outside of it."
  (declare (type bm bm) (type fixnum x y) (optimize speed (safety 0)))
  (if (and (< -1 x (bm-width bm)) (< -1 y (bm-height bm)))
      (aref (bm-data bm) (+ x (* y (bm-width bm))))
      0))

(defun bm-set (bm x y value)
  "Put VALUE into the pixel of BM at X, Y."
  (declare (type bm bm) (type fixnum x y value)
           (optimize speed (safety 0)))
  (when (and (< -1 x (bm-width bm)) (< -1 y (bm-height bm)))
    (setf (aref (bm-data bm) (+ x (* y (bm-width bm)))) value)))

(defun combine (op old new)
  "Return the pixel that the operator OP makes of OLD and NEW: 0 or, 1
and, 2 exclusive or, 3 equivalence, 4 replace."
  (declare (type fixnum op old new))
  (ecase op
    (0 (logior old new))
    (1 (logand old new))
    (2 (logxor old new))
    (3 (- 1 (logxor old new)))
    (4 new)))

(defun compose (dst src x y op)
  "Combine the bitmap SRC into DST with its corner at X, Y, with the
operator OP of COMBINE, and cut it where DST ends."
  (declare (type bm dst src) (type fixnum x y op)
           (optimize speed (safety 0)))
  (let ((dw (bm-width dst)) (dh (bm-height dst))
        (sw (bm-width src)) (sh (bm-height src))
        (dd (bm-data dst)) (sd (bm-data src)))
    (loop :for sy :of-type fixnum :from (max 0 (- y)) :below sh
          :for ty :of-type fixnum = (+ y sy)
          :while (< ty dh)
          :do (loop :for sx :of-type fixnum :from (max 0 (- x))
                      :below sw
                    :for tx :of-type fixnum = (+ x sx)
                    :while (< tx dw)
                    :do (let ((at (+ tx (* ty dw))))
                          (declare (type fixnum at))
                          (setf (aref dd at)
                                (combine op (aref dd at)
                                         (aref sd (+ sx (* sy sw))))))))))

(defun bm-sub (bm x y w h)
  "Return the bitmap of the W by H pixels of BM from X, Y."
  (let ((out (make-bm w h)))
    (dotimes (j h)
      (dotimes (i w)
        (bm-set out i j (bm-ref bm (+ x i) (+ y j)))))
    out))

(defun bm-from-rows (rows width height)
  "Return the bitmap that the packed ROWS, a bit to a pixel with each row
on a byte, with 1 as black, make, of WIDTH by HEIGHT."
  (let ((out (make-bm width height))
        (stride (ceiling width 8)))
    (dotimes (j height)
      (dotimes (i width)
        (let ((at (+ (ash i -3) (* j stride))))
          (when (< at (length rows))
            (setf (aref (bm-data out) (+ i (* j width)))
                  (logand 1 (ash (aref rows at)
                                 (- (- 7 (logand i 7))))))))))
    out))

(defun mmr-bitmap (data start end width height)
  "Decode the MMR coded bytes of DATA from START up to END into a bitmap of
WIDTH by HEIGHT. Return it and the index after the bytes that it took."
  (multiple-value-bind (rows read used)
      (decode-ccitt (subseq data start end) :k -1 :columns width
                                              :rows height
                                              :black-is-1 t)
    (declare (ignore read))
    (values (bm-from-rows rows width height) (+ start used))))

;;; Bits

(defstruct (br (:constructor make-br (data pos end)))
  "A reader of bits, most significant first: DATA, the byte POS and the
bit number BIT within it, and the END of the bytes."
  (data nil :type octets)
  (pos 0 :type fixnum)
  (bit 0 :type fixnum)
  (end 0 :type fixnum))

(defun br-bits (br n)
  "Read N bits from BR as a number."
  (let ((v 0))
    (dotimes (i n v)
      (when (>= (br-pos br) (br-end br)) (fail "data ends early"))
      (setf v (logior (ash v 1)
                      (logand 1 (ash (aref (br-data br) (br-pos br))
                                     (- (- 7 (br-bit br)))))))
      (when (= 8 (incf (br-bit br)))
        (setf (br-bit br) 0)
        (incf (br-pos br))))))

(defun br-align (br)
  "Move BR on to the next byte unless it is on the start of one."
  (when (/= 0 (br-bit br))
    (setf (br-bit br) 0)
    (incf (br-pos br))))

;;; Huffman tables

(defstruct (htable (:constructor %make-htable))
  "A Huffman table: MAP gives the line for a code of a length, and LONGEST
is the longest code."
  (map (make-hash-table) :type hash-table)
  (longest 0 :type fixnum))

(defstruct (hline (:constructor make-hline (length range low kind)))
  "A line of a table: the LENGTH of the code, the bits of the RANGE, the
LOW end, and the KIND, :NORMAL, :LOWER, :UPPER or :OOB."
  length range low kind)

(defun assign-codes (lengths)
  "Return the codes of the LENGTHS, a list of the lengths of the codes in
order, as B.3 of the standard has them: a list of codes, with NIL for a
length of 0."
  (let* ((longest (reduce #'max lengths :initial-value 0))
         (counts (make-array (+ longest 2) :initial-element 0))
         (first 0) (next (make-array (+ longest 2) :initial-element 0)))
    (dolist (l lengths) (when (plusp l) (incf (aref counts l))))
    (loop :for len :from 1 :to longest
          :do (setf first (* 2 (+ first (aref counts (1- len)))))
              (setf (aref next len) first))
    (mapcar (lambda (l)
              (when (plusp l)
                (prog1 (aref next l) (incf (aref next l)))))
            lengths)))

(defun make-htable (lines)
  "Return the table of the list of LINES, each (length range low kind)."
  (let* ((hlines (mapcar (lambda (l) (apply #'make-hline l)) lines))
         (codes (assign-codes (mapcar #'hline-length hlines)))
         (table (%make-htable)))
    (loop :for line :in hlines :for code :in codes
          :when code
            :do (setf (gethash (logior (ash 1 (hline-length line)) code)
                               (htable-map table))
                      line)
                (setf (htable-longest table)
                      (max (htable-longest table) (hline-length line))))
    table))

(defun huff-decode (br table)
  "Read a number from BR with the Huffman TABLE, or :OOB."
  (let ((code 0))
    (loop :for len :from 1 :to (htable-longest table)
          :do (setf code (logior (ash code 1) (br-bits br 1)))
              (let ((line (gethash (logior (ash 1 len) code)
                                   (htable-map table))))
                (when line
                  (return-from huff-decode
                    (ecase (hline-kind line)
                      (:normal (+ (hline-low line)
                                  (br-bits br (hline-range line))))
                      (:lower (- (hline-low line) (br-bits br 32)))
                      (:upper (+ (hline-low line) (br-bits br 32)))
                      (:oob :oob))))))
    (fail "bad Huffman code")))

(defparameter *standard-lines*
  #(((1 4 0 :normal) (2 8 16 :normal) (3 16 272 :normal) (0 32 -1 :lower)
     (3 32 65808 :upper))
    ((1 0 0 :normal) (2 0 1 :normal) (3 0 2 :normal) (4 3 3 :normal)
     (5 6 11 :normal) (0 32 -1 :lower) (6 32 75 :upper) (6 0 0 :oob))
    ((8 8 -256 :normal) (1 0 0 :normal) (2 0 1 :normal) (3 0 2 :normal)
     (4 3 3 :normal) (5 6 11 :normal) (8 32 -257 :lower) (7 32 75 :upper)
     (6 0 0 :oob))
    ((1 0 1 :normal) (2 0 2 :normal) (3 0 3 :normal) (4 3 4 :normal)
     (5 6 12 :normal) (0 32 -1 :lower) (5 32 76 :upper))
    ((7 8 -255 :normal) (1 0 1 :normal) (2 0 2 :normal) (3 0 3 :normal)
     (4 3 4 :normal) (5 6 12 :normal) (7 32 -256 :lower) (6 32 76 :upper))
    ((5 10 -2048 :normal) (4 9 -1024 :normal) (4 8 -512 :normal)
     (4 7 -256 :normal) (5 6 -128 :normal) (5 5 -64 :normal)
     (4 5 -32 :normal) (2 7 0 :normal) (3 7 128 :normal) (3 8 256 :normal)
     (4 9 512 :normal) (4 10 1024 :normal) (6 32 -2049 :lower)
     (6 32 2048 :upper))
    ((4 9 -1024 :normal) (3 8 -512 :normal) (4 7 -256 :normal)
     (5 6 -128 :normal) (5 5 -64 :normal) (4 5 -32 :normal) (4 5 0 :normal)
     (5 5 32 :normal) (5 6 64 :normal) (4 7 128 :normal) (3 8 256 :normal)
     (3 9 512 :normal) (3 10 1024 :normal) (5 32 -1025 :lower)
     (5 32 2048 :upper))
    ((8 3 -15 :normal) (9 1 -7 :normal) (8 1 -5 :normal) (9 0 -3 :normal)
     (7 0 -2 :normal) (4 0 -1 :normal) (2 1 0 :normal) (5 0 2 :normal)
     (6 0 3 :normal) (3 4 4 :normal) (6 1 20 :normal) (4 4 22 :normal)
     (4 5 38 :normal) (5 6 70 :normal) (5 7 134 :normal) (6 7 262 :normal)
     (7 8 390 :normal) (6 10 646 :normal) (9 32 -16 :lower)
     (9 32 1670 :upper) (2 0 0 :oob))
    ((8 4 -31 :normal) (9 2 -15 :normal) (8 2 -11 :normal) (9 1 -7 :normal)
     (7 1 -5 :normal) (4 1 -3 :normal) (3 1 -1 :normal) (3 1 1 :normal)
     (5 1 3 :normal) (6 1 5 :normal) (3 5 7 :normal) (6 2 39 :normal)
     (4 5 43 :normal) (4 6 75 :normal) (5 7 139 :normal) (5 8 267 :normal)
     (6 8 523 :normal) (7 9 779 :normal) (6 11 1291 :normal)
     (9 32 -32 :lower) (9 32 3339 :upper) (2 0 0 :oob))
    ((7 4 -21 :normal) (8 0 -5 :normal) (7 0 -4 :normal) (5 0 -3 :normal)
     (2 2 -2 :normal) (5 0 2 :normal) (6 0 3 :normal) (7 0 4 :normal)
     (8 0 5 :normal) (2 6 6 :normal) (5 5 70 :normal) (6 5 102 :normal)
     (6 6 134 :normal) (6 7 198 :normal) (6 8 326 :normal) (6 9 582 :normal)
     (6 10 1094 :normal) (7 11 2118 :normal) (8 32 -22 :lower)
     (8 32 4166 :upper) (2 0 0 :oob))
    ((1 0 1 :normal) (2 1 2 :normal) (4 0 4 :normal) (4 1 5 :normal)
     (5 1 7 :normal) (5 2 9 :normal) (6 2 13 :normal) (7 2 17 :normal)
     (7 3 21 :normal) (7 4 29 :normal) (7 5 45 :normal) (7 6 77 :normal)
     (0 32 -1 :lower) (7 32 141 :upper))
    ((1 0 1 :normal) (2 0 2 :normal) (3 1 3 :normal) (5 0 5 :normal)
     (5 1 6 :normal) (6 1 8 :normal) (7 0 10 :normal) (7 1 11 :normal)
     (7 2 13 :normal) (7 3 17 :normal) (7 4 25 :normal) (8 5 41 :normal)
     (8 32 73 :normal) (0 32 -1 :lower) (0 32 0 :upper))
    ((1 0 1 :normal) (3 0 2 :normal) (4 0 3 :normal) (5 0 4 :normal)
     (4 1 5 :normal) (3 3 7 :normal) (6 1 15 :normal) (6 2 17 :normal)
     (6 3 21 :normal) (6 4 29 :normal) (6 5 45 :normal) (7 6 77 :normal)
     (0 32 -1 :lower) (7 32 141 :upper))
    ((3 0 -2 :normal) (3 0 -1 :normal) (1 0 0 :normal) (3 0 1 :normal)
     (3 0 2 :normal) (0 32 -1 :lower) (0 32 3 :upper))
    ((7 4 -24 :normal) (6 2 -8 :normal) (5 1 -4 :normal) (4 0 -2 :normal)
     (3 0 -1 :normal) (1 0 0 :normal) (3 0 1 :normal) (4 0 2 :normal)
     (5 1 3 :normal) (6 2 5 :normal) (7 4 9 :normal) (7 32 -25 :lower)
     (7 32 25 :upper)))
  "The lines of the standard tables B.1 to B.15 of the standard.")

(defvar *standard-tables* (make-array 16 :initial-element nil)
  "The standard tables once they are made, by number.")

(defun standard-table (n)
  "Return the standard table B.N, 1 to 15."
  (or (svref *standard-tables* n)
      (setf (svref *standard-tables* n)
            (make-htable (svref *standard-lines* (1- n))))))

;;; Arithmetic integers

(defstruct (ictx (:constructor make-ictx (idlength)))
  "The contexts of the integer decoders, and of the symbol identifiers,
which take IDLENGTH bits."
  (dh (make-contexts 512)) (dw (make-contexts 512))
  (ex (make-contexts 512)) (ai (make-contexts 512))
  (dt (make-contexts 512)) (fs (make-contexts 512))
  (ds (make-contexts 512)) (it (make-contexts 512))
  (ri (make-contexts 512)) (rdw (make-contexts 512))
  (rdh (make-contexts 512)) (rdx (make-contexts 512))
  (rdy (make-contexts 512))
  (id (make-contexts (ash 1 (1+ idlength)))))

(defun decode-int (mq contexts)
  "Decode an integer of the arithmetic coder, A.2: the number, or :OOB."
  (let ((prev 1))
    (flet ((bits (n)
             (let ((v 0))
               (dotimes (i n v)
                 (let ((bit (mq-decode mq contexts prev)))
                   (setf prev (if (< prev 256)
                                  (logior (ash prev 1) bit)
                                  (logior (logand (logior (ash prev 1) bit)
                                                  511)
                                          256))
                         v (logior (ash v 1) bit)))))))
      (let* ((sign (bits 1))
             (value (if (= 0 (bits 1)) (bits 2)
                        (if (= 0 (bits 1)) (+ 4 (bits 4))
                            (if (= 0 (bits 1)) (+ 20 (bits 6))
                                (if (= 0 (bits 1)) (+ 84 (bits 8))
                                    (if (= 0 (bits 1)) (+ 340 (bits 12))
                                        (+ 4436 (bits 32)))))))))
        (cond ((= sign 0) value)
              ((> value 0) (- value))
              (t :oob))))))

(defun decode-id (mq contexts length)
  "Decode a symbol identifier of LENGTH bits with the coder MQ."
  (let ((prev 1))
    (dotimes (i length)
      (setf prev (logior (ash prev 1) (mq-decode mq contexts prev))))
    (- prev (ash 1 length))))

;;; Generic regions

(defparameter *generic-templates*
  #(((-1 0 0) (-2 0 1) (-3 0 2) (-4 0 3) (2 -1 5) (1 -1 6) (0 -1 7)
     (-1 -1 8) (-2 -1 9) (1 -2 12) (0 -2 13) (-1 -2 14))
    ((-1 0 0) (-2 0 1) (-3 0 2) (2 -1 4) (1 -1 5) (0 -1 6) (-1 -1 7)
     (-2 -1 8) (2 -2 9) (1 -2 10) (0 -2 11) (-1 -2 12))
    ((-1 0 0) (-2 0 1) (1 -1 3) (0 -1 4) (-1 -1 5) (-2 -1 6) (1 -2 7)
     (0 -2 8) (-1 -2 9))
    ((-1 0 0) (-2 0 1) (-3 0 2) (-4 0 3) (1 -1 5) (0 -1 6) (-1 -1 7)
     (-2 -1 8) (-3 -1 9)))
  "The pixels of the templates of generic regions: the offset, and the bit
of the context that it makes, without the adaptive pixels.")

(defparameter *generic-at-bits*
  #((4 10 11 15) (3) (2) (4))
  "The bits of the context of the adaptive pixels of each template.")

(defparameter *generic-ltp*
  #(#x9B25 #x0795 #x00E5 #x0195)
  "The contexts that the typical prediction bit of each template has.")

(defun default-at (template)
  "Return the adaptive pixels that the standard gives TEMPLATE, a list of
conses of x and y."
  (ecase template
    (0 '((3 . -1) (-3 . -1) (2 . -2) (-2 . -2)))
    (1 '((3 . -1)))
    (2 '((2 . -1)))
    (3 '((2 . -1)))))

(defun template-offsets (template at)
  "Return three vectors, the x and y offsets and the context bit of every
pixel of TEMPLATE with the adaptive pixels AT."
  (let* ((fixed (svref *generic-templates* template))
         (bits (svref *generic-at-bits* template))
         (all (append fixed
                      (loop :for (x . y) :in at :for bit :in bits
                            :collect (list x y bit)))))
    (values (map '(simple-array fixnum (*)) #'first all)
            (map '(simple-array fixnum (*)) #'second all)
            (map '(simple-array fixnum (*)) #'third all))))

(defun decode-generic (mq contexts width height template tpgdon at
                       &optional skip)
  "Decode a generic region of WIDTH by HEIGHT with the coder MQ and the
CONTEXTS, 6.2. SKIP is a bitmap of the pixels that are not coded."
  (declare (type fixnum width height template))
  (let ((out (make-bm width height))
        (ltp 0))
    (multiple-value-bind (dxs dys bits) (template-offsets template at)
      (declare (type (simple-array fixnum (*)) dxs dys bits))
      (let ((n (length dxs)) (data (bm-data out)))
        (declare (type fixnum n) (type pixels data))
        (dotimes (y height)
          (when tpgdon
            (setf ltp (logxor ltp (mq-decode mq contexts
                                             (svref *generic-ltp*
                                                    template)))))
          (if (= ltp 1)
              (when (> y 0)
                (replace data data :start1 (* y width)
                                   :start2 (* (1- y) width)
                                   :end2 (* y width)))
              (dotimes (x width)
                (if (and skip (= 1 (bm-ref skip x y)))
                    (setf (aref data (+ x (* y width))) 0)
                    (let ((context 0))
                      (declare (type fixnum context))
                      (dotimes (k n)
                        (when (= 1 (bm-ref out (+ x (aref dxs k))
                                           (+ y (aref dys k))))
                          (setf context
                                (logior context (ash 1 (aref bits k))))))
                      (setf (aref data (+ x (* y width)))
                            (mq-decode mq contexts context)))))))))
    out))

;;; Refinement regions


(defun decode-refinement (mq contexts width height template reference
                          dx dy tpgron at)
  "Decode a refinement of REFERENCE, displaced by DX and DY, of WIDTH by
HEIGHT with the coder MQ, 6.3."
  (let ((out (make-bm width height))
        (ltp 0))
    (labels ((ref (x y) (bm-ref reference (- x dx) (- y dy)))
             (context (x y)
               (let ((c 0))
                 (flet ((put (bit v)
                          (when (= 1 v) (setf c (logior c (ash 1 bit))))))
                   (if (= template 0)
                       (progn
                         (put 0 (bm-ref out (1- x) y))
                         (put 1 (bm-ref out (1+ x) (1- y)))
                         (put 2 (bm-ref out x (1- y)))
                         (put 3 (bm-ref out (+ x (car (first at)))
                                        (+ y (cdr (first at)))))
                         (put 4 (ref (1+ x) (1+ y)))
                         (put 5 (ref x (1+ y)))
                         (put 6 (ref (1- x) (1+ y)))
                         (put 7 (ref (1+ x) y))
                         (put 8 (ref x y))
                         (put 9 (ref (1- x) y))
                         (put 10 (ref (1+ x) (1- y)))
                         (put 11 (ref x (1- y)))
                         (put 12 (ref (+ x (car (second at)))
                                      (+ y (cdr (second at))))))
                       (progn
                         (put 0 (bm-ref out (1- x) y))
                         (put 1 (bm-ref out (1+ x) (1- y)))
                         (put 2 (bm-ref out x (1- y)))
                         (put 3 (bm-ref out (1- x) (1- y)))
                         (put 4 (ref (1+ x) (1+ y)))
                         (put 5 (ref x (1+ y)))
                         (put 6 (ref (1+ x) y))
                         (put 7 (ref x y))
                         (put 8 (ref (1- x) y))
                         (put 9 (ref x (1- y))))))
                 c))
             (implicit (x y)
               (let ((m (ref x y)))
                 (and (= m (ref (1- x) (1- y))) (= m (ref x (1- y)))
                      (= m (ref (1+ x) (1- y))) (= m (ref (1- x) y))
                      (= m (ref (1+ x) y)) (= m (ref (1- x) (1+ y)))
                      (= m (ref x (1+ y))) (= m (ref (1+ x) (1+ y)))
                      m))))
      (dotimes (y height)
        (when tpgron
          (setf ltp (logxor ltp (mq-decode mq contexts
                                           (if (= template 0) #x100
                                               #x80)))))
        (dotimes (x width)
          (let ((implied (and (= ltp 1) (implicit x y))))
            (bm-set out x y
                    (or implied
                        (mq-decode mq contexts (context x y))))))))
    out))

;;; Text regions

(defstruct (trp (:constructor make-trp))
  "The parameters of a text region."
  huff refine width height ninst strips symcodes codelen syms defpixel
  combop transposed refcorner dsoffset fs ds dt rdw rdh rdx rdy rsize
  rtemplate rat)

(defun ceil-log2 (n)
  "Return the number of bits that the numbers below N take."
  (integer-length (max 0 (1- n))))

(defun decode-text-region (p mq ictx br grctx)
  "Decode the text region that the parameters P give, 6.4. MQ and ICTX are
the arithmetic coder and its contexts, or BR the reader of bits when the
region is Huffman coded. GRCTX has the contexts of the refinements."
  (let* ((huff (trp-huff p))
         (strips (trp-strips p))
         (logstrips (ceil-log2 strips))
         (syms (trp-syms p))
         (out (make-bm (trp-width p) (trp-height p) (trp-defpixel p)))
         (transposed (trp-transposed p))
         (corner (trp-refcorner p))
         (stript 0) (firsts 0) (curs 0) (n 0))
    (flet ((next (table contexts)
             (if huff
                 (huff-decode br table)
                 (decode-int mq contexts)))
           (symbol-id ()
             (cond ((not huff) (decode-id mq (ictx-id ictx)
                                          (trp-codelen p)))
                   ((trp-symcodes p) (huff-decode br (trp-symcodes p)))
                   (t (br-bits br (trp-codelen p))))))
      (flet ((refined (id)
               ;; the symbol ID changed by a refinement
               (let* ((rdw (next (trp-rdw p) (and ictx (ictx-rdw ictx))))
                      (rdh (next (trp-rdh p) (and ictx (ictx-rdh ictx))))
                      (rdx (next (trp-rdx p) (and ictx (ictx-rdx ictx))))
                      (rdy (next (trp-rdy p) (and ictx (ictx-rdy ictx))))
                      (old (aref syms id))
                      (w (+ (bm-width old) rdw))
                      (h (+ (bm-height old) rdh))
                      (dx (+ (floor rdw 2) rdx))
                      (dy (+ (floor rdh 2) rdy)))
                 (if huff
                     (let ((size (huff-decode br (trp-rsize p))))
                       (br-align br)
                       (let* ((start (br-pos br))
                              (coder (make-mq (br-data br) start
                                              (+ start size))))
                         (prog1 (decode-refinement
                                 coder grctx w h (trp-rtemplate p) old dx
                                 dy nil (trp-rat p))
                           (setf (br-pos br) (+ start size)))))
                     (decode-refinement mq grctx w h (trp-rtemplate p) old
                                        dx dy nil (trp-rat p))))))
        (let ((dt0 (next (trp-dt p) (and ictx (ictx-dt ictx)))))
          (setf stript (- (* dt0 strips))))
        (loop :while (< n (trp-ninst p))
              :do
                 (let ((dt (next (trp-dt p) (and ictx (ictx-dt ictx)))))
                   (when (eq dt :oob) (fail "bad strip"))
                   (incf stript (* dt strips)))
                 (let ((first t))
                   (loop
                     (if first
                         (let ((dfs (next (trp-fs p)
                                          (and ictx (ictx-fs ictx)))))
                           (when (eq dfs :oob) (fail "bad first symbol"))
                           (incf firsts dfs)
                           (setf curs firsts first nil))
                         (let ((ids (next (trp-ds p)
                                          (and ictx (ictx-ds ictx)))))
                           (when (eq ids :oob) (return))
                           (incf curs (+ ids (trp-dsoffset p)))))
                     (when (>= n (trp-ninst p)) (return))
                     (let* ((curt (if (= strips 1)
                                      0
                                      (if huff
                                          (br-bits br logstrips)
                                          (decode-int mq (ictx-it ictx)))))
                            (ti (+ stript curt))
                            (id (symbol-id))
                            (ri (if (trp-refine p)
                                    (if huff
                                        (br-bits br 1)
                                        (decode-int mq (ictx-ri ictx)))
                                    0)))
                       (unless (< -1 id (length syms))
                         (fail "bad symbol number ~D" id))
                       (let* ((ib (if (eql ri 0) (aref syms id)
                                      (refined id)))
                              (wi (bm-width ib)) (hi (bm-height ib)))
                         (when (and (not transposed) (member corner '(2 3)))
                           (incf curs (1- wi)))
                         (when (and transposed (member corner '(0 2)))
                           (incf curs (1- hi)))
                         (let* ((si curs)
                                (x (if transposed
                                       (if (member corner '(2 3))
                                           (- ti (1- wi)) ti)
                                       (if (member corner '(2 3))
                                           (- si (1- wi)) si)))
                                (y (if transposed
                                       (if (member corner '(0 2))
                                           (- si (1- hi)) si)
                                       (if (member corner '(0 2))
                                           (- ti (1- hi)) ti))))
                           (compose out ib x y (trp-combop p)))
                         (when (and (not transposed) (member corner '(0 1)))
                           (incf curs (1- wi)))
                         (when (and transposed (member corner '(1 3)))
                           (incf curs (1- hi)))
                         (incf n))))))))
    out))

;;; Symbol dictionaries

(defstruct (symdict (:constructor make-symdict (syms gb gr)))
  "The result of a symbol dictionary: the exported SYMS and the contexts
GB and GR that were kept."
  syms gb gr)

(defun decode-symbol-dict (data start end &key huff refagg tables template
                                            rtemplate at rat insyms numex
                                            numnew gb gr)
  "Decode a symbol dictionary, 6.5, from the bytes of DATA from START up
to END. TABLES are the tables for the heights, widths, bitmap sizes and
aggregate counts. Return a SYMDICT."
  (destructuring-bind (dh-table dw-table size-table agg-table) tables
    (let* ((nin (length insyms))
           (codelen (let ((c (ceil-log2 (+ nin numnew))))
                      (if huff (max 1 c) c)))
           (all (make-array (+ nin numnew) :fill-pointer 0
                                           :initial-element nil))
           (gb (or gb (make-contexts 65536)))
           (gr (or gr (make-contexts 8192)))
           (ictx (make-ictx codelen))
           (br (and huff (make-br data start end)))
           (mq (and (not huff) (make-mq data start end)))
           (widths '()) (height 0) (decoded 0) (classes 0))
      (loop :for s :across insyms :do (vector-push s all))
      (flet ((next (table contexts)
               (if huff (huff-decode br table) (decode-int mq contexts)))
             (symbol-region (width)
               (let ((p (make-trp
                         :huff huff :refine t :width width :height height
                         :ninst 0 :strips 1 :codelen codelen
                         :syms all :defpixel 0 :combop 0 :transposed nil
                         :refcorner 1 :dsoffset 0
                         :fs (standard-table 6) :ds (standard-table 8)
                         :dt (standard-table 11) :rdw (standard-table 15)
                         :rdh (standard-table 15) :rdx (standard-table 15)
                         :rdy (standard-table 15) :rsize (standard-table 1)
                         :rtemplate rtemplate :rat rat)))
                 p)))
        (loop :while (< decoded numnew)
              :do
                 (let ((dh (next dh-table (ictx-dh ictx)))
                       (symwidth 0) (totwidth 0))
                   (when (eq dh :oob) (fail "bad height class"))
                   (incf height dh)
                   (when (< height 0) (fail "bad height"))
                   (setf widths '())
                   (loop
                     (let ((dw (next dw-table (ictx-dw ictx))))
                       (when (eq dw :oob) (return))
                       (when (>= decoded numnew) (fail "too many symbols"))
                       (incf symwidth dw)
                       (when (< symwidth 0) (fail "bad width"))
                       (incf totwidth symwidth)
                       (cond
                         ((and huff (not refagg))
                          (push symwidth widths))
                         ((not refagg)
                          (vector-push
                           (decode-generic mq gb symwidth height template
                                           nil at)
                           all))
                         (t
                          (let ((ninst (next agg-table (ictx-ai ictx))))
                            (if (and (integerp ninst) (> ninst 1))
                                (let ((p (symbol-region symwidth)))
                                  (setf (trp-ninst p) ninst)
                                  (vector-push
                                   (decode-text-region p mq ictx br gr)
                                   all))
                                (let* ((id (if huff
                                               (br-bits br codelen)
                                               (decode-id
                                                mq (ictx-id ictx)
                                                codelen)))
                                       (rdx (next (standard-table 15)
                                                  (ictx-rdx ictx)))
                                       (rdy (next (standard-table 15)
                                                  (ictx-rdy ictx))))
                                  (unless (< -1 id (length all))
                                    (fail "bad symbol number"))
                                  (if huff
                                      (let ((size (huff-decode
                                                   br (standard-table 1))))
                                        (br-align br)
                                        (let* ((at0 (br-pos br))
                                               (coder
                                                 (make-mq data at0
                                                          (+ at0 size))))
                                          (vector-push
                                           (decode-refinement
                                            coder gr symwidth height
                                            rtemplate (aref all id) rdx
                                            rdy nil rat)
                                           all)
                                          (setf (br-pos br)
                                                (+ at0 size))))
                                      (vector-push
                                       (decode-refinement
                                        mq gr symwidth height rtemplate
                                        (aref all id) rdx rdy nil rat)
                                       all)))))))
                       (incf decoded)))
                   (when (and huff (not refagg))
                     (let ((size (huff-decode br size-table))
                           (at0 0))
                       (br-align br)
                       (setf at0 (br-pos br))
                       (let ((collective
                               (if (= size 0)
                                   (let* ((stride (ceiling totwidth 8))
                                          (bytes (* stride height)))
                                     (prog1
                                         (bm-from-rows
                                          (subseq data at0
                                                  (min end (+ at0 bytes)))
                                          totwidth height)
                                       (setf (br-pos br) (+ at0 bytes))))
                                   (prog1 (mmr-bitmap data at0
                                                      (+ at0 size)
                                                      totwidth height)
                                     (setf (br-pos br) (+ at0 size)))))
                             (x 0))
                         (dolist (w (reverse widths))
                           (vector-push (bm-sub collective x 0 w height)
                                        all)
                           (incf x w)))))
                   (when (> (incf classes) (+ numnew 10000))
                     (fail "too many height classes"))))
        ;; export flags
        (let ((flags (make-array (+ nin numnew) :initial-element 0))
              (index 0) (current 0))
          (loop :while (< index (+ nin numnew))
                :do (let ((run (next (standard-table 1) (ictx-ex ictx))))
                      (when (or (eq run :oob) (< run 0)
                                (> (+ index run) (+ nin numnew)))
                        (fail "bad export run"))
                      (fill flags current :start index :end (+ index run))
                      (incf index run)
                      (setf current (- 1 current))))
          (let ((out (loop :for i :from 0 :below (+ nin numnew)
                           :when (= 1 (aref flags i))
                             :collect (aref all i))))
            (unless (= (length out) numex)
              (fail "~D symbols exported, not ~D" (length out) numex))
            (make-symdict (coerce out 'simple-vector) gb gr)))))))

;;; Halftones

(defun decode-gray-image (data start end mmr template skip width height
                          bpp)
  "Decode the gray scale image of WIDTH by HEIGHT of BPP bit planes that
Annex C describes. Return a vector of the values, a row at a time."
  (let* ((planes (make-array bpp))
         (mq (and (not mmr) (make-mq data start end)))
         (contexts (and (not mmr) (make-contexts 65536)))
         (pos start)
         (at (if (<= template 1)
                 '((3 . -1) (-3 . -1) (2 . -2) (-2 . -2))
                 '((2 . -1) (-3 . -1) (2 . -2) (-2 . -2))))
         (at (if (= template 0) at (list (first at)))))
    (loop :for j :from (1- bpp) :downto 0
          :do (let ((plane
                      (if mmr
                          (multiple-value-bind (bitmap next)
                              (mmr-bitmap data pos end width height)
                            (setf pos next)
                            bitmap)
                          (decode-generic mq contexts width height
                                          template nil at skip))))
                (when (< j (1- bpp))
                  (let ((above (aref planes (1+ j))))
                    (dotimes (i (* width height))
                      (setf (aref (bm-data plane) i)
                            (logxor (aref (bm-data plane) i)
                                    (aref (bm-data above) i))))))
                (setf (aref planes j) plane)))
    (let ((values (make-array (* width height) :initial-element 0)))
      (dotimes (i (* width height))
        (dotimes (j bpp)
          (setf (aref values i)
                (logior (aref values i)
                        (ash (aref (bm-data (aref planes j)) i) j)))))
      values)))

(defun decode-halftone (data start end &key mmr template enable-skip
                                         combop defpixel width height gw
                                         gh gx gy rx ry patterns)
  "Decode a halftone region of WIDTH by HEIGHT, 6.6, from DATA between
START and END, with the grid and the PATTERNS that are given."
  (let* ((out (make-bm width height defpixel))
         (npat (length patterns))
         (bpp (ceil-log2 npat))
         (pw (bm-width (aref patterns 0)))
         (ph (bm-height (aref patterns 0)))
         (skip (and enable-skip (make-bm gw gh))))
    (when skip
      (dotimes (m gh)
        (dotimes (n gw)
          (let ((x (ash (+ gx (* m ry) (* n rx)) -8))
                (y (ash (+ gy (* m rx) (- (* n ry))) -8)))
            (when (or (<= (+ x pw) 0) (>= x width)
                      (<= (+ y ph) 0) (>= y height))
              (bm-set skip n m 1))))))
    (let ((gray (decode-gray-image data start end mmr template skip gw gh
                                   bpp)))
      (dotimes (m gh)
        (dotimes (n gw)
          (let ((x (ash (+ gx (* m ry) (* n rx)) -8))
                (y (ash (+ gy (* m rx) (- (* n ry))) -8))
                (g (min (aref gray (+ n (* m gw))) (1- npat))))
            (compose out (aref patterns g) x y combop)))))
    out))

;;; Segments

(defstruct (seg (:constructor make-seg))
  "A segment: its NUMBER, TYPE, the numbers it REFERS to, and where its
data is, from START up to END."
  number type refers start end)

(defstruct (page (:constructor make-page))
  "The page: its bitmap BM, the DEFAULT pixel, and whether the HEIGHT
was not known when it was made."
  bm default (unknown nil) (operator 0))

(defun parse-segment-header (data pos)
  "Read the header of the segment at POS of DATA. Return the segment, with
the data length where it is not yet placed, and the index after the header,
and the length of the data."
  (let* ((number (u32 data pos))
         (flags (u8 data (+ pos 4)))
         (type (logand flags 63))
         (long-page (logtest flags 64))
         (pos (+ pos 5))
         (count (ash (u8 data pos) -5)))
    (if (= count 7)
        (setf count (logand (u32 data pos) #x1FFFFFFF)
              pos (+ pos 4 (ceiling (1+ count) 8)))
        (incf pos 1))
    (when (> count 100000) (fail "too many referred segments"))
    (let ((size (cond ((<= number 256) 1) ((<= number 65536) 2) (t 4)))
          (refers '()))
      (dotimes (i count)
        (push (ecase size
                (1 (u8 data pos)) (2 (u16 data pos)) (4 (u32 data pos)))
              refers)
        (incf pos size))
      (incf pos (if long-page 4 1))
      (let ((length (u32 data pos)))
        (values (make-seg :number number :type type
                          :refers (nreverse refers))
                (+ pos 4) length)))))

(defun unknown-length (data start mmr)
  "Return the length of the data of the generic region that begins at
START, that has no length, found from its end marker, and the row count
that follows the marker."
  (let ((marker (if mmr '(0 0) '(255 172))))
    (loop :for i :from (+ start 18) :below (- (length data) 5)
          :when (and (= (aref data i) (first marker))
                     (= (aref data (1+ i)) (second marker)))
            :do (return-from unknown-length
                  (values (- (+ i 6) start) (u32 data (+ i 2)))))
    (fail "no end to a region")))

(defun read-segments (data pos end)
  "Return the segments of the sequential data from POS up to END, in
order."
  (let ((segments '()))
    (loop :while (< pos end)
          :do (multiple-value-bind (seg next length)
                  (parse-segment-header data pos)
                (when (= length #xFFFFFFFF)
                  (setf length (unknown-length
                                data next
                                (logtest (u8 data (+ next 17)) 1))))
                (setf (seg-start seg) next
                      (seg-end seg) (min end (+ next length)))
                (push seg segments)
                (setf pos (+ next length))
                (when (= (seg-type seg) 51) (return))))
    (nreverse segments)))

(defun read-random-access (data pos end)
  "Return the segments of random access data: the headers first, then the
data of each in order."
  (let ((headers '()))
    (loop
      (multiple-value-bind (seg next length)
          (parse-segment-header data pos)
        (setf (seg-start seg) length pos next)
        (push seg headers)
        (when (= (seg-type seg) 51) (return))
        (when (>= pos end) (return))))
    (setf headers (nreverse headers))
    (dolist (seg headers headers)
      (let ((length (seg-start seg)))
        (when (= length #xFFFFFFFF)
          (setf length (unknown-length
                        data pos (logtest (u8 data (+ pos 17)) 1))))
        (setf (seg-start seg) pos
              (seg-end seg) (min end (+ pos length)))
        (incf pos length)))))

(defstruct (state (:constructor make-state))
  "The decoding so far: the RESULTS of the segments by number, and the
PAGE."
  (results (make-hash-table)) (page nil))

(defun region-info (data start)
  "Read the region information at START. Return width, height, x, y and
the combination operator."
  (values (u32 data start) (u32 data (+ start 4))
          (s32 data (+ start 8)) (s32 data (+ start 12))
          (logand 7 (u8 data (+ start 16)))))

(defun read-at (data pos count)
  "Read COUNT pairs of signed bytes from DATA at POS as a list of conses."
  (loop :for i :below count
        :collect (cons (s8 data (+ pos (* 2 i)))
                       (s8 data (+ pos 1 (* 2 i))))))

(defun ensure-height (page height)
  "Make the bitmap of PAGE at least HEIGHT rows high, when it grows."
  (let ((bm (page-bm page)))
    (when (> height (bm-height bm))
      (let ((bigger (make-bm (bm-width bm) height (page-default page))))
        (replace (bm-data bigger) (bm-data bm))
        (setf (page-bm page) bigger)))))

(defun place-region (state bitmap x y op seg)
  "Put the decoded region BITMAP onto the page at X, Y with the operator
OP, or keep it under the number of SEG when it is an intermediate one."
  (let ((page (state-page state)))
    (if (member (seg-type seg) '(4 20 36 40))
        (setf (gethash (seg-number seg) (state-results state)) bitmap)
        (when page
          (when (page-unknown page)
            (ensure-height page (+ y (bm-height bitmap))))
          (compose (page-bm page) bitmap x y op)))))

(defun referred (state seg predicate)
  "Return the results of the segments that SEG refers to and that satisfy
PREDICATE, in order."
  (loop :for n :in (seg-refers seg)
        :for r = (gethash n (state-results state))
        :when (and r (funcall predicate r))
          :collect r))

(defun selected-table (state seg choice standard custom-count)
  "Return the table for CHOICE: one of the STANDARD numbers, or a custom
table, the one that comes at CUSTOM-COUNT among the tables of SEG."
  (let ((tables (referred state seg #'htable-p)))
    (if (< choice (length standard))
        (standard-table (nth choice standard))
        (or (nth custom-count tables) (fail "a table is missing")))))

(defun do-symbol-dict (state seg data)
  "Decode the symbol dictionary SEG."
  (let* ((start (seg-start seg))
         (flags (u16 data start))
         (huff (logtest flags 1))
         (refagg (logtest flags 2))
         (dh-sel (ldb (byte 2 2) flags))
         (dw-sel (ldb (byte 2 4) flags))
         (size-sel (ldb (byte 1 6) flags))
         (agg-sel (ldb (byte 1 7) flags))
         (template (ldb (byte 2 10) flags))
         (rtemplate (ldb (byte 1 12) flags))
         (pos (+ start 2))
         (at nil) (rat nil)
         (tables (referred state seg #'htable-p))
         (custom 0))
    (unless huff
      (let ((n (if (= template 0) 4 1)))
        (setf at (read-at data pos n))
        (incf pos (* 2 n))))
    (when (and refagg (= rtemplate 0))
      (setf rat (read-at data pos 2))
      (incf pos 4))
    (let* ((numex (u32 data pos))
           (numnew (u32 data (+ pos 4)))
           (dicts (referred state seg #'symdict-p))
           (insyms (apply #'concatenate 'simple-vector
                          (mapcar #'symdict-syms dicts)))
           (last (car (last dicts)))
           (table-of (lambda (sel standard)
                       (if (< sel (length standard))
                           (standard-table (nth sel standard))
                           (prog1 (or (nth custom tables)
                                      (fail "a table is missing"))
                             (incf custom)))))
           (dh (funcall table-of dh-sel '(4 5)))
           (dw (funcall table-of dw-sel '(2 3)))
           (size (funcall table-of size-sel '(1)))
           (agg (funcall table-of agg-sel '(1)))
           (use (logtest flags 256))
           (result
             (decode-symbol-dict
              data (+ pos 8) (seg-end seg)
              :huff huff :refagg refagg :tables (list dh dw size agg)
              :template template :rtemplate rtemplate :at at :rat rat
              :insyms insyms :numex numex :numnew numnew
              :gb (and use last (copy-seq (symdict-gb last)))
              :gr (and use last (copy-seq (symdict-gr last))))))
      (setf (gethash (seg-number seg) (state-results state)) result))))

(defun symbol-id-table (br nsyms)
  "Read the table of the codes of the symbols for a Huffman text region,
7.4.3.1.7, from BR, for NSYMS symbols."
  (let* ((run-lengths (loop :repeat 35 :collect (br-bits br 4)))
         (run-table (make-htable
                     (loop :for l :in run-lengths :for i :from 0
                           :collect (list l 0 i :normal))))
         (lengths '()))
    (loop :while (< (length lengths) nsyms)
          :do (let ((code (huff-decode br run-table)))
                (cond ((< code 32) (push code lengths))
                      ((= code 32)
                       (when (null lengths) (fail "bad symbol lengths"))
                       (dotimes (i (+ 3 (br-bits br 2)))
                         (push (first lengths) lengths)))
                      ((= code 33)
                       (dotimes (i (+ 3 (br-bits br 3))) (push 0 lengths)))
                      (t (dotimes (i (+ 11 (br-bits br 7)))
                           (push 0 lengths))))))
    (setf lengths (subseq (nreverse lengths) 0 nsyms))
    (br-align br)
    (make-htable (loop :for l :in lengths :for i :from 0
                       :collect (list l 0 i :normal)))))

(defun do-text-region (state seg data)
  "Decode the text region SEG and place it."
  (multiple-value-bind (w h x y op) (region-info data (seg-start seg))
    (let* ((pos (+ (seg-start seg) 17))
           (flags (u16 data pos))
           (huff (logtest flags 1))
           (refine (logtest flags 2))
           (rtemplate (ldb (byte 1 15) flags))
           (dsoffset (let ((v (ldb (byte 5 10) flags)))
                       (if (> v 15) (- v 32) v)))
           (hflags 0) (rat nil)
           (tables (referred state seg #'htable-p))
           (custom 0))
      (incf pos 2)
      (when huff (setf hflags (u16 data pos)) (incf pos 2))
      (when (and refine (= rtemplate 0))
        (setf rat (read-at data pos 2))
        (incf pos 4))
      (let* ((ninst (u32 data pos))
             (syms (apply #'concatenate 'simple-vector
                          (mapcar #'symdict-syms
                                  (referred state seg #'symdict-p))))
             (nsyms (length syms))
             (p (make-trp :huff huff :refine refine :width w :height h
                          :ninst ninst
                          :strips (ash 1 (ldb (byte 2 2) flags))
                          :codelen (ceil-log2 nsyms) :syms syms
                          :defpixel (ldb (byte 1 9) flags)
                          :combop (ldb (byte 2 7) flags)
                          :transposed (logtest flags 64)
                          :refcorner (ldb (byte 2 4) flags)
                          :dsoffset dsoffset :rtemplate rtemplate
                          :rat rat)))
        (incf pos 4)
        (flet ((table (sel standard)
                 (if (< sel (length standard))
                     (standard-table (nth sel standard))
                     (prog1 (or (nth custom tables)
                                (fail "a table is missing"))
                       (incf custom)))))
          (when huff
            (setf (trp-fs p) (table (ldb (byte 2 0) hflags) '(6 7))
                  (trp-ds p) (table (ldb (byte 2 2) hflags) '(8 9 10))
                  (trp-dt p) (table (ldb (byte 2 4) hflags) '(11 12 13))
                  (trp-rdw p) (table (ldb (byte 2 6) hflags) '(14 15))
                  (trp-rdh p) (table (ldb (byte 2 8) hflags) '(14 15))
                  (trp-rdx p) (table (ldb (byte 2 10) hflags) '(14 15))
                  (trp-rdy p) (table (ldb (byte 2 12) hflags) '(14 15))
                  (trp-rsize p) (table (ldb (byte 1 14) hflags) '(1)))))
        (let ((bitmap
                (if huff
                    (let ((br (make-br data pos (seg-end seg))))
                      (setf (trp-symcodes p) (symbol-id-table br nsyms))
                      (decode-text-region p nil nil br
                                          (make-contexts 8192)))
                    (decode-text-region
                     p (make-mq data pos (seg-end seg))
                     (make-ictx (trp-codelen p)) nil
                     (make-contexts 8192)))))
          (place-region state bitmap x y op seg))))))

(defun do-pattern-dict (state seg data)
  "Decode the pattern dictionary SEG."
  (let* ((start (seg-start seg))
         (flags (u8 data start))
         (mmr (logtest flags 1))
         (template (ldb (byte 2 1) flags))
         (pw (u8 data (+ start 1)))
         (ph (u8 data (+ start 2)))
         (graymax (u32 data (+ start 3)))
         (width (* (1+ graymax) pw)))
    (when (or (= pw 0) (= ph 0) (> graymax 100000))
      (fail "bad pattern size"))
    (let ((bitmap
            (if mmr
                (mmr-bitmap data (+ start 7) (seg-end seg) width ph)
                (decode-generic
                 (make-mq data (+ start 7) (seg-end seg))
                 (make-contexts 65536) width ph template nil
                 (let ((at (list (cons (- pw) 0) '(-3 . -1) '(2 . -2)
                                 '(-2 . -2))))
                   (if (= template 0) at (list (first at))))))))
      (setf (gethash (seg-number seg) (state-results state))
            (coerce (loop :for i :to graymax
                          :collect (bm-sub bitmap (* i pw) 0 pw ph))
                    'simple-vector)))))

(defun do-halftone (state seg data)
  "Decode the halftone region SEG and place it."
  (multiple-value-bind (w h x y op) (region-info data (seg-start seg))
    (let* ((pos (+ (seg-start seg) 17))
           (flags (u8 data pos))
           (patterns (first (referred state seg #'simple-vector-p))))
      (unless (and patterns (plusp (length patterns)))
        (fail "no patterns"))
      (let ((bitmap
              (decode-halftone
               data (+ pos 21) (seg-end seg)
               :mmr (logtest flags 1) :template (ldb (byte 2 1) flags)
               :enable-skip (logtest flags 8)
               :combop (ldb (byte 3 4) flags)
               :defpixel (ldb (byte 1 7) flags)
               :width w :height h
               :gw (u32 data (+ pos 1)) :gh (u32 data (+ pos 5))
               :gx (s32 data (+ pos 9)) :gy (s32 data (+ pos 13))
               :rx (u16 data (+ pos 17)) :ry (u16 data (+ pos 19))
               :patterns patterns)))
        (place-region state bitmap x y op seg)))))

(defun do-generic-region (state seg data)
  "Decode the generic region SEG and place it."
  (multiple-value-bind (w h x y op) (region-info data (seg-start seg))
    (let* ((pos (+ (seg-start seg) 17))
           (flags (u8 data pos))
           (mmr (logtest flags 1))
           (template (ldb (byte 2 1) flags))
           (tpgdon (logtest flags 8))
           (at nil))
      (incf pos 1)
      (when (logtest flags 16) (fail "extended template"))
      (unless mmr
        (let ((n (if (= template 0) 4 1)))
          (setf at (read-at data pos n))
          (incf pos (* 2 n))))
      (let ((bitmap
              (if mmr
                  (mmr-bitmap data pos (seg-end seg) w h)
                  (decode-generic (make-mq data pos (seg-end seg))
                                  (make-contexts 65536) w h template
                                  tpgdon at))))
        (place-region state bitmap x y op seg)))))

(defun do-refinement-region (state seg data)
  "Decode the generic refinement region SEG and place it."
  (multiple-value-bind (w h x y op) (region-info data (seg-start seg))
    (let* ((pos (+ (seg-start seg) 17))
           (flags (u8 data pos))
           (template (logand flags 1))
           (tpgron (logtest flags 2))
           (at nil)
           (reference (first (referred state seg #'bm-p))))
      (incf pos 1)
      (when (= template 0)
        (setf at (read-at data pos 2))
        (incf pos 4))
      (unless reference
        (let ((page (state-page state)))
          (unless page (fail "no page to refine"))
          (setf reference (bm-sub (page-bm page) x y w h))))
      (place-region
       state
       (decode-refinement (make-mq data pos (seg-end seg))
                          (make-contexts 8192) w h template reference 0 0
                          tpgron at)
       x y op seg))))

(defun do-page-info (state seg data)
  "Start the page that the segment SEG describes."
  (let* ((start (seg-start seg))
         (width (u32 data start))
         (height (u32 data (+ start 4)))
         (flags (u8 data (+ start 16)))
         (default (ldb (byte 1 2) flags))
         (unknown (= height #xFFFFFFFF)))
    (setf (state-page state)
          (make-page :bm (make-bm width (if unknown 0 height) default)
                     :default default :unknown unknown
                     :operator (ldb (byte 2 3) flags)))))

(defun do-segment (state seg data)
  "Decode the segment SEG, and keep what it makes."
  (case (seg-type seg)
    (0 (do-symbol-dict state seg data))
    ((4 6 7) (do-text-region state seg data))
    (16 (do-pattern-dict state seg data))
    ((20 22 23) (do-halftone state seg data))
    ((36 38 39) (do-generic-region state seg data))
    ((40 42 43) (do-refinement-region state seg data))
    (48 (do-page-info state seg data))
    (50 (let ((page (state-page state)))
          (when (and page (page-unknown page))
            (ensure-height page (1+ (u32 data (seg-start seg)))))))
    (53 (setf (gethash (seg-number seg) (state-results state))
              (custom-table data (seg-start seg) (seg-end seg))))))

(defun custom-table (data start end)
  "Read the custom Huffman table of the segment data from START to END,
B.2."
  (let* ((flags (u8 data start))
         (oob (logtest flags 1))
         (ps (1+ (ldb (byte 3 1) flags)))
         (rs (1+ (ldb (byte 3 4) flags)))
         (low (s32 data (+ start 1)))
         (high (s32 data (+ start 5)))
         (br (make-br data (+ start 9) end))
         (lines '())
         (current low))
    (loop :while (< current high)
          :do (let* ((p (br-bits br ps)) (r (br-bits br rs)))
                (push (list p r current :normal) lines)
                (incf current (ash 1 r))))
    (push (list (br-bits br ps) 32 (1- low) :lower) lines)
    (push (list (br-bits br ps) 32 high :upper) lines)
    (when oob (push (list (br-bits br ps) 0 0 :oob) lines))
    (make-htable (nreverse lines))))

;;; The filter

(defun file-header-p (data)
  "True when DATA begins with the identifier of a JBIG2 file."
  (and (>= (length data) 9)
       (equalp (subseq data 0 8) #(#x97 #x4A #x42 #x32 #x0D #x0A #x1A #x0A))))

(defun segments-of (data)
  "Return the segments of DATA, with or without the header of a file."
  (if (file-header-p data)
      (let* ((flags (aref data 8))
             (pos (if (logtest flags 2) 9 13)))
        (if (logtest flags 1)
            (read-segments data pos (length data))
            (read-random-access data pos (length data))))
      (read-segments data 0 (length data))))

(defun pack-page (bm)
  "Return the bytes of the page BM, a bit to a pixel with black as 0."
  (let* ((w (bm-width bm)) (h (bm-height bm))
         (stride (ceiling w 8))
         (out (make-octets (* stride h))))
    (fill out 255)
    (dotimes (y h)
      (dotimes (x w)
        (when (= 1 (aref (bm-data bm) (+ x (* y w))))
          (setf (aref out (+ (ash x -3) (* y stride)))
                (logand (aref out (+ (ash x -3) (* y stride)))
                        (lognot (ash 128 (- (logand x 7)))))))))
    out))

(defun decode-jbig2 (data &optional globals)
  "Decode the JBIG2 DATA, with the GLOBALS stream when there is one, and
return the bytes of the page, one bit to a pixel with black as 0, each row
on a byte, and the width and height."
  (let ((state (make-state)))
    (when globals
      (dolist (seg (segments-of globals))
        (do-segment state seg globals)))
    (dolist (seg (segments-of data))
      (handler-case (do-segment state seg data)
        (jbig2-error (e)
          (unless (state-page state) (error e)))))
    (let ((page (state-page state)))
      (unless page (fail "no page"))
      (values (pack-page (page-bm page))
              (bm-width (page-bm page)) (bm-height (page-bm page))))))
