(defpackage :yogi/library/jpeg
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:export #:decode-jpeg
           #:jpeg-error
           #:jpeg-size)
  (:documentation "A JPEG decoder, the DCT filter of PDF. It reads baseline,
extended sequential and progressive files with 8 bit samples, Huffman coded,
with restart intervals, one to four components and any sampling. The
inverse transform is done in floating point and the chroma that was
reduced by two is made large again the way libjpeg does it by default, so
that the pictures are the same to within a unit. An Adobe marker, or the
color transform that the PDF gives, tells how three components are
YCbCr or RGB, and four are CMYK or YCCK; the samples of four components
are returned the way the file has them, which for Adobe files are
inverted, as the Decode array of the PDF expects. A file that is cut short
gives the picture as far as it was read. Nothing here needs yogi or a
window."))

(in-package :yogi/library/jpeg)

;;; Code:

(define-condition jpeg-error (error)
  ((message :initarg :message :reader jpeg-error-message))
  (:report (lambda (condition stream)
             (format stream "JPEG: ~A" (jpeg-error-message condition))))
  (:documentation "A file that is not a JPEG that can be read here."))

(defun fail (message)
  "Signal a JPEG-ERROR with MESSAGE."
  (error 'jpeg-error :message message))

(deftype index () '(integer 0 #.(ash 1 40)))
(deftype coefs () '(simple-array (signed-byte 32) (*)))

(defvar *zigzag*
  (coerce '(0 1 8 16 9 2 3 10 17 24 32 25 18 11 4 5 12 19 26 33 40 48 41
            34 27 20 13 6 7 14 21 28 35 42 49 56 57 50 43 36 29 22 15 23
            30 37 44 51 58 59 52 45 38 31 39 46 53 60 61 54 47 55 62 63
            63 63 63 63 63 63 63 63 63 63 63 63 63 63 63 63)
          '(simple-array fixnum (*)))
  "The place in a block, row by row, of the coefficient that comes
nth in the zigzag order, with extra entries that guard against bad data.")

(defstruct (huffman (:copier nil))
  "A Huffman table: MAXCODE and MINCODE by code length, VALPTR the place of
the first symbol of that length in VALUES."
  (maxcode (make-array 18 :initial-element -1) :type simple-vector)
  (mincode (make-array 17 :initial-element 0) :type simple-vector)
  (valptr (make-array 17 :initial-element 0) :type simple-vector)
  (values #() :type simple-vector))

(defstruct (component (:conc-name comp-) (:copier nil))
  "A component of the picture: ID, sampling H and V, quantization table
number TQ, the size in blocks, BW by BH, padded to whole MCUs, the true
size in samples WIDTH by HEIGHT, the COEFS of its blocks, the last DC value
PRED, and in a scan the tables DC and AC."
  id (h 1) (v 1) (tq 0) (bw 0) (bh 0) (width 0) (height 0)
  (coefs nil) (pred 0) (dc nil) (ac nil))

(defstruct (state (:copier nil))
  "The reading of a file: DATA, the place POS, the bits waiting in BUFFER
with COUNT of them, whether a marker was MET, the end of a run EOBRUN, the
tables, the frame and the other things the markers say."
  (data nil :type octets) (pos 0 :type index)
  (buffer 0 :type (unsigned-byte 32)) (count 0 :type fixnum) (met nil)
  (eobrun 0 :type fixnum)
  (quant (make-array 4 :initial-element nil))
  (dc-tables (make-array 4 :initial-element nil))
  (ac-tables (make-array 4 :initial-element nil))
  (width 0) (height 0) (progressive nil) (components '())
  (hmax 1) (vmax 1) (restart 0) (adobe nil) (precision 8))

;;; Bits

(defun next-byte (s)
  "Return the next byte of the entropy coded data of S, 0 where a marker or
the end is met."
  (declare (type state s) (optimize speed (safety 0)))
  (let ((data (state-data s)))
    (loop
      (let ((pos (state-pos s)))
        (cond
          ((state-met s) (return 0))
          ((>= pos (length data)) (setf (state-met s) t) (return 0))
          (t
           (let ((b (aref data pos)))
             (if (/= b 255)
                 (progn (setf (state-pos s) (1+ pos)) (return b))
                 (let ((n (if (< (1+ pos) (length data))
                              (aref data (1+ pos))
                              217)))
                   (cond ((= n 0) (setf (state-pos s) (+ pos 2))
                          (return 255))
                         ((= n 255) (setf (state-pos s) (1+ pos)))
                         (t (setf (state-met s) t) (return 0))))))))))))

(declaim (inline get-bit))
(defun get-bit (s)
  "Return the next bit of S."
  (declare (type state s) (optimize speed (safety 0)))
  (when (zerop (state-count s))
    (setf (state-buffer s) (next-byte s) (state-count s) 8))
  (decf (state-count s))
  (logand 1 (ash (state-buffer s) (- (state-count s)))))

(defun receive (s n)
  "Return the next N bits of S as a number."
  (declare (type state s) (type (integer 0 16) n) (optimize speed (safety 0)))
  (let ((v 0))
    (declare (type (unsigned-byte 32) v))
    (dotimes (i n v)
      (setf v (logior (ash v 1) (get-bit s))))))

(declaim (inline extend))
(defun extend (v n)
  "Return V, N bits, as the signed number that the JPEG coding gives."
  (declare (type fixnum v n))
  (if (and (plusp n) (< v (ash 1 (1- n))))
      (+ v 1 (- (ash 1 n)))
      v))

(defun decode-symbol (s table)
  "Return the next symbol of S coded by the Huffman TABLE."
  (declare (type state s) (type huffman table) (optimize speed (safety 0)))
  (let ((code 0) (maxcode (huffman-maxcode table)))
    (declare (type fixnum code))
    (loop :for len :of-type fixnum :from 1 :to 16
          :do (setf code (logior (ash code 1) (get-bit s)))
              (let ((m (svref maxcode len)))
                (declare (type fixnum m))
                (when (<= code m)
                  (return-from decode-symbol
                    (let ((i (+ (the fixnum (svref (huffman-valptr table)
                                                   len))
                                (- code (the fixnum
                                             (svref (huffman-mincode table)
                                                    len))))))
                      (if (< -1 i (length (huffman-values table)))
                          (svref (huffman-values table) i)
                          0))))))
    0))

(defun reset-bits (s)
  "Forget the bits that wait in S."
  (setf (state-count s) 0 (state-buffer s) 0))

;;; Markers

(defun u16 (data pos)
  "Return the 16 bit number at POS in DATA, 0 past the end."
  (if (< (1+ pos) (length data))
      (logior (ash (aref data pos) 8) (aref data (1+ pos)))
      0))

(defun make-table (counts values)
  "Make the Huffman table of the code lengths COUNTS, 16 of them, and
VALUES."
  (let ((table (make-huffman)) (code 0) (k 0))
    (setf (huffman-values table) (coerce values 'simple-vector))
    (loop :for len :from 1 :to 16
          :do (let ((n (aref counts (1- len))))
                (setf (svref (huffman-valptr table) len) k
                      (svref (huffman-mincode table) len) code)
                (if (zerop n)
                    (setf (svref (huffman-maxcode table) len) -1)
                    (progn (incf code n) (incf k n)
                           (setf (svref (huffman-maxcode table) len)
                                 (1- code))))
                (setf code (ash code 1))))
    (setf (svref (huffman-maxcode table) 17) #xFFFFF)
    table))

(defun read-dqt (s start end)
  "Read the quantization tables of the segment from START to END of S."
  (let ((data (state-data s)) (pos start))
    (loop :while (< pos end)
          :do (let* ((pq (ash (aref data pos) -4))
                     (tq (logand 15 (aref data pos)))
                     (table (make-array 64 :initial-element 1)))
                (incf pos)
                (dotimes (i 64)
                  (when (< pos end)
                    (setf (aref table (aref *zigzag* i))
                          (if (zerop pq)
                              (aref data pos)
                              (u16 data pos)))
                    (incf pos (if (zerop pq) 1 2))))
                (when (< tq 4) (setf (aref (state-quant s) tq) table))))))

(defun read-dht (s start end)
  "Read the Huffman tables of the segment from START to END of S."
  (let ((data (state-data s)) (pos start))
    (loop :while (< (+ pos 17) end)
          :do (let* ((class (ash (aref data pos) -4))
                     (id (logand 3 (aref data pos)))
                     (counts (subseq data (1+ pos) (+ pos 17)))
                     (n (reduce #'+ counts)))
                (incf pos 17)
                (when (> (+ pos n) end) (return))
                (let ((table (make-table counts (subseq data pos
                                                        (+ pos n)))))
                  (if (zerop class)
                      (setf (aref (state-dc-tables s) id) table)
                      (setf (aref (state-ac-tables s) id) table)))
                (incf pos n)))))

(defun read-sof (s start progressive)
  "Read the frame header at START of S."
  (let ((data (state-data s)))
    (setf (state-precision s) (aref data start)
          (state-height s) (u16 data (+ start 1))
          (state-width s) (u16 data (+ start 3))
          (state-progressive s) progressive)
    (unless (= (state-precision s) 8) (fail "only 8 bit samples"))
    (let ((n (aref data (+ start 5))))
      (unless (<= 1 n 4) (fail "bad number of components"))
      (setf (state-components s)
            (loop :for i :below n
                  :for at := (+ start 6 (* 3 i))
                  :collect (make-component
                            :id (aref data at)
                            :h (max 1 (ash (aref data (+ at 1)) -4))
                            :v (max 1 (logand 15 (aref data (+ at 1))))
                            :tq (logand 3 (aref data (+ at 2)))))))
    (when (or (zerop (state-width s)) (zerop (state-height s)))
      (fail "no size"))
    (when (> (* (state-width s) (state-height s)) 150000000)
      (fail "too big"))
    (setf (state-hmax s) (reduce #'max (state-components s) :key #'comp-h)
          (state-vmax s) (reduce #'max (state-components s) :key #'comp-v))
    (let* ((mcu-w (* 8 (state-hmax s))) (mcu-h (* 8 (state-vmax s)))
           (mx (ceiling (state-width s) mcu-w))
           (my (ceiling (state-height s) mcu-h)))
      (dolist (c (state-components s))
        (setf (comp-width c) (ceiling (* (state-width s) (comp-h c))
                                      (state-hmax s))
              (comp-height c) (ceiling (* (state-height s) (comp-v c))
                                       (state-vmax s))
              (comp-bw c) (* mx (comp-h c))
              (comp-bh c) (* my (comp-v c))
              (comp-coefs c) (make-array (* 64 (comp-bw c) (comp-bh c))
                                         :element-type '(signed-byte 32)
                                         :initial-element 0))))))

;;; Blocks

(defun decode-block (s c coefs offset ss se ah al)
  "Decode one block of the component C into COEFS at OFFSET, for a scan
with the spectral selection SS to SE and the approximation AH and AL."
  (declare (type state s) (type coefs coefs) (type fixnum offset ss se ah al)
           (optimize speed (safety 0)))
  (let ((zz *zigzag*))
    (declare (type (simple-array fixnum (*)) zz))
    (cond
      ((not (state-progressive s))
       (let* ((tt (decode-symbol s (comp-dc c)))
              (diff (if (zerop tt) 0 (extend (receive s tt) tt))))
         (declare (type fixnum tt diff))
         (incf (the fixnum (comp-pred c)) diff)
         (setf (aref coefs offset) (comp-pred c))
         (let ((k 1))
           (declare (type fixnum k))
           (loop :while (< k 64)
                 :do (let* ((rs (decode-symbol s (comp-ac c)))
                            (r (ash rs -4)) (sz (logand rs 15)))
                       (declare (type fixnum rs r sz))
                       (cond ((zerop sz)
                              (if (= r 15) (incf k 16) (return)))
                             (t (incf k r)
                                (when (< k 64)
                                  (setf (aref coefs (+ offset (aref zz k)))
                                        (extend (receive s sz) sz)))
                                (incf k))))))))
      ((zerop ss)
       (if (zerop ah)
           (let* ((tt (decode-symbol s (comp-dc c)))
                  (diff (if (zerop tt) 0 (extend (receive s tt) tt))))
             (declare (type fixnum tt diff))
             (incf (the fixnum (comp-pred c)) diff)
             (setf (aref coefs offset) (ash (the fixnum (comp-pred c)) al)))
           (when (= 1 (get-bit s))
             (setf (aref coefs offset)
                   (logior (aref coefs offset) (ash 1 al))))))
      ((zerop ah)
       (if (plusp (state-eobrun s))
           (decf (state-eobrun s))
           (let ((k ss))
             (declare (type fixnum k))
             (loop :while (<= k se)
                   :do (let* ((rs (decode-symbol s (comp-ac c)))
                              (r (ash rs -4)) (sz (logand rs 15)))
                         (declare (type fixnum rs r sz))
                         (cond ((zerop sz)
                                (if (< r 15)
                                    (progn
                                      (setf (state-eobrun s)
                                            (+ (ash 1 r)
                                               (if (plusp r) (receive s r) 0)
                                               -1))
                                      (return))
                                    (incf k 16)))
                               (t (incf k r)
                                  (when (< k 64)
                                    (setf (aref coefs
                                                (+ offset (aref zz k)))
                                          (ash (extend (receive s sz) sz)
                                               al)))
                                  (incf k))))))))
      (t
       (let ((p1 (ash 1 al)) (m1 (- (ash 1 al))) (k ss))
         (declare (type fixnum p1 m1 k))
         (flet ((refine (at)
                  (declare (type fixnum at))
                  (let ((v (aref coefs at)))
                    (when (and (/= v 0) (= 1 (get-bit s))
                               (zerop (logand v p1)))
                      (setf (aref coefs at)
                            (if (>= v 0) (+ v p1) (+ v m1)))))))
           (declare (inline refine))
           (when (zerop (state-eobrun s))
             (loop :while (<= k se)
                   :do (let* ((rs (decode-symbol s (comp-ac c)))
                              (r (ash rs -4)) (sz (logand rs 15)) (val 0))
                         (declare (type fixnum rs r sz val))
                         (cond ((/= sz 0)
                                (setf val (if (= 1 (get-bit s)) p1 m1)))
                               ((< r 15)
                                (setf (state-eobrun s)
                                      (+ (ash 1 r)
                                         (if (plusp r) (receive s r) 0)))
                                (return)))
                         (loop :while (<= k se)
                               :do (let ((at (+ offset (aref zz k))))
                                     (cond ((/= (aref coefs at) 0)
                                            (refine at))
                                           (t (when (< (decf r) 0) (return)))))
                                   (incf k))
                         (when (and (/= val 0) (<= k se))
                           (setf (aref coefs (+ offset (aref zz k))) val))
                         (incf k))))
           (when (plusp (state-eobrun s))
             (loop :while (<= k se)
                   :do (refine (+ offset (aref zz k)))
                       (incf k))
             (decf (state-eobrun s)))))))))

(defun restart-scan (s)
  "Go past the restart marker that comes next in S, and reset the
predictions."
  (reset-bits s)
  (setf (state-eobrun s) 0)
  (let ((data (state-data s)) (pos (state-pos s)))
    (loop :while (and (< (1+ pos) (length data))
                      (not (and (= (aref data pos) 255)
                                (<= #xD0 (aref data (1+ pos)) #xD7))))
          :do (if (and (= (aref data pos) 255)
                       (not (member (aref data (1+ pos)) '(0 255))))
                  (return)
                  (incf pos)))
    (when (and (< (1+ pos) (length data)) (= (aref data pos) 255)
               (<= #xD0 (aref data (1+ pos)) #xD7))
      (incf pos 2))
    (setf (state-pos s) pos (state-met s) nil))
  (dolist (c (state-components s)) (setf (comp-pred c) 0)))

(defun decode-scan (s scan ss se ah al)
  "Decode the entropy coded data of one scan of S, whose components are
SCAN, with the selection SS to SE and approximation AH, AL."
  (reset-bits s)
  (setf (state-eobrun s) 0 (state-met s) nil)
  (dolist (c (state-components s)) (setf (comp-pred c) 0))
  (let ((count 0) (interval (state-restart s)))
    (flet ((tick ()
             (when (and (plusp interval) (plusp count)
                        (zerop (mod count interval)))
               (restart-scan s))
             (incf count)))
      (if (= 1 (length scan))
          (let* ((c (first scan))
                 (bw (ceiling (comp-width c) 8))
                 (bh (ceiling (comp-height c) 8)))
            (dotimes (by bh)
              (dotimes (bx bw)
                (tick)
                (decode-block s c (comp-coefs c)
                              (* 64 (+ bx (* by (comp-bw c)))) ss se ah al)
                (when (and (state-met s) (zerop (state-count s))
                           (>= (state-pos s) (length (state-data s))))
                  (return-from decode-scan)))))
          (let* ((mcu-w (* 8 (state-hmax s))) (mcu-h (* 8 (state-vmax s)))
                 (mx (ceiling (state-width s) mcu-w))
                 (my (ceiling (state-height s) mcu-h)))
            (dotimes (row my)
              (dotimes (col mx)
                (tick)
                (dolist (c scan)
                  (dotimes (v (comp-v c))
                    (dotimes (h (comp-h c))
                      (let ((bx (+ (* col (comp-h c)) h))
                            (by (+ (* row (comp-v c)) v)))
                        (decode-block s c (comp-coefs c)
                                      (* 64 (+ bx (* by (comp-bw c))))
                                      ss se ah al)))))
                (when (and (state-met s) (zerop (state-count s))
                           (>= (state-pos s) (length (state-data s))))
                  (return-from decode-scan)))))))))

(defun read-sos (s start)
  "Read the scan header at START of S, decode the scan, and return the
place after the header."
  (let* ((data (state-data s)) (n (aref data start))
         (scan (loop :for i :below n
                     :for at := (+ start 1 (* 2 i))
                     :collect (let ((c (find (aref data at)
                                             (state-components s)
                                             :key #'comp-id)))
                                (unless c (fail "scan of a missing component"))
                                (let ((tt (aref data (1+ at))))
                                  (setf (comp-dc c)
                                        (aref (state-dc-tables s)
                                              (ash tt -4))
                                        (comp-ac c)
                                        (aref (state-ac-tables s)
                                              (logand 3 tt))))
                                c)))
         (at (+ start 1 (* 2 n)))
         (ss (aref data at)) (se (aref data (+ at 1)))
         (ah (ash (aref data (+ at 2)) -4))
         (al (logand 15 (aref data (+ at 2)))))
    (dolist (c scan)
      (unless (or (comp-dc c) (comp-ac c)) (fail "no Huffman tables")))
    (unless (state-progressive s) (setf ss 0 se 63 ah 0 al 0))
    (setf (state-pos s) (+ at 3))
    (decode-scan s scan ss (min se 63) ah al)
    (state-pos s)))

;;; Reading the file

(defun read-markers (s)
  "Read the segments of the file of S and decode the scans."
  (let* ((data (state-data s)) (pos 0) (n (length data)) (scans 0))
    (loop :while (and (< pos n) (not (and (= (aref data pos) 255)
                                          (= (aref data (min (1+ pos) (1- n)))
                                             #xD8))))
          :do (incf pos))
    (unless (< pos n) (fail "not a JPEG file"))
    (incf pos 2)
    (loop
      (loop :while (and (< pos n) (/= (aref data pos) 255)) :do (incf pos))
      (loop :while (and (< pos n) (= (aref data pos) 255)) :do (incf pos))
      (when (>= pos n) (return))
      (let* ((marker (aref data pos))
             (start (+ pos 3))
             (len (u16 data (1+ pos)))
             (end (min n (+ pos 1 len))))
        (incf pos)
        (cond
          ((or (= marker 0) (<= #xD0 marker #xD8) (= marker 1)) nil)
          ((= marker #xD9) (return))
          ((member marker '(#xC0 #xC1 #xC2))
           (read-sof s start (= marker #xC2))
           (setf pos end))
          ((member marker '(#xC3 #xC5 #xC6 #xC7 #xC9 #xCA #xCB #xCD #xCE
                            #xCF))
           (fail "this kind of JPEG is not read"))
          ((= marker #xC4) (read-dht s start end) (setf pos end))
          ((= marker #xDB) (read-dqt s start end) (setf pos end))
          ((= marker #xDD)
           (setf (state-restart s) (u16 data start) pos end))
          ((= marker #xEE)
           (when (and (>= (- end start) 12)
                      (equalp (subseq data start (+ start 5))
                              #(65 100 111 98 101)))
             (setf (state-adobe s) (aref data (+ start 11))))
           (setf pos end))
          ((= marker #xDA)
           (unless (state-components s) (fail "scan before the frame"))
           (setf pos (read-sos s start))
           (incf scans))
          (t (setf pos end)))))
    (unless (plusp scans) (fail "no scan"))))

;;; Pictures

(defvar *cosines*
  (let ((m (make-array '(8 8) :element-type 'double-float)))
    (dotimes (x 8 m)
      (dotimes (u 8)
        (setf (aref m x u)
              (* (if (zerop u) (sqrt 0.125d0) 0.5d0)
                 (cos (/ (* (+ (* 2 x) 1) u pi) 16d0)))))))
  "The cosines of the inverse transform, by sample and frequency.")

(defun idct-component (c table)
  "Return the samples of the component C, with the quantization TABLE, as
an octet vector of BW*8 by BH*8."
  (declare (optimize speed (safety 0)))
  (let* ((bw (comp-bw c)) (bh (comp-bh c)) (stride (* 8 bw))
         (out (make-octets (* stride 8 bh)))
         (coefs (comp-coefs c))
         (tmp (make-array 64 :element-type 'double-float))
         (cos *cosines*) (q table))
    (declare (type fixnum bw bh stride) (type coefs coefs)
             (type (simple-array double-float (64)) tmp)
             (type (simple-array double-float (8 8)) cos)
             (type simple-vector q))
    (dotimes (by bh)
      (dotimes (bx bw)
        (let* ((base (* 64 (+ bx (* by bw)))) (dc-only t))
          (declare (type fixnum base))
          (loop :for i :from 1 :below 64
                :do (when (/= 0 (aref coefs (+ base i)))
                      (setf dc-only nil) (return)))
          (if dc-only
              (let ((v (max 0 (min 255 (+ 128
                                          (round (/ (* (aref coefs base)
                                                       (the fixnum
                                                            (svref q 0)))
                                                    8d0)))))))
                (dotimes (y 8)
                  (dotimes (x 8)
                    (setf (aref out (+ (* 8 bx) x (* stride (+ (* 8 by) y))))
                          v))))
              (progn
                ;; rows: tmp[v][x] = sum over u of cos[x][u] * F[v][u]
                (dotimes (v 8)
                  (dotimes (x 8)
                    (let ((sum 0d0))
                      (declare (type double-float sum))
                      (dotimes (u 8)
                        (incf sum (* (aref cos x u)
                                     (float (* (aref coefs (+ base (* 8 v) u))
                                               (the fixnum
                                                    (svref q (+ (* 8 v) u))))
                                            1d0))))
                      (setf (aref tmp (+ (* 8 v) x)) sum))))
                (dotimes (x 8)
                  (dotimes (y 8)
                    (let ((sum 0d0))
                      (declare (type double-float sum))
                      (dotimes (v 8)
                        (incf sum (* (aref cos y v)
                                     (aref tmp (+ (* 8 v) x)))))
                      (setf (aref out (+ (* 8 bx) x
                                         (* stride (+ (* 8 by) y))))
                            (max 0 (min 255
                                        (+ 128 (the fixnum
                                                    (round sum))))))))))))))
    out))

(defun upsample (plane stride width height fx fy)
  "Return the PLANE, which has STRIDE bytes to a row and is WIDTH by HEIGHT
in use, enlarged FX times across and FY down, as a vector of the
enlarged width, and that width. The factors of two are done the way
libjpeg does by default."
  (declare (type octets plane) (type fixnum stride width height fx fy))
  (let* ((ow (* width fx)) (oh (* height fy))
         (out (make-octets (* ow oh))))
    (declare (type fixnum ow oh))
    (cond
      ((and (= fx 1) (= fy 1))
       (dotimes (y height)
         (replace out plane :start1 (* y width)
                            :start2 (* y stride)
                            :end2 (+ (* y stride) width))))
      ((and (= fx 2) (= fy 1) (> width 2))
       (dotimes (y height)
         (let ((in (* y stride)) (o (* y ow)))
           (setf (aref out o) (aref plane in))
           (setf (aref out (+ o 1))
                 (ash (+ (* 3 (aref plane in)) (aref plane (+ in 1)) 2) -2))
           (loop :for i :from 1 :below (1- width)
                 :do (let ((c (aref plane (+ in i))))
                       (setf (aref out (+ o (* 2 i)))
                             (ash (+ (* 3 c) (aref plane (+ in i -1)) 1) -2)
                             (aref out (+ o (* 2 i) 1))
                             (ash (+ (* 3 c) (aref plane (+ in i 1)) 2)
                                  -2))))
           (let ((i (1- width)))
             (setf (aref out (+ o (* 2 i)))
                   (ash (+ (* 3 (aref plane (+ in i)))
                           (aref plane (+ in i -1)) 1) -2)
                   (aref out (+ o (* 2 i) 1)) (aref plane (+ in i)))))))
      ((and (= fx 2) (= fy 2) (> width 2))
       (let ((sums (make-array width :element-type 'fixnum)))
         (dotimes (y height)
           (dotimes (half 2)
             (let* ((near (* y stride))
                    (far (* (max 0 (min (1- height) (if (zerop half)
                                                        (1- y)
                                                        (1+ y))))
                            stride))
                    (o (* (+ (* 2 y) half) ow)))
               (dotimes (i width)
                 (setf (aref sums i) (+ (* 3 (aref plane (+ near i)))
                                        (aref plane (+ far i)))))
               (setf (aref out o) (ash (+ (* 4 (aref sums 0)) 8) -4)
                     (aref out (+ o 1))
                     (ash (+ (* 3 (aref sums 0)) (aref sums 1) 7) -4))
               (loop :for i :from 1 :below (1- width)
                     :do (setf (aref out (+ o (* 2 i)))
                               (ash (+ (* 3 (aref sums i))
                                       (aref sums (1- i)) 8) -4)
                               (aref out (+ o (* 2 i) 1))
                               (ash (+ (* 3 (aref sums i))
                                       (aref sums (1+ i)) 7) -4)))
               (let ((i (1- width)))
                 (setf (aref out (+ o (* 2 i)))
                       (ash (+ (* 3 (aref sums i)) (aref sums (1- i)) 8) -4)
                       (aref out (+ o (* 2 i) 1))
                       (ash (+ (* 4 (aref sums i)) 7) -4))))))))
      (t
       (dotimes (y oh)
         (let ((in (* (floor y fy) stride)) (o (* y ow)))
           (dotimes (x ow)
             (setf (aref out (+ o x)) (aref plane (+ in (floor x fx)))))))))
    (values out ow)))

(declaim (inline clamp8))
(defun clamp8 (v)
  "Return the integer V held to 0 to 255."
  (declare (type fixnum v))
  (max 0 (min 255 v)))

(defun jpeg-size (data)
  "Return the width, height and number of components of the JPEG DATA
without decoding it, or NIL."
  (let ((n (length data)) (pos 2))
    (loop :while (< (+ pos 9) n)
          :do (unless (= (aref data pos) 255) (return nil))
              (let ((marker (aref data (1+ pos)))
                    (len (u16 data (+ pos 2))))
                (cond ((member marker '(#xC0 #xC1 #xC2))
                       (return (values (u16 data (+ pos 7))
                                       (u16 data (+ pos 5))
                                       (aref data (+ pos 9)))))
                      ((= marker #xD8) (incf pos 2))
                      (t (incf pos (+ 2 len))))))))

(defun decode-jpeg (data &key color-transform)
  "Decode the JPEG in DATA. Return the samples as an octet vector, row by
row with the components together, the width, the height and the number of
components. COLOR-TRANSFORM, from the PDF, is 0 or 1 or NIL; an Adobe
marker takes its place. Signal JPEG-ERROR when the file cannot be read."
  (unless (typep data 'octets) (fail "not bytes"))
  (let ((s (make-state :data data)))
    (handler-case (read-markers s)
      (jpeg-error (e)
        (unless (and (state-components s)
                     (some (lambda (c) (plusp (length (comp-coefs c))))
                           (state-components s))
                     (search "no scan" (jpeg-error-message e)))
          (error e)))
      (error (e)
        (declare (ignore e))
        (unless (state-components s) (fail "damaged file"))))
    (let* ((components (state-components s))
           (n (length components))
           (width (state-width s)) (height (state-height s))
           (planes
             (mapcar
              (lambda (c)
                (let* ((q (or (aref (state-quant s) (comp-tq c))
                              (make-array 64 :initial-element 1)))
                       (plane (idct-component c (coerce q 'simple-vector)))
                       (fx (floor (state-hmax s) (comp-h c)))
                       (fy (floor (state-vmax s) (comp-v c))))
                  (multiple-value-bind (up w)
                      (if (and (= 0 (mod (state-hmax s) (comp-h c)))
                               (= 0 (mod (state-vmax s) (comp-v c))))
                          (upsample plane (* 8 (comp-bw c)) (comp-width c)
                                    (comp-height c) fx fy)
                          (values plane (* 8 (comp-bw c))))
                    (cons up w))))
              components))
           (out (make-octets (* width height n)))
           (transform
             (cond ((state-adobe s) (state-adobe s))
                   ((and color-transform (= n 3)) color-transform)
                   ((and color-transform (= n 4) (= color-transform 1)) 2)
                   ((= n 3)
                    (if (equal (mapcar #'comp-id components) '(82 71 66))
                        0 1))
                   (t 0))))
      (flet ((sample (k x y)
               (let ((p (nth k planes)))
                 (aref (the octets (car p))
                       (+ x (* y (the fixnum (cdr p))))))))
        (declare (inline sample))
        (dotimes (y height)
          (dotimes (x width)
            (let ((o (* n (+ x (* y width)))))
              (case n
                (1 (setf (aref out o) (sample 0 x y)))
                (3 (let ((a (sample 0 x y)) (b (sample 1 x y))
                         (c (sample 2 x y)))
                     (if (zerop transform)
                         (setf (aref out o) a (aref out (+ o 1)) b
                               (aref out (+ o 2)) c)
                         (let ((cb (- b 128)) (cr (- c 128)))
                           (setf (aref out o)
                                 (clamp8 (round (+ a (* 1.402d0 cr))))
                                 (aref out (+ o 1))
                                 (clamp8 (round (- a (* 0.344136d0 cb)
                                                    (* 0.714136d0 cr))))
                                 (aref out (+ o 2))
                                 (clamp8 (round (+ a (* 1.772d0 cb)))))))))
                (4 (let ((a (sample 0 x y)) (b (sample 1 x y))
                         (c (sample 2 x y)) (k (sample 3 x y)))
                     (if (= transform 2)
                         (let ((cb (- b 128)) (cr (- c 128)))
                           (setf (aref out o)
                                 (- 255 (clamp8 (round (+ a (* 1.402d0 cr)))))
                                 (aref out (+ o 1))
                                 (- 255 (clamp8
                                         (round (- a (* 0.344136d0 cb)
                                                    (* 0.714136d0 cr)))))
                                 (aref out (+ o 2))
                                 (- 255 (clamp8
                                         (round (+ a (* 1.772d0 cb)))))
                                 (aref out (+ o 3)) k))
                         (setf (aref out o) a (aref out (+ o 1)) b
                               (aref out (+ o 2)) c (aref out (+ o 3)) k))))
                (t (dotimes (k n)
                     (setf (aref out (+ o k)) (sample k x y)))))))))
      (values out width height n))))
