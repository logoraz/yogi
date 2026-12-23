(defpackage :yogi/library/pdf-filter
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets
                #:octets
                #:zlib-inflate)
  (:export #:ascii-hex-decode
           #:ascii85-decode
           #:lzw-decode
           #:run-length-decode
           #:flate-decode
           #:apply-predictor
           #:decode-filter
           #:image-filter-p
           #:filter-name)
  (:documentation "The filters of PDF that make bytes from bytes: ASCIIHex,
ASCII85, LZW, RunLength and Flate, and the predictors that go with LZW and
Flate. Each takes the bytes and returns the bytes. The filters that make
pictures, DCT, CCITTFax, JBIG2 and JPX, are not here: DECODE-FILTER says so
by returning NIL for them, and the reader of images takes them.

Damaged data is read as far as it goes, as the readers of PDF do, and what
could be read is returned. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-filter)

;;; Code:

(defun grow (out)
  "Return a vector twice the size of OUT with what it holds."
  (let ((new (make-octets (max 64 (* 2 (length out))))))
    (replace new out)
    new))

(defun ascii-hex-decode (data)
  "Return the bytes that DATA, hex digits ended by >, stands for."
  (declare (type octets data))
  (let ((out (make-octets (1+ (floor (length data) 2))))
        (n 0) (high nil))
    (declare (type fixnum n))
    (loop :for byte :across data
          :do (let ((d (cond ((<= 48 byte 57) (- byte 48))
                             ((<= 65 byte 70) (- byte 55))
                             ((<= 97 byte 102) (- byte 87)))))
                (cond ((= byte 62) (return))
                      (d (if high
                             (progn (setf (aref out n) (+ (* 16 high) d))
                                    (incf n)
                                    (setf high nil))
                             (setf high d))))))
    (when high
      (setf (aref out n) (* 16 high))
      (incf n))
    (subseq out 0 n)))

(defun ascii85-decode (data)
  "Return the bytes that DATA, in base 85 and ended by ~>, stands for."
  (declare (type octets data))
  (let ((out (make-octets (+ 8 (* 4 (ceiling (length data) 5)))))
        (n 0) (group (make-array 5 :element-type 'fixnum)) (count 0)
        (start 0))
    (declare (type fixnum n count start))
    (when (and (>= (length data) 2) (= (aref data 0) 60)
               (= (aref data 1) 126))
      (setf start 2))
    (flet ((flush (count)
             (when (plusp count)
               (let ((value 0))
                 (dotimes (i 5)
                   (setf value (+ (* value 85)
                                  (if (< i count) (aref group i) 84))))
                 (dotimes (i (1- count))
                   (setf (aref out n)
                         (ldb (byte 8 (- 24 (* 8 i))) value))
                   (incf n))))))
      (loop :for i :from start :below (length data)
            :do (let ((byte (aref data i)))
                  (cond ((= byte 126) (return))
                        ((= byte 122)
                         (when (zerop count) (incf n 4)))
                        ((<= 33 byte 117)
                         (setf (aref group count) (- byte 33))
                         (incf count)
                         (when (= count 5)
                           (let ((value 0))
                             (dotimes (j 5)
                               (setf value (+ (* value 85) (aref group j))))
                             (dotimes (j 4)
                               (setf (aref out n)
                                     (ldb (byte 8 (- 24 (* 8 j))) value))
                               (incf n)))
                           (setf count 0))))))
      (flush count))
    (subseq out 0 n)))

(defun run-length-decode (data)
  "Return the bytes that the run lengths of DATA stand for."
  (declare (type octets data))
  (let ((out (make-octets (max 64 (* 2 (length data))))) (n 0) (i 0)
        (end (length data)))
    (declare (type fixnum n i end))
    (flet ((make-room (k) (loop :while (> (+ n k) (length out))
                           :do (setf out (grow out)))))
      (loop :while (< i end)
            :do (let ((length (aref data i)))
                  (incf i)
                  (cond ((= length 128) (return))
                        ((< length 128)
                         (let ((k (min (1+ length) (- end i))))
                           (make-room k)
                           (replace out data :start1 n :start2 i
                                             :end2 (+ i k))
                           (incf n k) (incf i k)))
                        (t
                         (when (< i end)
                           (let ((k (- 257 length)))
                             (make-room k)
                             (fill out (aref data i) :start n :end (+ n k))
                             (incf n k) (incf i))))))))
    (subseq out 0 n)))

(defun lzw-decode (data &key (early-change 1))
  "Return the bytes that the LZW codes of DATA stand for, with the code
length growing EARLY-CHANGE codes early, which is 1 unless the file says
0."
  (declare (type octets data) (type (integer 0 1) early-change))
  (let* ((table-prefix (make-array 4096 :element-type 'fixnum
                                        :initial-element -1))
         (table-byte (make-octets 4096))
         (table-length (make-array 4096 :element-type 'fixnum
                                        :initial-element 1))
         (next 258) (bits 9)
         (out (make-octets (max 256 (* 4 (length data))))) (n 0)
         (buffer 0) (count 0) (pos 0) (previous -1))
    (declare (type fixnum next bits n buffer count pos previous))
    (dotimes (i 256) (setf (aref table-byte i) i))
    (flet ((emit (code)
             ;; write the string of CODE, return its first byte
             (let* ((len (aref table-length code)))
               (loop :while (> (+ n len) (length out))
                     :do (setf out (grow out)))
               (let ((c code) (k (+ n len)))
                 (loop :while (>= c 0)
                       :do (decf k)
                           (setf (aref out k) (aref table-byte c)
                                 c (aref table-prefix c))))
               (incf n len)
               (aref out (- n len)))))
      (loop
        (loop :while (and (< count bits) (< pos (length data)))
              :do (setf buffer (logior (ash buffer 8) (aref data pos)))
                  (incf pos) (incf count 8))
        (when (< count bits) (return))
        (let ((code (ldb (byte bits (- count bits)) buffer)))
          (decf count bits)
          (setf buffer (ldb (byte count 0) buffer))
          (cond
            ((= code 256)
             (setf next 258 bits 9 previous -1))
            ((= code 257) (return))
            (t
             (cond
               ((< code next)
                (let ((first (emit code)))
                  (when (and (>= previous 0) (< next 4096))
                    (setf (aref table-prefix next) previous
                          (aref table-byte next) first
                          (aref table-length next)
                          (1+ (aref table-length previous)))
                    (incf next))))
               ((and (= code next) (>= previous 0) (< next 4096))
                ;; the string of the previous code and its first byte
                (let ((first (let ((c previous))
                               (loop :while (>= (aref table-prefix c) 0)
                                     :do (setf c (aref table-prefix c)))
                               (aref table-byte c))))
                  (setf (aref table-prefix next) previous
                        (aref table-byte next) first
                        (aref table-length next)
                        (1+ (aref table-length previous)))
                  (incf next)
                  (emit code)))
               (t (return)))
             (setf previous code)
             (setf bits (cond ((>= (+ next early-change) 2048) 12)
                              ((>= (+ next early-change) 1024) 11)
                              ((>= (+ next early-change) 512) 10)
                              (t 9)))))))
      (subseq out 0 n))))

(defun flate-decode (data)
  "Return the bytes that the zlib stream DATA stands for, as far as it can
be read."
  (values (zlib-inflate data)))

(defun paeth (a b c)
  "Return the one of A, B and C that is nearest A + B - C."
  (declare (type (unsigned-byte 8) a b c) (optimize speed (safety 0)))
  (let* ((p (- (+ a b) c))
         (pa (abs (- p a))) (pb (abs (- p b))) (pc (abs (- p c))))
    (declare (type fixnum p pa pb pc))
    (cond ((and (<= pa pb) (<= pa pc)) a)
          ((<= pb pc) b)
          (t c))))

(defun apply-predictor (data predictor columns colors bits)
  "Undo the predictor of the number PREDICTOR on DATA, a picture that is
COLUMNS wide, of COLORS values of BITS bits for a point. 1 is no predictor,
2 is that of TIFF, and 10 to 15 are those of PNG, which say what they are
in a byte at the start of each row."
  (declare (type octets data) (type fixnum predictor columns colors bits)
           (optimize speed (safety 0)))
  (cond
    ((<= predictor 1) data)
    (t
     (let* ((bpp (max 1 (ceiling (* colors bits) 8)))
            (row (ceiling (* colors bits columns) 8)))
       (declare (type fixnum bpp row))
       (cond
         ((= predictor 2)
          (let ((out (copy-seq data)))
            (when (= bits 8)
              (loop :for start :from 0 :below (length out) :by row
                    :do (loop :for i :from (+ start colors)
                                :below (min (length out) (+ start row))
                              :do (setf (aref out i)
                                        (logand 255 (+ (aref out i)
                                                       (aref out
                                                             (- i
                                                                colors))))))))
            out))
         (t
          (let* ((stride (1+ row))
                 (rows (ceiling (length data) stride))
                 (out (make-octets (* rows row))))
            (declare (type fixnum stride rows))
            (dotimes (r rows)
              (let* ((src (* r stride))
                     (dst (* r row))
                     (prev (- dst row))
                     (type (if (< src (length data)) (aref data src) 0))
                     (avail (min row (max 0 (- (length data) src 1)))))
                (declare (type fixnum src dst prev avail))
                (dotimes (i avail)
                  (let* ((raw (aref data (+ src 1 i)))
                         (left (if (>= i bpp) (aref out (+ dst i (- bpp))) 0))
                         (up (if (>= prev 0) (aref out (+ prev i)) 0))
                         (upleft (if (and (>= prev 0) (>= i bpp))
                                     (aref out (+ prev i (- bpp)))
                                     0)))
                    (declare (type (unsigned-byte 8) raw left up upleft))
                    (setf (aref out (+ dst i))
                          (logand 255
                                  (case type
                                    (0 raw)
                                    (1 (+ raw left))
                                    (2 (+ raw up))
                                    (3 (+ raw (ash (+ left up) -1)))
                                    (4 (+ raw (paeth left up upleft)))
                                    (t raw))))))))
            out)))))))

(defun filter-name (name)
  "Return the full name, as a keyword, of the filter that NAME, a keyword,
is for: the short names of inline images are the long ones."
  (case name
    (:|AHx| :|ASCIIHexDecode|)
    (:|A85| :|ASCII85Decode|)
    (:|LZW| :|LZWDecode|)
    (:|Fl| :|FlateDecode|)
    (:|RL| :|RunLengthDecode|)
    (:|CCF| :|CCITTFaxDecode|)
    (:|DCT| :|DCTDecode|)
    (t name)))

(defun image-filter-p (name)
  "True when NAME, a keyword, is the name of a filter that makes a picture."
  (member (filter-name name)
          '(:|DCTDecode| :|CCITTFaxDecode| :|JBIG2Decode| :|JPXDecode|)))

(defun decode-filter (name data &key (predictor 1) (columns 1) (colors 1)
                                  (bits 8) (early-change 1))
  "Run the filter NAME, a keyword, on DATA, with the parameters of it that
the stream has, and return the bytes. Return NIL for a filter that makes a
picture, and for one that is not known."
  (case (filter-name name)
    (:|ASCIIHexDecode| (ascii-hex-decode data))
    (:|ASCII85Decode| (ascii85-decode data))
    (:|RunLengthDecode| (run-length-decode data))
    (:|LZWDecode|
     (apply-predictor (lzw-decode data :early-change early-change)
                      predictor columns colors bits))
    (:|FlateDecode|
     (apply-predictor (flate-decode data) predictor columns colors bits))
    (:|Crypt| data)
    (t nil)))
