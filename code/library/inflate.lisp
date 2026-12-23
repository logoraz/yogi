(defpackage :yogi/library/inflate
  (:use :cl)
  (:export #:inflate
           #:zlib-inflate
           #:octets
           #:make-octets)
  (:documentation "DEFLATE, the compression that PDF calls FlateDecode,
and the zlib wrapper that goes around it. Written for speed on the sizes of
a page: the bits are kept in a word, and a code is read with one look in a
table that has all its bits, so that there is no loop for each bit.

A damaged or cut short stream is not an error here, as the readers of PDF
are not strict: what was decoded before the damage is returned, with a
second value that says whether the end of the data was reached. Nothing
here needs yogi or a window."))

(in-package :yogi/library/inflate)

;;; Code:

(deftype octets ()
  "A vector of bytes."
  '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size)
  "Return a vector of SIZE zero bytes."
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(declaim (type (simple-array (unsigned-byte 16) (29)) +length-base+
               +length-extra+)
         (type (simple-array (unsigned-byte 16) (30)) +distance-base+
               +distance-extra+))

(sb-ext:defglobal +length-base+
  (coerce '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83
            99 115 131 163 195 227 258)
          '(simple-array (unsigned-byte 16) (29))))

(sb-ext:defglobal +length-extra+
  (coerce '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0)
          '(simple-array (unsigned-byte 16) (29))))

(sb-ext:defglobal +distance-base+
  (coerce '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769
            1025 1537 2049 3073 4097 6145 8193 12289 16385 24577)
          '(simple-array (unsigned-byte 16) (30))))

(sb-ext:defglobal +distance-extra+
  (coerce '(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12
            13 13)
          '(simple-array (unsigned-byte 16) (30))))

(sb-ext:defglobal +order+
  (coerce '(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15)
          '(simple-array (unsigned-byte 8) (19))))

(defun reverse-bits (value count)
  "Return the COUNT low bits of VALUE in the opposite order."
  (declare (type (unsigned-byte 16) value) (type (integer 0 16) count))
  (let ((result 0))
    (declare (type (unsigned-byte 16) result))
    (dotimes (i count result)
      (setf result (logior (ash result 1) (logand (ash value (- i)) 1))))))

(defun build-table (lengths start count)
  "Return a table for the code of the COUNT lengths in LENGTHS from START,
and the number of bits that it is looked up with. An entry holds the length
of a code in the low 4 bits and its symbol above them, or is 0 where no code
is. Return NIL if the lengths are over full."
  (declare (type (simple-array (unsigned-byte 8) (*)) lengths)
           (type fixnum start count)
           (optimize speed (safety 0)))
  (let ((counts (make-array 16 :element-type 'fixnum :initial-element 0))
        (next (make-array 16 :element-type 'fixnum :initial-element 0))
        (maxlen 0))
    (declare (type (integer 0 15) maxlen))
    (dotimes (i count)
      (let ((len (aref lengths (+ start i))))
        (incf (aref counts len))
        (when (> len maxlen) (setf maxlen len))))
    (setf (aref counts 0) 0)
    (when (zerop maxlen)
      (return-from build-table (values (make-array 2 :element-type
                                                      '(unsigned-byte 32)
                                                      :initial-element 0)
                                       1)))
    (let ((code 0))
      (declare (type fixnum code))
      (loop :for bits :from 1 :to 15
            :do (setf code (ash (+ code (aref counts (1- bits))) 1)
                      (aref next bits) code)))
    (let* ((size (ash 1 maxlen))
           (table (make-array size :element-type '(unsigned-byte 32)
                                   :initial-element 0)))
      (declare (type fixnum size))
      (dotimes (symbol count)
        (let ((len (aref lengths (+ start symbol))))
          (when (plusp len)
            (let ((code (aref next len)))
              (incf (aref next len))
              (when (>= code (ash 1 len))
                (return-from build-table nil))
              (let ((step (ash 1 len))
                    (index (reverse-bits code len))
                    (entry (logior (ash symbol 4) len)))
                (declare (type fixnum step index))
                (loop :while (< index size)
                      :do (setf (aref table index) entry)
                          (incf index step)))))))
      (values table maxlen))))

(sb-ext:defglobal +fixed-literals+ nil)
(sb-ext:defglobal +fixed-distances+ nil)

(defun fixed-tables ()
  "Return the tables of the fixed code, and their bits, as four values."
  (unless +fixed-literals+
    (let ((lengths (make-octets 288)))
      (fill lengths 8 :start 0 :end 144)
      (fill lengths 9 :start 144 :end 256)
      (fill lengths 7 :start 256 :end 280)
      (fill lengths 8 :start 280 :end 288)
      (setf +fixed-literals+ (multiple-value-list
                              (build-table lengths 0 288))))
    (let ((lengths (make-octets 30)))
      (fill lengths 5)
      (setf +fixed-distances+ (multiple-value-list
                               (build-table lengths 0 30)))))
  (values (first +fixed-literals+) (second +fixed-literals+)
          (first +fixed-distances+) (second +fixed-distances+)))

(defun inflate (data &key (start 0) (end (length data)))
  "Decode the raw DEFLATE stream in DATA between START and END. Return the
bytes, and true as a second value if the final block was read to its end,
which is NIL for data that ends early or is damaged, whose bytes up to that
point are returned."
  (declare (type octets data) (type fixnum start end)
           (optimize speed (safety 0)))
  (let* ((out (make-octets (max 256 (* 4 (- end start)))))
         (out-pos 0)
         (pos start)
         (bitbuf 0)
         (bitcnt 0)
         (phantom 0))
    (declare (type octets out) (type fixnum out-pos pos bitcnt phantom)
             (type (unsigned-byte 62) bitbuf))
    (macrolet ((need (n)
                 `(loop :while (< bitcnt ,n)
                        :do (if (< pos end)
                                (setf bitbuf (logior bitbuf
                                                     (the (unsigned-byte 62)
                                                          (ash (aref data pos)
                                                               bitcnt)))
                                      pos (1+ pos))
                                (incf phantom))
                            (incf bitcnt 8)))
               (take (n)
                 `(prog1 (logand bitbuf (1- (ash 1 ,n)))
                    (setf bitbuf (ash bitbuf (- ,n)))
                    (decf bitcnt ,n)))
               (past-end-p ()
                 `(< bitcnt (* 8 phantom)))
               (ensure-room (n)
                 `(when (> (+ out-pos ,n) (length out))
                    (let ((new (make-octets (max (+ out-pos ,n)
                                                 (* 2 (length out))))))
                      (replace new out :end2 out-pos)
                      (setf out new))))
               (finish (complete)
                 `(return-from inflate
                    (values (subseq out 0 out-pos) ,complete))))
      (flet ((decode (table bits)
               (declare (type (simple-array (unsigned-byte 32) (*)) table)
                        (type (integer 1 15) bits))
               (need bits)
               (let ((entry (aref table (logand bitbuf (1- (ash 1 bits))))))
                 (declare (type (unsigned-byte 32) entry))
                 (let ((len (logand entry 15)))
                   (if (zerop len)
                       -1
                       (progn (setf bitbuf (ash bitbuf (- len)))
                              (decf bitcnt len)
                              (ash entry -4)))))))
        (declare (inline decode))
        (loop
          (need 3)
          (when (past-end-p) (finish nil))
          (let ((final (take 1))
                (type (take 2)))
            (declare (type fixnum final type))
            (case type
              (0
               ;; stored: drop the bits to the byte, then LEN and NLEN
               (let ((drop (logand bitcnt 7)))
                 (take drop))
               (need 32)
               (when (past-end-p) (finish nil))
               (let ((len (take 16)))
                 (declare (type fixnum len))
                 (take 16)
                 ;; the bytes left in the bit buffer come first
                 (ensure-room len)
                 (dotimes (i len)
                   (when (and (zerop bitcnt) (>= pos end)) (finish nil))
                   (need 8)
                   (setf (aref out out-pos) (take 8))
                   (incf out-pos))))
              ((1 2)
               (multiple-value-bind (ltable lbits dtable dbits)
                   (if (= type 1)
                       (fixed-tables)
                       (let ((hlit 0) (hdist 0) (hclen 0))
                         (declare (type fixnum hlit hdist hclen))
                         (need 14)
                         (setf hlit (+ 257 (take 5))
                               hdist (+ 1 (take 5))
                               hclen (+ 4 (take 4)))
                         (let ((cl (make-octets 19))
                               (lengths (make-octets 320)))
                           (dotimes (i hclen)
                             (need 3)
                             (setf (aref cl (aref +order+ i)) (take 3)))
                           (multiple-value-bind (ctable cbits)
                               (build-table cl 0 19)
                             (unless ctable (finish nil))
                             (let ((i 0) (total (+ hlit hdist)))
                               (declare (type fixnum i total))
                               (loop :while (< i total)
                                     :do (let ((sym (decode ctable cbits)))
                                           (declare (type fixnum sym))
                                           (when (or (< sym 0)
                                                     (past-end-p))
                                             (finish nil))
                                           (cond
                                             ((< sym 16)
                                              (setf (aref lengths i) sym)
                                              (incf i))
                                             (t
                                              (let ((rep 0) (val 0))
                                                (declare (type fixnum rep
                                                               val))
                                                (case sym
                                                  (16 (when (zerop i)
                                                        (finish nil))
                                                   (need 2)
                                                   (setf val (aref lengths
                                                                   (1- i))
                                                         rep (+ 3 (take 2))))
                                                  (17 (need 3)
                                                   (setf rep (+ 3 (take 3))))
                                                  (t (need 7)
                                                   (setf rep
                                                         (+ 11 (take 7)))))
                                                (when (> (+ i rep) total)
                                                  (finish nil))
                                                (dotimes (k rep)
                                                  (setf (aref lengths i) val)
                                                  (incf i)))))))))
                           (multiple-value-bind (lt lb)
                               (build-table lengths 0 hlit)
                             (multiple-value-bind (dt db)
                                 (build-table lengths hlit hdist)
                               (unless (and lt dt) (finish nil))
                               (values lt lb dt db))))))
                 (declare (type (simple-array (unsigned-byte 32) (*))
                                ltable dtable)
                          (type (integer 1 15) lbits dbits))
                 (loop
                   (let ((sym (decode ltable lbits)))
                     (declare (type fixnum sym))
                     (when (or (< sym 0) (past-end-p)) (finish nil))
                     (cond
                       ((< sym 256)
                        (ensure-room 1)
                        (setf (aref out out-pos) sym)
                        (incf out-pos))
                       ((= sym 256) (return))
                       (t
                        (let ((i (- sym 257)))
                          (declare (type fixnum i))
                          (when (>= i 29) (finish nil))
                          (need 5)
                          (let ((len (+ (aref +length-base+ i)
                                        (take (aref +length-extra+ i))))
                                (dsym (decode dtable dbits)))
                            (declare (type fixnum len dsym))
                            (when (or (< dsym 0) (>= dsym 30))
                              (finish nil))
                            (need 13)
                            (let ((dist (+ (aref +distance-base+ dsym)
                                           (take (aref +distance-extra+
                                                       dsym)))))
                              (declare (type fixnum dist))
                              (when (or (> dist out-pos) (past-end-p))
                                (finish nil))
                              (ensure-room len)
                              (let ((from (- out-pos dist)))
                                (declare (type fixnum from))
                                (dotimes (k len)
                                  (setf (aref out (+ out-pos k))
                                        (aref out (+ from k)))))
                              (incf out-pos len))))))))))
              (t (finish nil)))
            (when (= final 1) (finish t))))))))

(defun zlib-inflate (data &key (start 0) (end (length data)))
  "Decode the zlib stream in DATA between START and END, which is DEFLATE
after two bytes of header. The checksum at its end is not checked. Return
what INFLATE does. Data with no good header is tried as raw DEFLATE."
  (declare (type octets data))
  (if (and (>= (- end start) 2)
           (= 8 (logand (aref data start) 15))
           (zerop (mod (+ (* 256 (aref data start)) (aref data (1+ start)))
                       31)))
      (inflate data :start (+ start 2 (if (logbitp 5 (aref data (1+ start)))
                                          4
                                          0))
                    :end end)
      (inflate data :start start :end end)))
