(defpackage :yogi/library/ccitt
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:export #:decode-ccitt
           #:ccitt-error)
  (:documentation "The CCITTFax filter of PDF: the codes of Group 3, one
dimensional and two dimensional, and Group 4, as the parameters K, Columns,
Rows, BlackIs1, EncodedByteAlign and EndOfLine of the filter say. The result
is one bit to a pixel, a row at a time and each row padded to a whole byte,
white as 1 and black as 0, as PDF has it, unless BlackIs1 is true. A row
that cannot be read is made from the one before, and the picture is cut
short where Group 4 data goes wrong. Nothing here needs yogi or a window."))

(in-package :yogi/library/ccitt)

;;; Code:

(define-condition ccitt-error (error)
  ((message :initarg :message :reader ccitt-error-message))
  (:report (lambda (condition stream)
             (format stream "CCITT: ~A" (ccitt-error-message condition))))
  (:documentation "Data that cannot be read as CCITT fax."))

(defvar *white-codes*
  '((0 . "00110101") (1 . "000111") (2 . "0111") (3 . "1000") (4 . "1011")
   (5 . "1100") (6 . "1110") (7 . "1111") (8 . "10011") (9 . "10100")
   (10 . "00111") (11 . "01000") (12 . "001000") (13 . "000011")
   (14 . "110100") (15 . "110101") (16 . "101010") (17 . "101011")
   (18 . "0100111") (19 . "0001100") (20 . "0001000") (21 . "0010111")
   (22 . "0000011") (23 . "0000100") (24 . "0101000") (25 . "0101011")
   (26 . "0010011") (27 . "0100100") (28 . "0011000") (29 . "00000010")
   (30 . "00000011") (31 . "00011010") (32 . "00011011")
   (33 . "00010010") (34 . "00010011") (35 . "00010100")
   (36 . "00010101") (37 . "00010110") (38 . "00010111")
   (39 . "00101000") (40 . "00101001") (41 . "00101010")
   (42 . "00101011") (43 . "00101100") (44 . "00101101")
   (45 . "00000100") (46 . "00000101") (47 . "00001010")
   (48 . "00001011") (49 . "01010010") (50 . "01010011")
   (51 . "01010100") (52 . "01010101") (53 . "00100100")
   (54 . "00100101") (55 . "01011000") (56 . "01011001")
   (57 . "01011010") (58 . "01011011") (59 . "01001010")
   (60 . "01001011") (61 . "00110010") (62 . "00110011")
   (63 . "00110100") (64 . "11011") (128 . "10010") (192 . "010111")
   (256 . "0110111") (320 . "00110110") (384 . "00110111")
   (448 . "01100100") (512 . "01100101") (576 . "01101000")
   (640 . "01100111") (704 . "011001100") (768 . "011001101")
   (832 . "011010010") (896 . "011010011") (960 . "011010100")
   (1024 . "011010101") (1088 . "011010110") (1152 . "011010111")
   (1216 . "011011000") (1280 . "011011001") (1344 . "011011010")
   (1408 . "011011011") (1472 . "010011000") (1536 . "010011001")
   (1600 . "010011010") (1664 . "011000") (1728 . "010011011")
   (1792 . "00000001000") (1856 . "00000001100") (1920 . "00000001101")
   (1984 . "000000010010") (2048 . "000000010011")
   (2112 . "000000010100") (2176 . "000000010101")
   (2240 . "000000010110") (2304 . "000000010111")
   (2368 . "000000011100") (2432 . "000000011101")
   (2496 . "000000011110") (2560 . "000000011111"))
  "The run lengths and codes of white runs, from T.4.")

(defvar *black-codes*
  '((0 . "0000110111") (1 . "010") (2 . "11") (3 . "10") (4 . "011")
   (5 . "0011") (6 . "0010") (7 . "00011") (8 . "000101") (9 . "000100")
   (10 . "0000100") (11 . "0000101") (12 . "0000111") (13 . "00000100")
   (14 . "00000111") (15 . "000011000") (16 . "0000010111")
   (17 . "0000011000") (18 . "0000001000") (19 . "00001100111")
   (20 . "00001101000") (21 . "00001101100") (22 . "00000110111")
   (23 . "00000101000") (24 . "00000010111") (25 . "00000011000")
   (26 . "000011001010") (27 . "000011001011") (28 . "000011001100")
   (29 . "000011001101") (30 . "000001101000") (31 . "000001101001")
   (32 . "000001101010") (33 . "000001101011") (34 . "000011010010")
   (35 . "000011010011") (36 . "000011010100") (37 . "000011010101")
   (38 . "000011010110") (39 . "000011010111") (40 . "000001101100")
   (41 . "000001101101") (42 . "000011011010") (43 . "000011011011")
   (44 . "000001010100") (45 . "000001010101") (46 . "000001010110")
   (47 . "000001010111") (48 . "000001100100") (49 . "000001100101")
   (50 . "000001010010") (51 . "000001010011") (52 . "000000100100")
   (53 . "000000110111") (54 . "000000111000") (55 . "000000100111")
   (56 . "000000101000") (57 . "000001011000") (58 . "000001011001")
   (59 . "000000101011") (60 . "000000101100") (61 . "000001011010")
   (62 . "000001100110") (63 . "000001100111") (64 . "0000001111")
   (128 . "000011001000") (192 . "000011001001") (256 . "000001011011")
   (320 . "000000110011") (384 . "000000110100") (448 . "000000110101")
   (512 . "0000001101100") (576 . "0000001101101")
   (640 . "0000001001010") (704 . "0000001001011")
   (768 . "0000001001100") (832 . "0000001001101")
   (896 . "0000001110010") (960 . "0000001110011")
   (1024 . "0000001110100") (1088 . "0000001110101")
   (1152 . "0000001110110") (1216 . "0000001110111")
   (1280 . "0000001010010") (1344 . "0000001010011")
   (1408 . "0000001010100") (1472 . "0000001010101")
   (1536 . "0000001011010") (1600 . "0000001011011")
   (1664 . "0000001100100") (1728 . "0000001100101")
   (1792 . "00000001000") (1856 . "00000001100") (1920 . "00000001101")
   (1984 . "000000010010") (2048 . "000000010011")
   (2112 . "000000010100") (2176 . "000000010101")
   (2240 . "000000010110") (2304 . "000000010111")
   (2368 . "000000011100") (2432 . "000000011101")
   (2496 . "000000011110") (2560 . "000000011111"))
  "The run lengths and codes of black runs, from T.4.")

(defun code-table (codes)
  "Return a table of the CODES, a list of run lengths and strings of bits,
that has for each code its length and value, as one number with a one in
front, as the key, and the run as the value."
  (let ((table (make-hash-table)))
    (dolist (item codes table)
      (let ((key 1))
        (loop :for ch :across (cdr item)
              :do (setf key (logior (ash key 1) (if (char= ch #\1) 1 0))))
        (setf (gethash key table) (car item))))))

(defvar *white-table* (code-table *white-codes*)
  "The white codes by key.")

(defvar *black-table* (code-table *black-codes*)
  "The black codes by key.")

(defstruct (reader (:copier nil))
  "The bits of DATA from the bit place POS, and the width COLUMNS."
  (data nil :type octets) (pos 0 :type fixnum))

(declaim (inline bit-at))
(defun bit-at (r pos)
  "Return the bit of R at the place POS, 0 past the end."
  (declare (type reader r) (type fixnum pos))
  (let ((byte (ash pos -3)) (data (reader-data r)))
    (if (< byte (length data))
        (logand 1 (ash (aref data byte) (- (logand pos 7) 7)))
        0)))

(defun end-p (r)
  "True when R has read all its bits."
  (>= (reader-pos r) (* 8 (length (reader-data r)))))

(defun get-bits (r n)
  "Take N bits of R and return them as a number."
  (let ((v 0))
    (dotimes (i n v)
      (setf v (logior (ash v 1) (bit-at r (reader-pos r))))
      (incf (reader-pos r)))))

(defun peek-bits (r n)
  "Return the next N bits of R without taking them."
  (let ((v 0) (pos (reader-pos r)))
    (dotimes (i n v)
      (setf v (logior (ash v 1) (bit-at r (+ pos i)))))))

(defun read-code (r table)
  "Take the next code of TABLE from R and return its run, or NIL when no
code fits in 13 bits."
  (let ((key 1) (start (reader-pos r)))
    (dotimes (i 13)
      (setf key (logior (ash key 1) (bit-at r (+ start i))))
      (let ((run (gethash key table)))
        (when run
          (setf (reader-pos r) (+ start i 1))
          (return-from read-code run))))
    nil))

(defun read-run (r black)
  "Read the runs of one color, the make up codes and the end one, and
return their sum, or NIL when the data is bad."
  (let ((table (if black *black-table* *white-table*)) (total 0))
    (loop
      (let ((run (read-code r table)))
        (unless run (return nil))
        (incf total run)
        (when (< run 64) (return total))))))

(defun skip-eol (r)
  "Take a fill of zeros and an end of line code from R when there is one
next. Return true when it was there."
  (let ((pos (reader-pos r)) (zeros 0))
    (loop :while (and (< pos (* 8 (length (reader-data r))))
                      (zerop (bit-at r pos)))
          :do (incf zeros) (incf pos))
    (when (and (>= zeros 11) (< pos (* 8 (length (reader-data r)))))
      (setf (reader-pos r) (1+ pos))
      t)))

(defun align (r)
  "Move R on to the next byte."
  (setf (reader-pos r) (* 8 (ceiling (reader-pos r) 8))))

;;; Rows

(defun changes-1d (r columns)
  "Read one row in the one dimensional code and return its changes, a
list of the places where the color turns, or :ERROR."
  (let ((x 0) (black nil) (changes '()))
    (loop :while (< x columns)
          :do (let ((run (read-run r black)))
                (unless run (return-from changes-1d :error))
                (incf x run)
                (when (> x columns) (setf x columns))
                (push x changes)
                (setf black (not black))))
    (nreverse changes)))

(defun changes-2d (r columns reference)
  "Read one row in the two dimensional code, against the changes of the
REFERENCE row, and return the changes of this one, or :ERROR."
  (let* ((ref (coerce reference 'simple-vector))
         (n (length ref))
         (a0 -1) (black nil) (changes '()) (i 0))
    (labels ((b1 ()
               ;; the first change right of a0 to the other color
               (loop :while (and (> i 0) (> (svref ref (1- i)) a0))
                     :do (decf i))
               (loop :while (and (< i n)
                                 (or (<= (svref ref i) a0)
                                     (if black (evenp i) (oddp i))))
                     :do (incf i))
               (if (< i n) (svref ref i) columns))
             (b2 ()
               (if (< (1+ i) n) (svref ref (1+ i)) columns))
             (put (x)
               (setf x (max (max a0 0) (min columns x)))
               (push x changes)))
      (loop :while (< a0 columns)
            :do (let ((b1 (b1)))
                  (cond
                    ((= 1 (peek-bits r 1))
                     (get-bits r 1)
                     (put b1) (setf a0 (car changes) black (not black)))
                    ((= 3 (peek-bits r 3))
                     (get-bits r 3)
                     (put (1+ b1)) (setf a0 (car changes) black (not black)))
                    ((= 2 (peek-bits r 3))
                     (get-bits r 3)
                     (put (1- b1)) (setf a0 (car changes) black (not black)))
                    ((= 1 (peek-bits r 3))
                     (get-bits r 3)
                     (let* ((start (max a0 0))
                            (run1 (read-run r black))
                            (run2 (and run1 (read-run r (not black)))))
                       (unless run2 (return-from changes-2d :error))
                       (put (+ start run1))
                       (put (+ start run1 run2))
                       (setf a0 (car changes))))
                    ((= 1 (peek-bits r 4))
                     (get-bits r 4)
                     (let ((b2 (b2)))
                       (setf a0 b2)))
                    ((= 3 (peek-bits r 6))
                     (get-bits r 6)
                     (put (+ b1 2)) (setf a0 (car changes) black (not black)))
                    ((= 2 (peek-bits r 6))
                     (get-bits r 6)
                     (put (- b1 2)) (setf a0 (car changes) black (not black)))
                    ((= 3 (peek-bits r 7))
                     (get-bits r 7)
                     (put (+ b1 3)) (setf a0 (car changes) black (not black)))
                    ((= 2 (peek-bits r 7))
                     (get-bits r 7)
                     (put (- b1 3)) (setf a0 (car changes) black (not black)))
                    (t (return-from changes-2d :error)))))
      (nreverse changes))))

(defun store-row (out row changes columns black-is-1)
  "Write the pixels of the row ROW of OUT, as the CHANGES, places where the
color turns, say. White is 1 unless BLACK-IS-1."
  (let* ((stride (ceiling columns 8)) (base (* row stride)))
    (unless black-is-1
      (dotimes (i stride) (setf (aref out (+ base i)) 255)))
    (loop :for (from to) :on changes :by #'cddr
          :do (loop :for x :from from :below (min columns (or to columns))
                    :do (let ((at (+ base (ash x -3)))
                              (mask (ash 128 (- (logand x 7)))))
                          (setf (aref out at)
                                (if black-is-1
                                    (logior (aref out at) mask)
                                    (logandc2 (aref out at) mask))))))))

(defun decode-ccitt (data &key (k 0) (columns 1728) (rows 0)
                            (black-is-1 nil) (byte-align nil))
  "Decode the CCITT fax DATA and return the bytes of the picture, and how
many rows were read, and how many bytes were taken, with the end of block
code of Group 4 when it is there. K is the parameter of the same name:
below 0 for Group 4, 0 for Group 3 in one dimension, above 0 for Group 3
with both.
ROWS is the number of rows when it is known, or 0."
  (unless (typep data 'octets) (error 'ccitt-error :message "not bytes"))
  (when (or (<= columns 0) (> columns 100000))
    (error 'ccitt-error :message "bad width"))
  (let* ((r (make-reader :data data))
         (stride (ceiling columns 8))
         (limit (if (plusp rows) rows 100000))
         (out (make-octets (* stride (if (plusp rows) rows 1024))))
         (previous '()) (row 0))
    (flet ((ensure-rows (n)
             (when (> (* stride n) (length out))
               (let ((bigger (make-octets (max (* stride n)
                                               (* 2 (length out))))))
                 (replace bigger out)
                 (setf out bigger)))))
      (loop :while (and (< row limit) (not (end-p r)))
            :do
               (when byte-align (align r))
               (let ((changes nil) (one-d (zerop k)))
                 (cond
                   ((minusp k)
                    (when (= #x001001 (peek-bits r 24)) (return))
                    (setf one-d nil))
                   (t
                    (skip-eol r)
                    (when (plusp k)
                      (setf one-d (= 1 (get-bits r 1))))))
                 (when (end-p r) (return))
                 (setf changes (if one-d
                                   (changes-1d r columns)
                                   (changes-2d r columns previous)))
                 (when (eq changes :error)
                   (if (minusp k)
                       (return)
                       (progn
                         ;; find the next end of line and repeat the row
                         (loop :until (or (end-p r)
                                          (= 1 (peek-bits r 12)))
                               :do (incf (reader-pos r)))
                         (setf changes previous))))
                 (ensure-rows (1+ row))
                 (store-row out row changes columns black-is-1)
                 (setf previous changes)
                 (incf row)))
      (when (and (minusp k) (not (end-p r))
                 (= #x001001 (peek-bits r 24)))
        (get-bits r 24))
      (when (plusp rows)
        (ensure-rows rows)
        (unless black-is-1
          (loop :for i :from (* stride row) :below (* stride rows)
                :do (setf (aref out i) 255))))
      (align r)
      (values (subseq out 0 (* stride (max row rows))) row
              (min (length data) (ash (reader-pos r) -3))))))
