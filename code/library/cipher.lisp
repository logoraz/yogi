(defpackage :yogi/library/cipher
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:export #:rc4
           #:aes-cbc-decrypt
           #:aes-cbc-encrypt
           #:aes-cbc-decrypt-padded)
  (:documentation "The ciphers that the encryption of PDF uses: RC4, and AES
with keys of 128, 192 or 256 bits in the cipher block chaining mode. A
cipher takes the key and the bytes and returns bytes. Nothing here needs
yogi or a window."))

(in-package :yogi/library/cipher)

;;; Code:

(defun rc4 (key data)
  "Return DATA put through RC4 with KEY. The same call encrypts and
decrypts."
  (let ((s (make-array 256)) (out (make-octets (length data)))
        (j 0) (n (length key)))
    (dotimes (i 256) (setf (aref s i) i))
    (dotimes (i 256)
      (setf j (mod (+ j (aref s i) (aref key (mod i n))) 256))
      (rotatef (aref s i) (aref s j)))
    (let ((i 0))
      (setf j 0)
      (dotimes (k (length data) out)
        (setf i (mod (1+ i) 256)
              j (mod (+ j (aref s i)) 256))
        (rotatef (aref s i) (aref s j))
        (setf (aref out k)
              (logxor (aref data k)
                      (aref s (mod (+ (aref s i) (aref s j)) 256))))))))

;;; AES

(defun gmul (a b)
  "Return the product of A and B in the field of AES."
  (let ((p 0))
    (dotimes (i 8 p)
      (when (logbitp 0 b) (setf p (logxor p a)))
      (let ((hi (logbitp 7 a)))
        (setf a (logand 255 (ash a 1)))
        (when hi (setf a (logxor a #x1b))))
      (setf b (ash b -1)))))

(defvar *sbox*
  (let ((box (make-array 256)) (p 1) (q 1))
    (loop
      (setf p (logand 255 (logxor p (ash p 1)
                                  (if (logbitp 7 p) #x1b 0))))
      (setf q (logxor q (ash q 1)))
      (setf q (logxor q (ash q 2)))
      (setf q (logxor q (ash q 4)))
      (setf q (logand 255 q))
      (when (logbitp 7 q) (setf q (logxor q #x09)))
      (let ((x (logxor q
                       (logand 255 (logior (ash q 1) (ash q -7)))
                       (logand 255 (logior (ash q 2) (ash q -6)))
                       (logand 255 (logior (ash q 3) (ash q -5)))
                       (logand 255 (logior (ash q 4) (ash q -4))))))
        (setf (aref box p) (logxor x #x63)))
      (when (= p 1) (return)))
    (setf (aref box 0) #x63)
    box)
  "The substitution box of AES.")

(defvar *inverse-sbox*
  (let ((box (make-array 256)))
    (dotimes (i 256 box) (setf (aref box (aref *sbox* i)) i)))
  "The inverse of the substitution box.")

(defun expand-key (key)
  "Return the round keys of KEY, as a vector of 4 byte words, and the
number of rounds."
  (let* ((nk (floor (length key) 4))
         (rounds (+ nk 6))
         (w (make-array (* 4 (1+ rounds))))
         (rcon 1))
    (dotimes (i nk)
      (setf (aref w i) (subseq key (* 4 i) (* 4 (1+ i)))))
    (loop :for i :from nk :below (length w)
          :do (let ((temp (copy-seq (aref w (1- i)))))
                (cond ((zerop (mod i nk))
                       (setf temp (vector (aref temp 1) (aref temp 2)
                                          (aref temp 3) (aref temp 0)))
                       (dotimes (k 4)
                         (setf (aref temp k) (aref *sbox* (aref temp k))))
                       (setf (aref temp 0) (logxor (aref temp 0) rcon)
                             rcon (gmul rcon 2)))
                      ((and (> nk 6) (= (mod i nk) 4))
                       (dotimes (k 4)
                         (setf (aref temp k) (aref *sbox* (aref temp k))))))
                (setf (aref w i)
                      (map 'vector #'logxor (aref w (- i nk)) temp))))
    (values w rounds)))

(defun add-round-key (state w round)
  "Put the key of ROUND from W into STATE, a vector of 16 bytes."
  (dotimes (c 4)
    (dotimes (r 4)
      (setf (aref state (+ (* 4 c) r))
            (logxor (aref state (+ (* 4 c) r))
                    (aref (aref w (+ (* 4 round) c)) r))))))

(defun encrypt-block (w rounds block)
  "Return the 16 bytes of BLOCK encrypted with the round keys W."
  (let ((s (copy-seq block)))
    (add-round-key s w 0)
    (loop :for round :from 1 :to rounds
          :do (dotimes (i 16) (setf (aref s i) (aref *sbox* (aref s i))))
              (let ((old (copy-seq s)))
                (dotimes (c 4)
                  (dotimes (r 4)
                    (setf (aref s (+ (* 4 c) r))
                          (aref old (+ (* 4 (mod (+ c r) 4)) r))))))
              (when (< round rounds)
                (dotimes (c 4)
                  (let ((a0 (aref s (* 4 c))) (a1 (aref s (+ 1 (* 4 c))))
                        (a2 (aref s (+ 2 (* 4 c))))
                        (a3 (aref s (+ 3 (* 4 c)))))
                    (setf (aref s (* 4 c))
                          (logxor (gmul a0 2) (gmul a1 3) a2 a3)
                          (aref s (+ 1 (* 4 c)))
                          (logxor a0 (gmul a1 2) (gmul a2 3) a3)
                          (aref s (+ 2 (* 4 c)))
                          (logxor a0 a1 (gmul a2 2) (gmul a3 3))
                          (aref s (+ 3 (* 4 c)))
                          (logxor (gmul a0 3) a1 a2 (gmul a3 2))))))
              (add-round-key s w round))
    s))

(defvar *mul-tables*
  (let ((tables (make-array 4)))
    (loop :for k :from 0 :for factor :in '(9 11 13 14)
          :do (let ((table (make-array 256)))
                (dotimes (i 256) (setf (aref table i) (gmul i factor)))
                (setf (aref tables k) table)))
    tables)
  "The products by 9, 11, 13 and 14 of AES.")

(defun decrypt-block (w rounds block)
  "Return the 16 bytes of BLOCK decrypted with the round keys W."
  (let ((s (copy-seq block)) (m9 (aref *mul-tables* 0))
        (m11 (aref *mul-tables* 1)) (m13 (aref *mul-tables* 2))
        (m14 (aref *mul-tables* 3)))
    (add-round-key s w rounds)
    (loop :for round :from (1- rounds) :downto 0
          :do (let ((old (copy-seq s)))
                (dotimes (c 4)
                  (dotimes (r 4)
                    (setf (aref s (+ (* 4 (mod (+ c r) 4)) r))
                          (aref old (+ (* 4 c) r))))))
              (dotimes (i 16)
                (setf (aref s i) (aref *inverse-sbox* (aref s i))))
              (add-round-key s w round)
              (when (plusp round)
                (dotimes (c 4)
                  (let ((a0 (aref s (* 4 c))) (a1 (aref s (+ 1 (* 4 c))))
                        (a2 (aref s (+ 2 (* 4 c))))
                        (a3 (aref s (+ 3 (* 4 c)))))
                    (setf (aref s (* 4 c))
                          (logxor (aref m14 a0) (aref m11 a1) (aref m13 a2)
                                  (aref m9 a3))
                          (aref s (+ 1 (* 4 c)))
                          (logxor (aref m9 a0) (aref m14 a1) (aref m11 a2)
                                  (aref m13 a3))
                          (aref s (+ 2 (* 4 c)))
                          (logxor (aref m13 a0) (aref m9 a1) (aref m14 a2)
                                  (aref m11 a3))
                          (aref s (+ 3 (* 4 c)))
                          (logxor (aref m11 a0) (aref m13 a1) (aref m9 a2)
                                  (aref m14 a3)))))))
    s))

(defun aes-cbc-decrypt (key iv data)
  "Return DATA, a whole number of blocks, decrypted with KEY in the
chaining mode, from the vector IV, with no padding taken off."
  (multiple-value-bind (w rounds) (expand-key key)
    (let* ((n (* 16 (floor (length data) 16)))
           (out (make-octets n))
           (previous iv))
      (loop :for at :from 0 :below n :by 16
            :do (let* ((block (subseq data at (+ at 16)))
                       (plain (decrypt-block w rounds block)))
                  (dotimes (i 16)
                    (setf (aref out (+ at i))
                          (logxor (aref plain i) (aref previous i))))
                  (setf previous block)))
      out)))

(defun aes-cbc-encrypt (key iv data)
  "Return DATA, a whole number of blocks, encrypted with KEY in the
chaining mode from the vector IV, with no padding put on."
  (multiple-value-bind (w rounds) (expand-key key)
    (let* ((n (* 16 (floor (length data) 16)))
           (out (make-octets n))
           (previous iv))
      (loop :for at :from 0 :below n :by 16
            :do (let ((block (make-octets 16)))
                  (dotimes (i 16)
                    (setf (aref block i)
                          (logxor (aref data (+ at i)) (aref previous i))))
                  (setf previous (encrypt-block w rounds block))
                  (replace out previous :start1 at)))
      out)))

(defun aes-cbc-decrypt-padded (key data)
  "Return DATA that has its 16 byte IV in front, decrypted with KEY, with
the padding of the last block taken off. Return an empty vector when DATA
is too short."
  (if (< (length data) 32)
      (make-octets 0)
      (let* ((plain (aes-cbc-decrypt key (subseq data 0 16)
                                     (subseq data 16)))
             (n (length plain))
             (pad (if (plusp n) (aref plain (1- n)) 0)))
        (if (<= 1 pad 16)
            (subseq plain 0 (- n pad))
            plain))))
