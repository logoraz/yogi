(defpackage :yogi/library/digest
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:export #:md5
           #:sha256
           #:sha384
           #:sha512)
  (:documentation "The hash functions that the encryption of PDF uses: MD5,
SHA-256, SHA-384 and SHA-512. Each takes a vector of bytes and returns the
digest as a vector of bytes. Nothing here needs yogi or a window."))

(in-package :yogi/library/digest)

;;; Code:

(deftype u32 () '(unsigned-byte 32))
(deftype u64 () '(unsigned-byte 64))

(defmacro m32 (form)
  "Return FORM reduced to 32 bits."
  `(logand #xFFFFFFFF ,form))

(defmacro m64 (form)
  "Return FORM reduced to 64 bits."
  `(logand #xFFFFFFFFFFFFFFFF ,form))

(declaim (inline rol32 ror32 ror64))
(defun rol32 (x n)
  "Rotate the 32 bit X left by N."
  (declare (type u32 x) (type (integer 0 31) n))
  (m32 (logior (ash x n) (ash x (- n 32)))))

(defun ror32 (x n)
  "Rotate the 32 bit X right by N."
  (declare (type u32 x) (type (integer 0 31) n))
  (m32 (logior (ash x (- n)) (ash x (- 32 n)))))

(defun ror64 (x n)
  "Rotate the 64 bit X right by N."
  (declare (type u64 x) (type (integer 0 63) n))
  (m64 (logior (ash x (- n)) (ash x (- 64 n)))))

(defun pad-message (data block-size length-size big-endian)
  "Return DATA with the one bit, the zeros, and the length in bits, as
the hash functions have it, so that it is a whole number of blocks of
BLOCK-SIZE bytes. LENGTH-SIZE is the bytes of the length."
  (let* ((n (length data))
         (total (* block-size (ceiling (+ n 1 length-size) block-size)))
         (out (make-octets total))
         (bits (* 8 n)))
    (replace out data)
    (setf (aref out n) #x80)
    (dotimes (i length-size)
      (setf (aref out (if big-endian
                          (- total 1 i)
                          (+ (- total length-size) i)))
            (ldb (byte 8 (* 8 i)) bits)))
    out))

;;; MD5

(defvar *md5-sines*
  (let ((v (make-array 64)))
    (dotimes (i 64 v)
      (setf (aref v i)
            (floor (* (abs (sin (float (1+ i) 1d0))) 4294967296d0)))))
  "The table of sines of MD5.")

(defvar *md5-shifts*
  (coerce '(7 12 17 22 7 12 17 22 7 12 17 22 7 12 17 22
            5 9 14 20 5 9 14 20 5 9 14 20 5 9 14 20
            4 11 16 23 4 11 16 23 4 11 16 23 4 11 16 23
            6 10 15 21 6 10 15 21 6 10 15 21 6 10 15 21)
          'vector)
  "The shifts of the rounds of MD5.")

(defun md5 (data)
  "Return the MD5 digest of DATA, 16 bytes."
  (let ((m (pad-message data 64 8 nil))
        (a0 #x67452301) (b0 #xefcdab89) (c0 #x98badcfe) (d0 #x10325476)
        (w (make-array 16)))
    (loop :for base :from 0 :below (length m) :by 64
          :do (dotimes (i 16)
                (setf (aref w i)
                      (logior (aref m (+ base (* 4 i)))
                              (ash (aref m (+ base (* 4 i) 1)) 8)
                              (ash (aref m (+ base (* 4 i) 2)) 16)
                              (ash (aref m (+ base (* 4 i) 3)) 24))))
              (let ((a a0) (b b0) (c c0) (d d0))
                (dotimes (i 64)
                  (let (f g)
                    (cond ((< i 16)
                           (setf f (logior (logand b c)
                                           (logand (logxor b #xFFFFFFFF) d))
                                 g i))
                          ((< i 32)
                           (setf f (logior (logand d b)
                                           (logand (logxor d #xFFFFFFFF) c))
                                 g (mod (+ (* 5 i) 1) 16)))
                          ((< i 48)
                           (setf f (logxor b c d) g (mod (+ (* 3 i) 5) 16)))
                          (t (setf f (logxor c (logior b
                                                       (logxor d #xFFFFFFFF)))
                                   g (mod (* 7 i) 16))))
                    (setf f (m32 (+ f a (aref *md5-sines* i) (aref w g)))
                          a d d c c b
                          b (m32 (+ b (rol32 f (aref *md5-shifts* i)))))))
                (setf a0 (m32 (+ a0 a)) b0 (m32 (+ b0 b))
                      c0 (m32 (+ c0 c)) d0 (m32 (+ d0 d)))))
    (let ((out (make-octets 16)))
      (loop :for word :in (list a0 b0 c0 d0)
            :for k :from 0
            :do (dotimes (i 4)
                  (setf (aref out (+ (* 4 k) i)) (ldb (byte 8 (* 8 i)) word))))
      out)))

;;; SHA-256

(defvar *sha256-k*
  (coerce
   '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1
     #x923f82a4 #xab1c5ed5 #xd807aa98 #x12835b01 #x243185be #x550c7dc3
     #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174 #xe49b69c1 #xefbe4786
     #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
     #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147
     #x06ca6351 #x14292967 #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13
     #x650a7354 #x766a0abb #x81c2c92e #x92722c85 #xa2bfe8a1 #xa81a664b
     #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
     #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a
     #x5b9cca4f #x682e6ff3 #x748f82ee #x78a5636f #x84c87814 #x8cc70208
     #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
   'vector)
  "The constants of SHA-256.")

(defun words-octets (words size)
  "Return the big endian bytes of WORDS, each SIZE bytes."
  (let ((out (make-octets (* size (length words)))))
    (loop :for word :in words
          :for k :from 0
          :do (dotimes (i size)
                (setf (aref out (+ (* size k) i))
                      (ldb (byte 8 (* 8 (- size 1 i))) word))))
    out))

(defun sha256 (data)
  "Return the SHA-256 digest of DATA, 32 bytes."
  (let ((m (pad-message data 64 8 t))
        (h (list #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
                 #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
        (w (make-array 64)))
    (loop :for base :from 0 :below (length m) :by 64
          :do (dotimes (i 16)
                (setf (aref w i)
                      (logior (ash (aref m (+ base (* 4 i))) 24)
                              (ash (aref m (+ base (* 4 i) 1)) 16)
                              (ash (aref m (+ base (* 4 i) 2)) 8)
                              (aref m (+ base (* 4 i) 3)))))
              (loop :for i :from 16 :below 64
                    :do (let* ((x (aref w (- i 15))) (y (aref w (- i 2)))
                               (s0 (logxor (ror32 x 7) (ror32 x 18)
                                           (ash x -3)))
                               (s1 (logxor (ror32 y 17) (ror32 y 19)
                                           (ash y -10))))
                          (setf (aref w i)
                                (m32 (+ (aref w (- i 16)) s0
                                        (aref w (- i 7)) s1)))))
              (destructuring-bind (a b c d e f g hh) h
                (dotimes (i 64)
                  (let* ((s1 (logxor (ror32 e 6) (ror32 e 11) (ror32 e 25)))
                         (ch (logxor (logand e f)
                                     (logand (logxor e #xFFFFFFFF) g)))
                         (t1 (m32 (+ hh s1 ch (aref *sha256-k* i)
                                     (aref w i))))
                         (s0 (logxor (ror32 a 2) (ror32 a 13) (ror32 a 22)))
                         (maj (logxor (logand a b) (logand a c)
                                      (logand b c)))
                         (t2 (m32 (+ s0 maj))))
                    (setf hh g g f f e e (m32 (+ d t1)) d c c b b a
                          a (m32 (+ t1 t2)))))
                (setf h (mapcar (lambda (x y) (m32 (+ x y)))
                                h (list a b c d e f g hh)))))
    (words-octets h 4)))

;;; SHA-384 and SHA-512

(defvar *sha512-k*
  (coerce
   '(#x428a2f98d728ae22 #x7137449123ef65cd #xb5c0fbcfec4d3b2f
     #xe9b5dba58189dbbc #x3956c25bf348b538 #x59f111f1b605d019
     #x923f82a4af194f9b #xab1c5ed5da6d8118 #xd807aa98a3030242
     #x12835b0145706fbe #x243185be4ee4b28c #x550c7dc3d5ffb4e2
     #x72be5d74f27b896f #x80deb1fe3b1696b1 #x9bdc06a725c71235
     #xc19bf174cf692694 #xe49b69c19ef14ad2 #xefbe4786384f25e3
     #x0fc19dc68b8cd5b5 #x240ca1cc77ac9c65 #x2de92c6f592b0275
     #x4a7484aa6ea6e483 #x5cb0a9dcbd41fbd4 #x76f988da831153b5
     #x983e5152ee66dfab #xa831c66d2db43210 #xb00327c898fb213f
     #xbf597fc7beef0ee4 #xc6e00bf33da88fc2 #xd5a79147930aa725
     #x06ca6351e003826f #x142929670a0e6e70 #x27b70a8546d22ffc
     #x2e1b21385c26c926 #x4d2c6dfc5ac42aed #x53380d139d95b3df
     #x650a73548baf63de #x766a0abb3c77b2a8 #x81c2c92e47edaee6
     #x92722c851482353b #xa2bfe8a14cf10364 #xa81a664bbc423001
     #xc24b8b70d0f89791 #xc76c51a30654be30 #xd192e819d6ef5218
     #xd69906245565a910 #xf40e35855771202a #x106aa07032bbd1b8
     #x19a4c116b8d2d0c8 #x1e376c085141ab53 #x2748774cdf8eeb99
     #x34b0bcb5e19b48a8 #x391c0cb3c5c95a63 #x4ed8aa4ae3418acb
     #x5b9cca4f7763e373 #x682e6ff3d6b2b8a3 #x748f82ee5defb2fc
     #x78a5636f43172f60 #x84c87814a1f0ab72 #x8cc702081a6439ec
     #x90befffa23631e28 #xa4506cebde82bde9 #xbef9a3f7b2c67915
     #xc67178f2e372532b #xca273eceea26619c #xd186b8c721c0c207
     #xeada7dd6cde0eb1e #xf57d4f7fee6ed178 #x06f067aa72176fba
     #x0a637dc5a2c898a6 #x113f9804bef90dae #x1b710b35131c471b
     #x28db77f523047d84 #x32caab7b40c72493 #x3c9ebe0a15c9bebc
     #x431d67c49c100d4c #x4cc5d4becb3e42b6 #x597f299cfc657e2a
     #x5fcb6fab3ad6faec #x6c44198c4a475817)
   'vector)
  "The constants of SHA-384 and SHA-512.")

(defun sha512-core (data start size)
  "Run the SHA-512 rounds on DATA from the hash values START, and return the
first SIZE bytes of the result."
  (let ((m (pad-message data 128 16 t))
        (h (copy-list start))
        (w (make-array 80)))
    (loop :for base :from 0 :below (length m) :by 128
          :do (dotimes (i 16)
                (setf (aref w i)
                      (let ((v 0))
                        (dotimes (k 8 v)
                          (setf v (logior (ash v 8)
                                          (aref m (+ base (* 8 i) k))))))))
              (loop :for i :from 16 :below 80
                    :do (let* ((x (aref w (- i 15))) (y (aref w (- i 2)))
                               (s0 (logxor (ror64 x 1) (ror64 x 8)
                                           (ash x -7)))
                               (s1 (logxor (ror64 y 19) (ror64 y 61)
                                           (ash y -6))))
                          (setf (aref w i)
                                (m64 (+ (aref w (- i 16)) s0
                                        (aref w (- i 7)) s1)))))
              (destructuring-bind (a b c d e f g hh) h
                (dotimes (i 80)
                  (let* ((s1 (logxor (ror64 e 14) (ror64 e 18) (ror64 e 41)))
                         (ch (logxor (logand e f)
                                     (logand (logxor e #xFFFFFFFFFFFFFFFF)
                                             g)))
                         (t1 (m64 (+ hh s1 ch (aref *sha512-k* i)
                                     (aref w i))))
                         (s0 (logxor (ror64 a 28) (ror64 a 34) (ror64 a 39)))
                         (maj (logxor (logand a b) (logand a c)
                                      (logand b c)))
                         (t2 (m64 (+ s0 maj))))
                    (setf hh g g f f e e (m64 (+ d t1)) d c c b b a
                          a (m64 (+ t1 t2)))))
                (setf h (mapcar (lambda (x y) (m64 (+ x y)))
                                h (list a b c d e f g hh)))))
    (subseq (words-octets h 8) 0 size)))

(defun sha512 (data)
  "Return the SHA-512 digest of DATA, 64 bytes."
  (sha512-core data
               '(#x6a09e667f3bcc908 #xbb67ae8584caa73b #x3c6ef372fe94f82b
                 #xa54ff53a5f1d36f1 #x510e527fade682d1 #x9b05688c2b3e6c1f
                 #x1f83d9abfb41bd6b #x5be0cd19137e2179)
               64))

(defun sha384 (data)
  "Return the SHA-384 digest of DATA, 48 bytes."
  (sha512-core data
               '(#xcbbb9d5dc1059ed8 #x629a292a367cd507 #x9159015a3070dd17
                 #x152fecd8f70e5939 #x67332667ffc00b31 #x8eb44a8768581511
                 #xdb0c2e0d64f98fa7 #x47b5481dbefa4fa4)
               48))
