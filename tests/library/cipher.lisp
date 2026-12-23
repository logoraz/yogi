(defpackage :yogi/tests/library/cipher
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/tests/library/inflate
                #:hex-octets)
  (:import-from :yogi/library/cipher
                #:aes-cbc-decrypt
                #:aes-cbc-decrypt-padded
                #:aes-cbc-encrypt
                #:rc4)
  (:documentation "Tests of RC4 and of AES in the chaining mode, against known
vectors."))

(in-package :yogi/tests/library/cipher)

(in-suite library-suite)

(defun counting (n &optional (start 0))
  "Return N bytes that count up from START."
  (let ((bytes (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n bytes) (setf (aref bytes i) (+ start i)))))

(defun text-octets (text)
  "Return the bytes of the ASCII TEXT."
  (map '(vector (unsigned-byte 8)) #'char-code text))

(test rc4-has-the-known-result
  "RC4 with the key Key on Plaintext gives the known bytes."
  (is (equalp (hex-octets "bbf316e8d940af0ad3")
              (rc4 (text-octets "Key") (text-octets "Plaintext")))))

(test rc4-undoes-itself
  "The same call encrypts and decrypts."
  (let ((data (text-octets "locutus")))
    (is (equalp data (rc4 (text-octets "k") (rc4 (text-octets "k") data))))))

(defun vector-case (size &rest expected)
  "Return true when AES with a key of SIZE bytes gives EXPECTED for two
blocks, and takes them back."
  (let* ((key (counting size)) (iv (counting 16 16))
         (plain (text-octets "0123456789abcdef0123456789abcdef"))
         (cipher (aes-cbc-encrypt key iv plain)))
    (and (equalp (apply #'hex-octets expected) cipher)
         (equalp plain (aes-cbc-decrypt key iv cipher)))))

(test aes-128-has-the-known-result
  "AES with 128 bit key matches the reference."
  (is (vector-case 16 "eb9e5ba41b902db8252982aa1a23f4be"
                      "916765b29ca3a2e2728e432e670f496d")))

(test aes-192-has-the-known-result
  "AES with 192 bit key matches the reference."
  (is (vector-case 24 "93c788f330932c697cd70aa68bd01a82"
                      "64395b45213b08ad5769532ccd05187d")))

(test aes-256-has-the-known-result
  "AES with 256 bit key matches the reference."
  (is (vector-case 32 "879adb94b99e35f6f6d9680548bb71d1"
                      "afefd5df6a649b8544b947361abb1e36")))

(test padded-decryption-takes-the-iv-and-padding
  "Data with its IV in front and PKCS padding gives the plain text."
  (let* ((key (counting 16)) (iv (counting 16 16))
         (plain (text-octets "locutus"))
         (padded (concatenate '(vector (unsigned-byte 8)) plain
                              (make-array 9 :element-type '(unsigned-byte 8)
                                            :initial-element 9)))
         (data (concatenate '(vector (unsigned-byte 8)) iv
                            (aes-cbc-encrypt key iv padded))))
    (is (equalp plain (aes-cbc-decrypt-padded key data)))
    (is (zerop (length (aes-cbc-decrypt-padded key (counting 5)))))))
