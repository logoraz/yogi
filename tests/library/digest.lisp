(defpackage :yogi/tests/library/digest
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
  (:import-from :yogi/library/digest
                #:md5
                #:sha256
                #:sha384
                #:sha512)
  (:documentation "Tests of the hash functions, with the digests of abc and of
the empty string, and of a message of several blocks."))

(in-package :yogi/tests/library/digest)

(in-suite library-suite)

(defun text-octets (text)
  "Return the bytes of the ASCII TEXT."
  (map '(vector (unsigned-byte 8)) #'char-code text))

(test md5-of-abc
  "MD5 of abc is the known digest."
  (is (equalp (hex-octets "900150983cd24fb0d6963f7d28e17f72")
              (md5 (text-octets "abc")))))

(test md5-of-nothing
  "MD5 of no bytes is the known digest."
  (is (equalp (hex-octets "d41d8cd98f00b204e9800998ecf8427e")
              (md5 (text-octets "")))))

(test sha256-of-abc
  "SHA-256 of abc is the known digest."
  (is (equalp (hex-octets "ba7816bf8f01cfea414140de5dae2223"
                          "b00361a396177a9cb410ff61f20015ad")
              (sha256 (text-octets "abc")))))

(test sha384-of-abc
  "SHA-384 of abc is the known digest."
  (is (equalp (hex-octets "cb00753f45a35e8bb5a03d699ac65007"
                          "272c32ab0eded1631a8b605a43ff5bed"
                          "8086072ba1e7cc2358baeca134c825a7")
              (sha384 (text-octets "abc")))))

(test sha512-of-abc
  "SHA-512 of abc is the known digest."
  (is (equalp (hex-octets "ddaf35a193617abacc417349ae204131"
                          "12e6fa4e89a97ea20a9eeee64b55d39a"
                          "2192992a274fc1a836ba3c23a3feebbd"
                          "454d4423643ce80e2a9ac94fa54ca49f")
              (sha512 (text-octets "abc")))))

(test digests-of-long-messages-have-the-right-size
  "Messages that need more than one block give digests of the right size."
  (let ((message (make-array 1000 :element-type '(unsigned-byte 8)
                                  :initial-element 97)))
    (is (= 16 (length (md5 message))))
    (is (= 32 (length (sha256 message))))
    (is (= 48 (length (sha384 message))))
    (is (= 64 (length (sha512 message))))))
