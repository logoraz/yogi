(defpackage :yogi/tests/library/pdf-image
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/pdf-image
                #:unpack-samples)
  (:documentation "Tests of the unpacking of samples of less than a
byte."))

(in-package :yogi/tests/library/pdf-image)

(in-suite library-suite)

(defun unpacked (bytes width components bits &optional (height 1))
  "Return the samples of the BYTES as a list."
  (coerce (unpack-samples (coerce bytes '(vector (unsigned-byte 8)))
                          width height components bits)
          'list))

(test one-bit-samples-are-read-from-the-high-bit
  "Three points of one bit from #b10100000 are 1 0 1."
  (is (equal '(1 0 1) (unpacked '(#b10100000) 3 1 1))))

(test two-bit-samples-are-read-from-the-high-bits
  "Four points of two bits from #b11100100 are 3 2 1 0."
  (is (equal '(3 2 1 0) (unpacked '(#b11100100) 4 1 2))))

(test four-bit-samples-are-read-from-the-high-half-first
  "Two points of four bits from #xA5 are 10 and 5."
  (is (equal '(10 5) (unpacked '(#xa5) 2 1 4))))

(test rows-start-on-a-byte
  "A second row of three one bit points starts at the next byte."
  (is (equal '(1 1 1 0 0 0)
             (unpacked '(#b11100000 #b00000000) 3 1 1 2))))
