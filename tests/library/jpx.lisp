(defpackage :yogi/tests/library/jpx
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/jpx
                #:decode-jpx
                #:jpx-error)
  (:documentation "Tests of the JPEG 2000 decoder, on a codestream of eight
by eight points that has the reversible transform."))

(in-package :yogi/tests/library/jpx)

(in-suite library-suite)

(defparameter *codestream*
  (let* ((hex (concatenate
               'string
               "ff4fff510029000000000008000000080000000000000000000000080000"
               "000800000000000000000001070101ff52000c00000001000104040001ff"
               "5c00074040484850ff640025000143726561746564206279204f70656e4a"
               "5045472076657273696f6e20322e352e34ff90000a00000000002e0001ff"
               "93df8080120bd59a98a34d1e47a630bdf0ebf8cbc3ea0380f84300221a15"
               "037fdfffd9"))
         (bytes (make-array (/ (length hex) 2)
                            :element-type '(unsigned-byte 8))))
    (dotimes (i (length bytes) bytes)
      (setf (aref bytes i)
            (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i))
                               :radix 16))))
  "A codestream of a gray picture, 8 by 8, whose point at column x and row
y is x times 32 plus y times 4, modulo 256.")

(test a-lossless-codestream-is-decoded-exactly
  "Every point of the picture comes back as it was."
  (multiple-value-bind (bytes width height n space alpha)
      (decode-jpx *codestream*)
    (is (= 8 width))
    (is (= 8 height))
    (is (= 1 n))
    (is (eq :gray space))
    (is (null alpha))
    (dotimes (y 8)
      (dotimes (x 8)
        (is (= (mod (+ (* x 32) (* y 4)) 256)
               (aref bytes (+ x (* y 8)))))))))

(test data-that-is-not-jpeg-2000-is-an-error
  "Bytes with no codestream are not a picture."
  (signals jpx-error
    (decode-jpx (make-array 20 :element-type '(unsigned-byte 8)
                               :initial-element 1))))
