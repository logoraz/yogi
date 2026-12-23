(defpackage :yogi/tests/library/jbig2
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/jbig2
                #:decode-jbig2
                #:jbig2-error)
  (:documentation "Tests of the JBIG2 decoder, on a small file of the
embedded kind that a viewer is handed, with a file header and a generic
region."))

(in-package :yogi/tests/library/jbig2)

(in-suite library-suite)

(defparameter *file*
  (let* ((hex (concatenate
               'string
               "974a42320d0a1a0a01000000010000000030000100000013000000800000"
               "00600000000000000000010000000000012600010000003e000000800000"
               "00600000000000000000000003fffdff02fefefeab5e45b44cd954041e0f"
               "931e83ff7fff7fff7fff106b99658488a55599fb2bdf8b1fffac00000002"
               "310001000000000000000333000100000000"))
         (bytes (make-array (/ (length hex) 2)
                            :element-type '(unsigned-byte 8))))
    (dotimes (i (length bytes) bytes)
      (setf (aref bytes i)
            (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i))
                               :radix 16))))
  "A JBIG2 file of 128 by 96 pixels with a generic region.")

(defun black-count (bytes width height)
  "Return how many points of the one bit rows BYTES are black, which is
zero in PDF."
  (let ((stride (ceiling width 8)) (count 0))
    (dotimes (y height count)
      (dotimes (x width)
        (when (zerop (logand 1 (ash (aref bytes (+ (ash x -3) (* y stride)))
                                    (- (- 7 (logand x 7))))))
          (incf count))))))

(test a-generic-region-is-decoded-to-the-size-of-the-page
  "The page of the file is 128 by 96 and has 5043 black points."
  (multiple-value-bind (bytes width height) (decode-jbig2 *file*)
    (is (= 128 width))
    (is (= 96 height))
    (is (= (* 16 96) (length bytes)))
    (is (= 5043 (black-count bytes width height)))))

(test the-top-rows-of-the-page-are-white
  "The first rows of the picture have no black point, which is one in PDF."
  (multiple-value-bind (bytes width height) (decode-jbig2 *file*)
    (declare (ignore height))
    (is (every (lambda (b) (= b 255))
               (subseq bytes 0 (* 12 (ceiling width 8)))))))

(test data-that-is-not-jbig2-is-an-error
  "Bytes that have no segments are not a picture."
  (signals jbig2-error
    (decode-jbig2 (make-array 4 :element-type '(unsigned-byte 8)
                                :initial-element 7))))
