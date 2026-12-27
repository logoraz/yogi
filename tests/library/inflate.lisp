(defpackage :yogi-tests/library/inflate
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi/library/inflate
                #:inflate
                #:make-octets
                #:zlib-inflate)
  (:export #:hex-octets)
  (:documentation "Tests for YOGI/LIBRARY/INFLATE."))

(in-package :yogi-tests/library/inflate)

;;; Code:

(in-suite library-suite)

(defun hex-octets (&rest strings)
  "Return the bytes that the hex digits of STRINGS, joined, write."
  (let* ((text (apply #'concatenate 'string strings))
         (octets (make-octets (floor (length text) 2))))
    (dotimes (i (length octets) octets)
      (setf (aref octets i)
            (parse-integer text :start (* 2 i) :end (+ 2 (* 2 i))
                                :radix 16)))))

(defun text-octets (string)
  "Return STRING as bytes."
  (map 'vector #'char-code string))

(defparameter *fixed*
  "78dacbc94f2e2d292d56c8c14e0300c9170c9d"
  "zlib of locutus four times, with the fixed code.")

(defparameter *stored*
  "7801010e00f1ff73746f726564206c6f63757475732ad605c1"
  "zlib of a stored block.")

(defparameter *dynamic*
  (hex-octets
   "78da2bc94855282ccd4cce56482aca2fcf5348cbaf50c82acd2d2856c82f4b2d"
   "5228014ae72456552aa4e4a7eb8179a38a47158f2aa6aa620646266616563676"
   "0e4e2e6e1e5e3e7e014121611151317109492969195939790545256515553575"
   "0d4d2d6d1d5d3d7d03432363135333730b4b2b6b1b5b3b7b0747276717573777"
   "0f4f2f6f1f5f3fff80c0a0e090d0b0f088c8a8e898d8b8f884c4a4e494d4b4f4"
   "8cccacec9cdcbcfc82c2a2e292d2b2f28acaaaea9adabafa86c6a6e696d6b6f6"
   "8eceaeee9edebefe0913274d9e3275daf4193367cd9e3377defc050b172d5eb2"
   "74d9f2152b57ad5eb376ddfa0d1b376ddeb275dbf61d3b77eddeb377dffe0307"
   "0f1d3e72f4d8f113274f9d3e73f6dcf90b172f5dbe72f5daf51b376fddbe73f7"
   "defd070f1f3d7ef2f4d9f3172f5fbd7ef3f6ddfb0f1f3f7dfef2f5dbf71f3f7f"
   "fdfef3f7df7f003240c51c")
  "zlib of a text and the 256 bytes, with a dynamic code.")

(defparameter *sentence* "the quick brown fox jumps over the lazy dog. "
  "What *DYNAMIC* has twenty times before the bytes.")

(defun dynamic-text ()
  "Return what *DYNAMIC* holds."
  (concatenate 'vector
               (text-octets
                (apply #'concatenate 'string
                       (loop :repeat 20 :collect *sentence*)))
               (loop :for i :below 256 :collect i)))

(test a-fixed-code-is-decoded
  "A block with the fixed code, and the zlib header around it."
  (multiple-value-bind (out complete) (zlib-inflate (hex-octets *fixed*))
    (is (eq t complete))
    (is (equalp (text-octets "locutus locutus locutus locutus") out))))

(test a-stored-block-is-copied
  "A block that is not compressed."
  (multiple-value-bind (out complete) (zlib-inflate (hex-octets *stored*))
    (is (eq t complete))
    (is (equalp (text-octets "stored locutus") out))))

(test a-dynamic-code-is-decoded
  "A block with a code of its own, and bytes that are not text."
  (multiple-value-bind (out complete) (zlib-inflate *dynamic*)
    (is (eq t complete))
    (is (equalp (dynamic-text) out))))

(test data-that-is-cut-short-gives-what-came-before
  "A stream that stops early is not an error: the bytes up to the end are
returned, and the second value says it did not end."
  (let ((cut (subseq *dynamic* 0 (floor (length *dynamic*) 2))))
    (multiple-value-bind (out complete) (zlib-inflate cut)
      (is (not complete))
      (is (plusp (length out)))
      (is (equalp out (subseq (dynamic-text) 0 (length out)))))))

(test damaged-data-does-not-signal
  "Bytes that are not DEFLATE give an empty or short result and no
condition."
  (multiple-value-bind (out complete)
      (inflate (make-array 8 :element-type '(unsigned-byte 8)
                             :initial-element 255))
    (declare (ignore out))
    (is (not complete))))

(test raw-data-without-a-header-is-tried
  "ZLIB-INFLATE reads data that has no zlib header as raw DEFLATE."
  (let ((raw (subseq (hex-octets *fixed*) 2)))
    (is (equalp (text-octets "locutus locutus locutus locutus")
                (zlib-inflate raw)))))
