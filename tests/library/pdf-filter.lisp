(defpackage :yogi/tests/library/pdf-filter
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/tests/library/inflate
                #:hex-octets)
  (:import-from :yogi/library/inflate
                #:make-octets)
  (:import-from :yogi/library/pdf-object
                #:string-octets)
  (:import-from :yogi/library/pdf-filter
                #:apply-predictor
                #:ascii-hex-decode
                #:ascii85-decode
                #:decode-filter
                #:filter-name
                #:image-filter-p
                #:lzw-decode
                #:run-length-decode)
  (:documentation "Tests for YOGI/LIBRARY/PDF-FILTER."))

(in-package :yogi/tests/library/pdf-filter)

;;; Code:

(in-suite library-suite)

(defun bytes (&rest numbers)
  "Return the bytes NUMBERS."
  (coerce numbers '(simple-array (unsigned-byte 8) (*))))

(test ascii-hex-ignores-white-space-and-pads
  "Hex digits end at >, spaces are skipped, and an odd digit is padded."
  (is (equalp (bytes #x48 #x69) (ascii-hex-decode (string-octets "48 69>"))))
  (is (equalp (bytes #x48 #x60) (ascii-hex-decode (string-octets "486>")))))

(test ascii85-decodes-groups-and-z
  "Groups of five digits make four bytes, z is four zeros, and the last
group may be short."
  (is (equalp (string-octets "Man ")
              (ascii85-decode (string-octets "9jqo^~>"))))
  (is (equalp (bytes 0 0 0 0) (ascii85-decode (string-octets "z~>"))))
  (is (equalp (string-octets "Ma")
              (ascii85-decode (string-octets "9jn~>")))))

(test run-length-has-copies-and-runs
  "A length below 128 copies that many and one more bytes, above it repeats
the next byte, and 128 ends."
  (is (equalp (bytes 1 2 3 9 9 9 9)
              (run-length-decode (bytes 2 1 2 3 253 9 128 77)))))

(test lzw-reads-the-example-of-the-specification
  "The codes of the example in the PDF specification make the bytes it
says."
  (is (equalp (bytes 45 45 45 45 45 65 45 45 45 66)
              (lzw-decode (hex-octets "800b6050220c0c8501")))))

(test lzw-grows-its-codes
  "Enough codes to need 10 bits."
  (is (equalp (string-octets (apply #'concatenate 'string
                                    (loop :repeat 300 :collect "abcabcabc")))
              (lzw-decode (hex-octets
                           "80184c4638141207058441e1506864261b0b87446211"
                           "387c5625168a45e35198e4623d1b8fc7641239149643"
                           "27924a24d29964ae5d2a984b6632f994d6693799ce66"
                           "d3a9c4ee7d3da04f2853fa1d068947a35268b4ba4532"
                           "954da853ea54eaa546ab53ab566b15babd76b55eae57"
                           "ec561b2582cd63b3d96d16bb55b6d36fb65c2dd71ba5"
                           "ceed72bc5d6f377bd5f6b901")))))

(test the-png-predictors-are-undone
  "Rows with the filters none, sub, up, average and paeth come out as the
rows they were made from."
  (let ((data (bytes 0 1 2 3 4
                     1 1 1 1 1
                     2 1 1 1 1
                     3 0 0 0 0
                     4 1 1 1 1)))
    (is (equalp (bytes 1 2 3 4
                       1 2 3 4
                       2 3 4 5
                       1 2 3 4
                       2 3 4 5)
                (apply-predictor data 12 4 1 8)))))

(test the-tiff-predictor-adds-the-left-neighbor
  "Predictor 2 adds the value to the left, for each color."
  (is (equalp (bytes 1 2 3 4 5 6 2 4 6 8 10 12)
              (apply-predictor (bytes 1 2 3 3 3 3 2 4 6 6 6 6) 2 2 3 8))))

(test filters-have-short-names-and-kinds
  "The short names of inline images are the long ones, and the filters of
pictures are told from the others."
  (is (eq :|FlateDecode| (filter-name :|Fl|)))
  (is (eq :|ASCII85Decode| (filter-name :|A85|)))
  (is (image-filter-p :|DCT|))
  (is (image-filter-p :|JPXDecode|))
  (is (not (image-filter-p :|FlateDecode|)))
  (is (null (decode-filter :|DCTDecode| (make-octets 1)))))
