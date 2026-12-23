(defpackage :yogi/tests/library/ccitt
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
  (:import-from :yogi/library/ccitt
                #:decode-ccitt)
  (:documentation "Tests of the CCITT fax decoder with rows made by hand from
the codes of the standard."))

(in-package :yogi/tests/library/ccitt)

(in-suite library-suite)

(test group-3-one-dimensional-row
  "White 3 (1000) and black 5 (0011) fill a row of 8 points."
  (multiple-value-bind (bytes rows)
      (decode-ccitt (hex-octets "83") :k 0 :columns 8 :rows 1)
    (is (= 1 rows))
    (is (equalp (hex-octets "e0") bytes))))

(test black-is-1-turns-the-picture
  "BlackIs1 gives the same row with the bits the other way."
  (is (equalp (hex-octets "1f")
              (decode-ccitt (hex-octets "83") :k 0 :columns 8 :rows 1
                                              :black-is-1 t))))

(test group-4-horizontal-mode
  "Horizontal mode (001) with the runs white 3 and black 5 makes a row."
  (is (equalp (hex-octets "e0")
              (decode-ccitt (hex-octets "3060") :k -1 :columns 8
                                                :rows 1))))

(test group-4-vertical-zero-copies-the-line-above
  "Two rows of V0 codes (1 and 1) make two white rows."
  (multiple-value-bind (bytes rows)
      (decode-ccitt (hex-octets "c0") :k -1 :columns 8 :rows 2)
    (is (= 2 rows))
    (is (equalp (hex-octets "ffff") bytes))))
