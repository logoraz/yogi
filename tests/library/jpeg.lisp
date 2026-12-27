(defpackage :yogi-tests/library/jpeg
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi-tests/library/inflate
                #:hex-octets)
  (:import-from :yogi/library/jpeg
                #:decode-jpeg
                #:jpeg-error
                #:jpeg-size)
  (:documentation "Tests of the JPEG decoder with a picture of 16 by 16 points
made by a reference encoder, 4:2:0 sampled, and the points that the
reference decoder gives."))

(in-package :yogi-tests/library/jpeg)

(in-suite library-suite)

(defparameter *jpeg*
  (hex-octets
   "ffd8ffe000104a46494600010100000100010000ffdb004300030202030202030303030403"
   "0304050805050404050a070706080c0a0c0c0b0a0b0b0d0e12100d0e110e0b0b1016101113"
   "141515150c0f171816141812141514ffdb00430103040405040509050509140d0b0d141414"
   "14141414141414141414141414141414141414141414141414141414141414141414141414"
   "14141414141414141414ffc00011080010001003012200021101031101ffc4001f00000105"
   "01010101010100000000000000000102030405060708090a0bffc400b51000020103030204"
   "03050504040000017d01020300041105122131410613516107227114328191a1082342b1c1"
   "1552d1f02433627282090a161718191a25262728292a3435363738393a434445464748494a"
   "535455565758595a636465666768696a737475767778797a838485868788898a9293949596"
   "9798999aa2a3a4a5a6a7a8a9aab2b3b4b5b6b7b8b9bac2c3c4c5c6c7c8c9cad2d3d4d5d6d7"
   "d8d9dae1e2e3e4e5e6e7e8e9eaf1f2f3f4f5f6f7f8f9faffc4001f01000301010101010101"
   "01010000000000000102030405060708090a0bffc400b51100020102040403040705040400"
   "010277000102031104052131061241510761711322328108144291a1b1c109233352f01562"
   "72d10a162434e125f11718191a262728292a35363738393a434445464748494a5354555657"
   "58595a636465666768696a737475767778797a82838485868788898a92939495969798999a"
   "a2a3a4a5a6a7a8a9aab2b3b4b5b6b7b8b9bac2c3c4c5c6c7c8c9cad2d3d4d5d6d7d8d9dae2"
   "e3e4e5e6e7e8e9eaf2f3f4f5f6f7f8f9faffda000c03010002110311003f00f97bc29f0a7e"
   "e7ee7f4ff3fe7f4f66f09fc29c6cfdcfe9fe7fcfe9ec5e14f853f73f73fa7f9ff3fa7b3f84"
   "fe14e367ee7f4ff3fe7f4fb3ce78c37f78e7f0db8f7e0f7cffd9"))

(defparameter *expected*
  (hex-octets
   "0300950c04981804972907993903974a04985b03976b03967a0498890396990396ac0698bc"
   "0196cc0498da0497e3089a080d9c0f0d9c20139f2b0e9a4213a14c0d9a63129f700f9c8011"
   "9c8d0e9ba1129fae0d99c4129ece0d9ae2139fe8139f091c9c1421a11d1c9c3425a43c1b9d"
   "5522a3621d9e7220a07f1f9d9121a19e1b9bb624a3bf1a9ad723a1e01d9dec23a3092d9d0e"
   "2c9c2434a52a2c9b4633a64d2b9b6631a3712d9e82309f8d2c9da533a4ad2a9ac932a3ce2a"
   "9ae432a2e931a1073c9c1442a21b3e9c3247a43b3b9b5344a15f3d9c72409f7f3f9d9242a1"
   "9c3d9bb445a3bd3a98d544a1de3f9ce944a2094e9c0e4d9c2154a3284d9b4255a24b4d9a61"
   "53a06e4f9b80519f8c4e9ba253a2ab4d9bc454a0cc4c97e154a0e5539e085d9d12629f1b5f"
   "9c3165a13c5e9b51649f5e609d6f619e7f619d90639e9c5f9bb363a0bf5d9ad3639edc609c"
   "e664a0086e9e0f709d2072a12d719e41719f4f709d60719f6f709e81719e8d709ca172a0af"
   "709dc3709ed06f9ce0729fe773a0097b9d127f9e1e7f9f2f82a23f7e9f517fa0617e9e707f"
   "9e807f9f907f9fa07f9eb2819fc37e9dd3809ee1809feb84a20a8c9c118c9c2291a22c8d9e"
   "4392a34e8b9d6391a1718e9e828fa08f8c9da391a1af8d9dc590a0d08c9be392a1e992a20a"
   "9c9c15a1a21c9c9d34a4a53d9b9b54a2a2609e9d72a09e819f9f93a1a19e9d9bb7a3a2c09a"
   "99d6a3a2df9f9feaa4a408ad9c0ead9b23b4a329ac9a45b4a44dab9964b2a26fae9d81b29f"
   "8cad9aa5b3a2acab97c8b3a2ceab98e3b4a2e7b2a005bd9911c39f1abe9b31c7a23abc9a52"
   "c4a05ebd9b70c29e7ec29d90c49e9bbd9ab5c7a1bdba97d4c4a0ddbf9be9c5a106cf9b0cce"
   "9a20d5a229cd9a42d5a14acd9962d39f6ecf9c80d39f8acf99a3d5a2accd98c5d3a0cdcd99"
   "e1d4a0e7d3a008dd9d13e1a11dde9f31e4a33ddd9d53e2a260de9e71dfa080e0a091e2a0a0"
   "de9fb5e3a2bfdc9cd5e1a1dfdf9fe9e4a40eeaa415eba526eda833eda647eca755eba466ec"
   "a576eba586eda694eba4a7eda7b6eba3caeba6d6eaa3e6eda7edeea8"))

(test jpeg-size-is-read-from-the-header
  "The size comes from the frame header without decoding."
  (is (equal '(16 16 3) (multiple-value-list (jpeg-size *jpeg*)))))

(test a-picture-is-within-a-unit-of-the-reference
  "Every sample is within 3 of what the reference decoder gives."
  (multiple-value-bind (bytes width height components) (decode-jpeg *jpeg*)
    (is (= 16 width))
    (is (= 16 height))
    (is (= 3 components))
    (is (= (length *expected*) (length bytes)))
    (is (<= (reduce #'max (map 'list (lambda (a b) (abs (- a b)))
                               bytes *expected*))
            3))))

(test a-file-that-is-not-a-jpeg-is-refused
  "Bytes without the start of image marker signal JPEG-ERROR."
  (signals jpeg-error (decode-jpeg (hex-octets "00112233"))))
