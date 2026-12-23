(defpackage :yogi/tests/library/pdf-dingbats
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/pdf-encoding
                #:zapf-dingbats-unicode)
  (:documentation "Tests of the Unicode characters of the ZapfDingbats glyph
names."))

(in-package :yogi/tests/library/pdf-dingbats)

(in-suite library-suite)

(test a-glyph-name-has-its-dingbat
  "The names a1, a10 and a20 are code points in the block of the dingbats,
and a1 is the first of them, the upper blade scissors."
  (dolist (name '("a1" "a10" "a20"))
    (let ((code (zapf-dingbats-unicode name)))
      (is (integerp code))
      (is (<= #x2700 code #x27bf))))
  (is (= #x2701 (zapf-dingbats-unicode "a1"))))

(test a-name-that-is-not-there-has-none
  "A name that ZapfDingbats has no glyph for is NIL."
  (is (null (zapf-dingbats-unicode "nonexistent"))))
