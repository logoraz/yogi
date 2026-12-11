(defpackage :yogi/tests/base/format
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/base/format
                #:format-mtime
                #:human-size)
  (:documentation "Tests for YOGI/BASE/FORMAT."))

(in-package :yogi/tests/base/format)

(in-suite base-suite)


;;; Code:

(test human-size
  "Sizes are shown in decimal units."
  (is (string= "0 B" (human-size 0)))
  (is (string= "999 B" (human-size 999)))
  (is (string= "1.0 kB" (human-size 1000)))
  (is (string= "1.5 kB" (human-size 1500)))
  (is (string= "2.0 MB" (human-size 2000000)))
  (is (string= "1.0 GB" (human-size 999999999))))

(test format-mtime
  "Times are shown as year, month, day, hour and minute."
  (is (string= "1970-01-01 00:00"
               (format-mtime 2208988800 0)))
  (is (string= "2026-12-06 14:30"
               (format-mtime (encode-universal-time 0 30 14 6 12 2026 0)
                             0))))
