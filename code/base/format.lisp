(defpackage :yogi/base/format
  (:use :cl)
  (:export #:human-size
           #:format-mtime)
  (:documentation "Sizes and times as the short text a listing shows."))

(in-package :yogi/base/format)


;;; Code:

(defparameter *size-units* '("B" "kB" "MB" "GB" "TB" "PB")
  "The names of the units of HUMAN-SIZE, each a thousand times the last.")

(defun human-size (bytes)
  "Return BYTES as short text in decimal units, such as 532 B, 1.5 kB or
2.0 MB, with one decimal place from a kilobyte up."
  (if (< bytes 1000)
      (format nil "~D B" bytes)
      (loop :for (unit . more) :on (rest *size-units*)
            :for scale := 1000 :then (* scale 1000)
            :for tenths := (floor (+ (* bytes 10) (floor scale 2)) scale)
            :when (or (< tenths 10000) (null more))
              :return (format nil "~D.~D ~A"
                              (floor tenths 10) (mod tenths 10) unit))))

(defun format-mtime (universal-time &optional time-zone)
  "Return UNIVERSAL-TIME as text like 2026-12-06 14:30. TIME-ZONE is the
number of hours west of Greenwich, and defaults to the local one."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal-time time-zone)
    (declare (ignore second))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
            year month day hour minute)))
