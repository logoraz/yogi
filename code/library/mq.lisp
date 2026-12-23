(defpackage :yogi/library/mq
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets)
  (:export #:mq
           #:make-mq
           #:mq-decode
           #:mq-position
           #:make-contexts
           #:set-context)
  (:documentation "The MQ arithmetic decoder that JBIG2 and JPEG 2000 share.
A context is one byte, the index of its state in the table of the
standard times two, plus the bit that is the more probable symbol. Bytes
past the end of the data read as the marker the coder stops at, so data
that was cut short, or has had its last bytes dropped, still decodes.
Nothing here needs yogi or a window."))

(in-package :yogi/library/mq)

;;; Code:

(deftype contexts ()
  "The states of the contexts of a coder, one byte each."
  '(simple-array (unsigned-byte 8) (*)))

(defun make-contexts (count)
  "Return COUNT contexts, all at the start state."
  (make-array count :element-type '(unsigned-byte 8) :initial-element 0))

(defun set-context (contexts index state mps)
  "Put the state number STATE and the more probable bit MPS into the
context INDEX of CONTEXTS."
  (setf (aref contexts index) (logior (ash state 1) mps)))

(defmacro define-table (name element-type &rest values)
  "Define NAME as a vector of ELEMENT-TYPE with the VALUES."
  `(progn
     (declaim (type (simple-array ,element-type (47)) ,name))
     (sb-ext:defglobal ,name
         (make-array 47 :element-type ',element-type
                        :initial-contents ',values))))

(define-table +qe+ (unsigned-byte 16)
  #x5601 #x3401 #x1801 #x0AC1 #x0521 #x0221 #x5601 #x5401 #x4801 #x3801
  #x3001 #x2401 #x1C01 #x1601 #x5601 #x5401 #x5101 #x4801 #x3801 #x3401
  #x3001 #x2801 #x2401 #x2201 #x1C01 #x1801 #x1601 #x1401 #x1201 #x1101
  #x0AC1 #x09C1 #x08A1 #x0521 #x0441 #x02A1 #x0221 #x0141 #x0111 #x0085
  #x0049 #x0025 #x0015 #x0009 #x0005 #x0001 #x5601)

(define-table +nmps+ (unsigned-byte 8)
  1 2 3 4 5 38 7 8 9 10 11 12 13 29 15 16 17 18 19 20 21 22 23 24 25 26
  27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 45 46)

(define-table +nlps+ (unsigned-byte 8)
  1 6 9 12 29 33 6 14 14 14 17 18 20 21 14 14 15 16 17 18 19 19 20 21 22
  23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 46)

(define-table +switch+ (unsigned-byte 8)
  1 0 0 0 0 0 1 0 0 0 0 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
  0 0 0 0 0 0 0 0 0 0 0)

(defstruct (mq (:constructor %make-mq))
  "The state of a decoder."
  (data nil :type octets)
  (bp 0 :type fixnum)
  (end 0 :type fixnum)
  (c 0 :type (unsigned-byte 32))
  (a 0 :type (unsigned-byte 16))
  (ct 0 :type fixnum))

(declaim (inline byte-at))
(defun byte-at (mq index)
  "Return the byte of the data of MQ at INDEX, or 255 past the end."
  (declare (type mq mq) (type fixnum index))
  (if (< -1 index (mq-end mq))
      (aref (mq-data mq) index)
      255))

(defun byte-in (mq)
  "Take the next byte of the data into the code register of MQ."
  (declare (type mq mq) (optimize speed (safety 0)))
  (let ((bp (mq-bp mq)))
    (declare (type fixnum bp))
    (if (= (byte-at mq bp) 255)
        (if (> (byte-at mq (1+ bp)) #x8F)
            (setf (mq-c mq) (ldb (byte 32 0) (+ (mq-c mq) #xFF00))
                  (mq-ct mq) 8)
            (progn
              (setf (mq-bp mq) (1+ bp)
                    (mq-c mq) (ldb (byte 32 0)
                                   (+ (mq-c mq)
                                      (ash (byte-at mq (1+ bp)) 9)))
                    (mq-ct mq) 7)))
        (setf (mq-bp mq) (1+ bp)
              (mq-c mq) (ldb (byte 32 0)
                             (+ (mq-c mq) (ash (byte-at mq (1+ bp)) 8)))
              (mq-ct mq) 8))))

(defun make-mq (data start end)
  "Return a decoder for the bytes of DATA from START up to END."
  (declare (type octets data) (type fixnum start end))
  (let ((mq (%make-mq :data data :bp start :end (min end (length data)))))
    (setf (mq-c mq) (ash (byte-at mq start) 16))
    (byte-in mq)
    (setf (mq-c mq) (ldb (byte 32 0) (ash (mq-c mq) 7))
          (mq-ct mq) (- (mq-ct mq) 7)
          (mq-a mq) #x8000)
    mq))

(defun mq-position (mq)
  "Return the index of the byte that MQ is at."
  (mq-bp mq))

(declaim (inline mq-decode))
(defun mq-decode (mq contexts index)
  "Decode one bit of MQ in the context INDEX of CONTEXTS."
  (declare (type mq mq) (type contexts contexts) (type fixnum index)
           (optimize speed (safety 0)))
  (let* ((state (aref contexts index))
         (i (ash state -1))
         (mps (logand state 1))
         (qe (aref +qe+ i))
         (a (- (mq-a mq) qe))
         (bit 0))
    (declare (type fixnum i mps qe a bit))
    (if (< (ash (mq-c mq) -16) qe)
        (progn
          (if (< a qe)
              (setf bit mps i (aref +nmps+ i))
              (setf bit (- 1 mps)
                    mps (if (= 1 (aref +switch+ i)) bit mps)
                    i (aref +nlps+ i)))
          (setf a qe))
        (progn
          (setf (mq-c mq) (- (mq-c mq) (ash qe 16)))
          (if (/= 0 (logand a #x8000))
              (progn (setf (mq-a mq) a)
                     (return-from mq-decode mps))
              (if (< a qe)
                  (setf bit (- 1 mps)
                        mps (if (= 1 (aref +switch+ i)) bit mps)
                        i (aref +nlps+ i))
                  (setf bit mps i (aref +nmps+ i))))))
    (loop
      (when (= 0 (mq-ct mq)) (byte-in mq))
      (setf a (ldb (byte 16 0) (ash a 1))
            (mq-c mq) (ldb (byte 32 0) (ash (mq-c mq) 1)))
      (decf (mq-ct mq))
      (when (/= 0 (logand a #x8000)) (return)))
    (setf (mq-a mq) a
          (aref contexts index) (logior (ash i 1) mps))
    bit))
