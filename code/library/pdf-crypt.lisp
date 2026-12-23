(defpackage :yogi/library/pdf-crypt
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:import-from :yogi/library/digest
                #:md5
                #:sha256
                #:sha384
                #:sha512)
  (:import-from :yogi/library/cipher
                #:aes-cbc-decrypt
                #:aes-cbc-decrypt-padded
                #:aes-cbc-encrypt
                #:rc4)
  (:export #:crypt
           #:make-crypt
           #:crypt-error
           #:crypt-encrypt-metadata
           #:decrypt-string
           #:decrypt-stream
           #:decrypt-store
           #:make-handler)
  (:documentation "The standard security handler of PDF, revisions 2 to 6:
the key is made from the empty password, as readers do for a file that only
has an owner password, and then strings and streams are decrypted with RC4
or AES, each with a key of its own made from the key and the number of the
object, or, for AES with 256 bits, with the key itself. The caller gives
what the Encrypt dictionary holds, as plain values; nothing here knows PDF
objects. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-crypt)

;;; Code:

(define-condition crypt-error (error)
  ((message :initarg :message :reader crypt-error-message))
  (:report (lambda (condition stream)
             (format stream "encryption: ~A" (crypt-error-message condition))))
  (:documentation "A file whose encryption cannot be opened."))

(defun fail (message)
  "Signal a CRYPT-ERROR with MESSAGE."
  (error 'crypt-error :message message))

(defstruct (crypt (:copier nil))
  "What is needed to decrypt: the file KEY, the method for strings
STRING-METHOD and for streams STREAM-METHOD, each :RC4, :AES, :AES256 or
:NONE, and whether the metadata is encrypted."
  (key nil)
  (string-method :rc4)
  (stream-method :rc4)
  (encrypt-metadata t))

(defvar *padding*
  (coerce '(#x28 #xBF #x4E #x5E #x4E #x75 #x8A #x41 #x64 #x00 #x4E #x56
            #xFF #xFA #x01 #x08 #x2E #x2E #x00 #xB6 #xD0 #x68 #x3E #x80
            #x2F #x0C #xA9 #xFE #x64 #x53 #x69 #x7A)
          '(vector (unsigned-byte 8)))
  "The padding string of the password.")

(defun cat (&rest vectors)
  "Return the bytes of VECTORS joined."
  (let* ((n (reduce #'+ vectors :key #'length))
         (out (make-octets n)) (at 0))
    (dolist (v vectors out)
      (replace out v :start1 at)
      (incf at (length v)))))

(defun le-bytes (value count)
  "Return VALUE as COUNT bytes, the low one first."
  (let ((out (make-octets count)))
    (dotimes (i count out)
      (setf (aref out i) (ldb (byte 8 (* 8 i)) value)))))

(defun xor-bytes (data k)
  "Return DATA with every byte xor K."
  (map '(vector (unsigned-byte 8)) (lambda (b) (logxor b k)) data))

;;; Revisions 2 to 4

(defun legacy-key (revision o p id bits encrypt-metadata)
  "Return the file key for the empty password, of the revisions 2 to 4."
  (let* ((n (if (= revision 2) 5 (floor bits 8)))
         (hash (md5 (cat *padding* (subseq o 0 32) (le-bytes p 4) id
                         (if (and (>= revision 4) (not encrypt-metadata))
                             (make-array 4 :element-type '(unsigned-byte 8)
                                           :initial-element 255)
                             (make-octets 0))))))
    (when (>= revision 3)
      (dotimes (i 50) (setf hash (md5 (subseq hash 0 n)))))
    (subseq hash 0 n)))

(defun legacy-user-p (revision key u id)
  "True when KEY gives the U entry that the empty password should."
  (if (= revision 2)
      (equalp (rc4 key *padding*) (subseq u 0 32))
      (let ((x (rc4 key (md5 (cat *padding* id)))))
        (loop :for i :from 1 :to 19
              :do (setf x (rc4 (xor-bytes key i) x)))
        (equalp x (subseq u 0 16)))))

;;; Revisions 5 and 6

(defun hash-r6 (password salt udata)
  "Return the hash of PASSWORD, SALT and UDATA by algorithm 2.B."
  (let* ((k (sha256 (cat password salt udata))) (i 0))
    (loop
      (let* ((k1 (cat password k udata))
             (rep (make-octets (* 64 (length k1)))))
        (dotimes (j 64) (replace rep k1 :start1 (* j (length k1))))
        (let* ((e (aes-cbc-encrypt (subseq k 0 16) (subseq k 16 32) rep))
               (sum (loop :for j :below 16 :sum (aref e j)))
               (mod3 (mod sum 3)))
          (setf k (ecase mod3 (0 (sha256 e)) (1 (sha384 e)) (2 (sha512 e))))
          (incf i)
          (when (and (>= i 64) (<= (aref e (1- (length e))) (- i 32)))
            (return)))))
    (subseq k 0 32)))

(defun hash-for (revision password salt udata)
  "Return the hash that the REVISION uses."
  (if (= revision 5)
      (sha256 (cat password salt udata))
      (hash-r6 password salt udata)))

(defun modern-key (revision u ue)
  "Return the file key of the revisions 5 and 6 for the empty password."
  (let ((password (make-octets 0)) (none (make-octets 0)))
    (unless (equalp (hash-for revision password (subseq u 32 40) none)
                    (subseq u 0 32))
      (fail "a password is needed"))
    (let ((intermediate (hash-for revision password (subseq u 40 48) none)))
      (aes-cbc-decrypt intermediate (make-octets 16) (subseq ue 0 32)))))

;;; Making the handler

(defun method-of (name)
  "Return the method that the crypt filter method NAME, a string, is."
  (cond ((null name) :none)
        ((string= name "V2") :rc4)
        ((string= name "AESV2") :aes)
        ((string= name "AESV3") :aes256)
        (t :none)))

(defun make-handler (&key version revision o u oe ue p id (bits 40)
                       (encrypt-metadata t) (string-method nil)
                       (stream-method nil))
  "Return the CRYPT for the Encrypt dictionary values given: VERSION,
REVISION, the strings O, U, OE and UE, the integer P, the first string ID
of the file, BITS, ENCRYPT-METADATA, and for the versions 4 and 5 the
methods of strings and streams as :RC4, :AES, :AES256 or :NONE. Signal
CRYPT-ERROR when the file needs a password or the handler is not known."
  (declare (ignore version oe))
  (unless (member revision '(2 3 4 5 6))
    (fail "the handler is not one that is known"))
  (when (and (>= revision 5) (not (and u ue (>= (length u) 48)
                                       (>= (length ue) 32))))
    (fail "the entries of the key are missing"))
  (let ((key (if (>= revision 5)
                 (modern-key revision u ue)
                 (let ((k (legacy-key revision o (logand p #xFFFFFFFF) id
                                      bits encrypt-metadata)))
                   (unless (legacy-user-p revision k u id)
                     (fail "a password is needed"))
                   k))))
    (make-crypt :key key
                :string-method (or string-method
                                   (if (>= revision 5) :aes256 :rc4))
                :stream-method (or stream-method
                                   (if (>= revision 5) :aes256 :rc4))
                :encrypt-metadata encrypt-metadata)))

;;; Decrypting

(defun object-key (crypt number generation aes)
  "Return the key of the object NUMBER and GENERATION."
  (let* ((key (crypt-key crypt))
         (hash (md5 (cat key (le-bytes number 3) (le-bytes generation 2)
                         (if aes
                             (coerce '(#x73 #x41 #x6C #x54)
                                     '(vector (unsigned-byte 8)))
                             (make-octets 0))))))
    (subseq hash 0 (min 16 (+ (length key) 5)))))

(defun decrypt-with (crypt method number generation data)
  "Return DATA decrypted by METHOD for the object NUMBER and GENERATION."
  (ecase method
    (:none data)
    (:rc4 (rc4 (object-key crypt number generation nil) data))
    (:aes (aes-cbc-decrypt-padded
           (object-key crypt number generation t) data))
    (:aes256 (aes-cbc-decrypt-padded (crypt-key crypt) data))))

(defun decrypt-string (crypt number generation data)
  "Return the string DATA of the object NUMBER decrypted."
  (decrypt-with crypt (crypt-string-method crypt) number generation data))

(defun decrypt-stream (crypt number generation data &optional method)
  "Return the stream DATA of the object NUMBER decrypted, by METHOD when
that is given, or else the method of streams."
  (decrypt-with crypt (or method (crypt-stream-method crypt)) number
                generation data))

(defun decrypt-store (crypt kind number generation data)
  "Return DATA, the bytes of a string when KIND is :STRING and of a stream
when it is :STREAM, of the object NUMBER, decrypted."
  (if (eq kind :string)
      (decrypt-string crypt number generation data)
      (decrypt-stream crypt number generation data)))
