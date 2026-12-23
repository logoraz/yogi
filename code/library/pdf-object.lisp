(defpackage :yogi/library/pdf-object
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:export #:pdf-null #:pdf-true #:pdf-false #:pdf-eof
           #:pdf-null-p #:pdf-true-p #:pdf-false-p #:pdf-eof-p
           #:pdf-operator-p
           #:pdf-ref #:make-pdf-ref #:pdf-ref-p
           #:pdf-ref-number #:pdf-ref-generation
           #:pdf-stream #:make-pdf-stream #:pdf-stream-p
           #:pdf-stream-dict #:pdf-stream-source
           #:pdf-stream-start #:pdf-stream-end
           #:pdf-dict #:make-pdf-dict #:pdf-dict-p #:dict-get #:dict-set
           #:dict-keys #:do-dict #:dict-count
           #:pdf-string-p #:pdf-string-text
           #:lexer #:make-lexer #:lexer-data #:lexer-pos #:lexer-end
           #:skip-white #:parse-object #:parse-number
           #:read-keyword-at #:white-p
           #:delimiter-p #:name-string
           #:string-octets #:octets-string)
  (:documentation "The objects of a PDF file and how they are read from
bytes. A PDF holds eight kinds of object and they are Lisp's own where they
can be: a number is an integer or a double-float, a string is a vector of
bytes, a name is a keyword that has the case it was written in, an array is
a simple vector, and a dictionary is a hash table of names, made by
MAKE-PDF-DICT. The three that are left are the symbols PDF-TRUE, PDF-FALSE
and PDF-NULL, which are not keywords, so that no name can be mistaken for
them. A reference to another object is a PDF-REF, and a stream is a
PDF-STREAM, a dictionary with bytes that are in the file, which are only
pointed to here, and not copied.

The lexer is that of both the file and the content of a page, so a word that
is not a number, a name or one of the three above is an operator, a symbol
of the package YOGI/LIBRARY/PDF-OPERATORS, such as |Tj|. Nothing here needs
yogi or a window."))

(in-package :yogi/library/pdf-object)

;;; Code:

(defpackage :yogi/library/pdf-operators (:use))

(defvar *operators* (find-package :yogi/library/pdf-operators)
  "The package that holds the operators.")

(defvar pdf-true 'pdf-true "The value of the PDF true.")
(defvar pdf-false 'pdf-false "The value of the PDF false.")
(defvar pdf-null 'pdf-null "The value of the PDF null.")
(defvar pdf-eof 'pdf-eof "What is read at the end of the data.")

(declaim (inline pdf-true-p pdf-false-p pdf-null-p pdf-eof-p))
(defun pdf-true-p (x) "True when X is the PDF true." (eq x 'pdf-true))
(defun pdf-false-p (x) "True when X is the PDF false." (eq x 'pdf-false))
(defun pdf-null-p (x) "True when X is the PDF null." (eq x 'pdf-null))
(defun pdf-eof-p (x) "True when X says the data ended." (eq x 'pdf-eof))

(defun pdf-operator-p (x)
  "True when X is an operator, as a content stream has them."
  (and (symbolp x) x (eq (symbol-package x) *operators*)))

(defstruct (pdf-ref (:constructor make-pdf-ref (number generation))
                    (:copier nil))
  "A reference to the object NUMBER, with its GENERATION."
  (number 0 :type fixnum)
  (generation 0 :type fixnum))

(defstruct (pdf-stream (:constructor make-pdf-stream (dict source start end))
                       (:copier nil))
  "A stream: its DICT, and where its raw bytes are, from START to END in
the vector SOURCE."
  dict
  (source nil :type (or null octets))
  (start 0 :type fixnum)
  (end 0 :type fixnum))

(defstruct (pdf-dict (:constructor %make-pdf-dict (table)) (:copier nil))
  "A dictionary: a TABLE of names to objects."
  (table nil :type hash-table))

(defun make-pdf-dict ()
  "Return a new, empty dictionary."
  (%make-pdf-dict (make-hash-table :test 'eq)))

(defun dict-get (dict key &optional default)
  "Return what KEY, a name, has in DICT, or DEFAULT, and whether it had
it. A DICT that is a stream is its dictionary."
  (let ((dict (if (pdf-stream-p dict) (pdf-stream-dict dict) dict)))
    (if (pdf-dict-p dict)
        (gethash key (pdf-dict-table dict) default)
        (values default nil))))

(defun dict-set (dict key value)
  "Make KEY, a name, have VALUE in DICT. Return VALUE."
  (setf (gethash key (pdf-dict-table dict)) value))

(defun dict-count (dict)
  "Return how many names DICT has."
  (hash-table-count (pdf-dict-table dict)))

(defun dict-keys (dict)
  "Return the names of DICT, in no order."
  (loop :for key :being :the :hash-keys :of (pdf-dict-table dict)
        :collect key))

(defmacro do-dict ((key value dict) &body body)
  "Run BODY for each KEY and VALUE of the dictionary DICT."
  `(maphash (lambda (,key ,value) (declare (ignorable ,key ,value)) ,@body)
            (pdf-dict-table ,dict)))

(defun pdf-string-p (x)
  "True when X is a PDF string, which is a vector of bytes."
  (typep x 'octets))

(defun octets-string (octets)
  "Return the bytes OCTETS as a string, a character for each byte."
  (let ((string (make-string (length octets))))
    (dotimes (i (length octets) string)
      (setf (char string i) (code-char (aref octets i))))))

(defun string-octets (string)
  "Return STRING as bytes, the low 8 bits of each character."
  (let ((octets (make-octets (length string))))
    (dotimes (i (length string) octets)
      (setf (aref octets i) (logand 255 (char-code (char string i)))))))

(defun pdf-string-text (octets)
  "Return the text of the PDF string OCTETS: UTF-16 when it starts with the
byte order mark, UTF-8 when it starts with that mark, and else one
character for a byte, which is what PDFDocEncoding comes to for the
letters."
  (let ((n (length octets)))
    (cond ((and (>= n 2) (= (aref octets 0) 254) (= (aref octets 1) 255))
           (with-output-to-string (out)
             (loop :for i :from 2 :below (1- n) :by 2
                   :for code := (+ (* 256 (aref octets i))
                                   (aref octets (1+ i)))
                   :do (when (and (<= #xd800 code #xdbff) (< (+ i 3) n))
                         (let ((low (+ (* 256 (aref octets (+ i 2)))
                                       (aref octets (+ i 3)))))
                           (when (<= #xdc00 low #xdfff)
                             (setf code (+ #x10000
                                           (ash (- code #xd800) 10)
                                           (- low #xdc00)))
                             (incf i 2))))
                       (write-char (code-char code) out))))
          ((and (>= n 3) (= (aref octets 0) 239) (= (aref octets 1) 187)
                (= (aref octets 2) 191))
           (handler-case
               (sb-ext:octets-to-string octets :start 3
                                               :external-format :utf-8)
             (error () (octets-string octets))))
          (t (octets-string octets)))))

;;; Characters

(declaim (inline white-p delimiter-p regular-p))
(defun white-p (byte)
  "True when BYTE is white space in a PDF: NUL, tab, line feed, form feed,
carriage return or space."
  (declare (type (unsigned-byte 8) byte))
  (or (= byte 32) (= byte 10) (= byte 13) (= byte 9) (= byte 0)
      (= byte 12)))

(defun delimiter-p (byte)
  "True when BYTE is one of the characters ( ) < > [ ] { } / %."
  (declare (type (unsigned-byte 8) byte))
  (or (= byte 40) (= byte 41) (= byte 60) (= byte 62) (= byte 91)
      (= byte 93) (= byte 123) (= byte 125) (= byte 47) (= byte 37)))

(defun regular-p (byte)
  "True when BYTE is a character that is neither white space nor a
delimiter."
  (declare (type (unsigned-byte 8) byte))
  (not (or (white-p byte) (delimiter-p byte))))

(defun digit-value (byte radix)
  "Return the value of BYTE as a digit of RADIX, or NIL."
  (declare (type (unsigned-byte 8) byte) (type (integer 2 16) radix))
  (let ((value (cond ((<= 48 byte 57) (- byte 48))
                     ((<= 65 byte 70) (- byte 55))
                     ((<= 97 byte 102) (- byte 87)))))
    (and value (< value radix) value)))

;;; Lexer

(defstruct (lexer (:constructor make-lexer (data &optional (pos 0)
                                                 (end (length data))))
                  (:copier nil))
  "What a PDF is read from: the bytes DATA, the place POS in them, and
where they END."
  (data nil :type octets)
  (pos 0 :type fixnum)
  (end 0 :type fixnum))

(defun skip-white (lexer)
  "Move LEXER over white space and comments."
  (let ((data (lexer-data lexer))
        (pos (lexer-pos lexer))
        (end (lexer-end lexer)))
    (declare (type octets data) (type fixnum pos end))
    (loop
      (cond ((>= pos end) (return))
            ((white-p (aref data pos)) (incf pos))
            ((= (aref data pos) 37)
             (loop :while (and (< pos end)
                               (/= (aref data pos) 10)
                               (/= (aref data pos) 13))
                   :do (incf pos)))
            (t (return))))
    (setf (lexer-pos lexer) pos)))

(defun name-string (name)
  "Return the text of the name NAME, which is a keyword."
  (symbol-name name))

(defun read-regular (lexer)
  "Read the regular characters at LEXER as a string, and move over them."
  (let* ((data (lexer-data lexer))
         (start (lexer-pos lexer))
         (end (lexer-end lexer))
         (pos start))
    (declare (type fixnum start end pos) (type octets data))
    (loop :while (and (< pos end) (regular-p (aref data pos)))
          :do (incf pos))
    (setf (lexer-pos lexer) pos)
    (let ((string (make-string (- pos start))))
      (dotimes (i (- pos start) string)
        (setf (char string i) (code-char (aref data (+ start i))))))))

(defun read-keyword-at (lexer)
  "Skip white space and read the word at LEXER, or NIL when what is there
is not a word."
  (skip-white lexer)
  (let ((pos (lexer-pos lexer)))
    (if (and (< pos (lexer-end lexer))
             (regular-p (aref (lexer-data lexer) pos)))
        (read-regular lexer)
        nil)))

(defun parse-number (text)
  "Return the number that TEXT writes, an integer or a double-float, or NIL
when it is not one. Be as lenient as the readers of PDF are: more than one
sign, and a point with no digits on a side, do no harm."
  (let ((n (length text)) (i 0) (sign 1) (mantissa 0) (scale 0)
        (digits 0) (point nil))
    (declare (type fixnum n i digits scale))
    (loop :while (and (< i n) (member (char text i) '(#\+ #\-)))
          :do (when (char= (char text i) #\-) (setf sign -1))
              (incf i))
    (loop :while (< i n)
          :do (let* ((c (char text i)) (d (digit-char-p c)))
                (cond (d (setf mantissa (+ (* mantissa 10) d))
                         (incf digits)
                         (when point (incf scale)))
                      ((and (char= c #\.) (not point)) (setf point t))
                      ((char= c #\-) nil)
                      (t (return-from parse-number nil))))
              (incf i))
    (cond ((zerop digits) nil)
          (point (coerce (* sign (/ mantissa (expt 10 scale)))
                         'double-float))
          (t (* sign mantissa)))))

(defun read-literal-string (lexer)
  "Read a string in parentheses, the open one having been read."
  (let ((data (lexer-data lexer))
        (pos (lexer-pos lexer))
        (end (lexer-end lexer))
        (depth 1)
        (out (make-array 32 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (declare (type octets data) (type fixnum pos end depth))
    (loop
      (when (>= pos end) (return))
      (let ((byte (aref data pos)))
        (incf pos)
        (case byte
          (40 (incf depth) (vector-push-extend byte out))
          (41 (decf depth)
           (when (zerop depth) (return))
           (vector-push-extend byte out))
          (92
           (when (>= pos end) (return))
           (let ((next (aref data pos)))
             (incf pos)
             (case next
               (110 (vector-push-extend 10 out))
               (114 (vector-push-extend 13 out))
               (116 (vector-push-extend 9 out))
               (98 (vector-push-extend 8 out))
               (102 (vector-push-extend 12 out))
               (13 (when (and (< pos end) (= (aref data pos) 10))
                     (incf pos)))
               (10 nil)
               (t
                (if (<= 48 next 55)
                    (let ((value (- next 48)))
                      (loop :repeat 2
                            :while (and (< pos end)
                                        (<= 48 (aref data pos) 55))
                            :do (setf value (+ (* value 8)
                                               (- (aref data pos) 48)))
                                (incf pos))
                      (vector-push-extend (logand value 255) out))
                    (vector-push-extend next out))))))
          (13 (when (and (< pos end) (= (aref data pos) 10)) (incf pos))
           (vector-push-extend 10 out))
          (t (vector-push-extend byte out)))))
    (setf (lexer-pos lexer) pos)
    (coerce out 'octets)))

(defun read-hex-string (lexer)
  "Read a string in angle brackets, the open one having been read."
  (let ((data (lexer-data lexer))
        (pos (lexer-pos lexer))
        (end (lexer-end lexer))
        (out (make-array 16 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
        (high nil))
    (declare (type octets data) (type fixnum pos end))
    (loop
      (when (>= pos end) (return))
      (let ((byte (aref data pos)))
        (incf pos)
        (when (= byte 62) (return))
        (let ((d (digit-value byte 16)))
          (when d
            (if high
                (progn (vector-push-extend (+ (* 16 high) d) out)
                       (setf high nil))
                (setf high d))))))
    (when high (vector-push-extend (* 16 high) out))
    (setf (lexer-pos lexer) pos)
    (coerce out 'octets)))

(defun read-name (lexer)
  "Read a name, the slash having been read, and return it as a keyword."
  (let* ((text (read-regular lexer))
         (hash (position #\# text)))
    (when hash
      (let ((out (make-string-output-stream)) (i 0) (n (length text)))
        (loop :while (< i n)
              :do (let ((c (char text i)))
                    (if (and (char= c #\#) (< (+ i 2) n)
                             (digit-char-p (char text (+ i 1)) 16)
                             (digit-char-p (char text (+ i 2)) 16))
                        (progn (write-char
                                (code-char (parse-integer text
                                                          :start (1+ i)
                                                          :end (+ i 3)
                                                          :radix 16))
                                out)
                               (incf i 3))
                        (progn (write-char c out) (incf i)))))
        (setf text (get-output-stream-string out))))
    (values (intern text :keyword))))

(defparameter *max-depth* 200
  "How deep arrays and dictionaries may be nested.")

(defun parse-object (lexer &optional (depth 0))
  "Read the object at LEXER, and move after it. A number that is followed
by a number and R is a reference. At the end of the data, or at a closing
bracket that nothing opened, return PDF-EOF as the first value, and the
bracket as a second value."
  (declare (type fixnum depth))
  (skip-white lexer)
  (let ((data (lexer-data lexer))
        (pos (lexer-pos lexer))
        (end (lexer-end lexer)))
    (declare (type octets data) (type fixnum pos end))
    (when (>= pos end)
      (return-from parse-object 'pdf-eof))
    (when (> depth *max-depth*)
      (error "PDF objects are nested too deep"))
    (let ((byte (aref data pos)))
      (cond
        ((= byte 47)
         (setf (lexer-pos lexer) (1+ pos))
         (read-name lexer))
        ((= byte 40)
         (setf (lexer-pos lexer) (1+ pos))
         (read-literal-string lexer))
        ((= byte 60)
         (if (and (< (1+ pos) end) (= (aref data (1+ pos)) 60))
             (progn (setf (lexer-pos lexer) (+ pos 2))
                    (parse-dictionary lexer depth))
             (progn (setf (lexer-pos lexer) (1+ pos))
                    (read-hex-string lexer))))
        ((= byte 91)
         (setf (lexer-pos lexer) (1+ pos))
         (parse-array lexer depth))
        ((or (= byte 93) (= byte 62) (= byte 41) (= byte 125)
             (= byte 123))
         (setf (lexer-pos lexer) (1+ pos))
         (if (and (= byte 62) (< (1+ pos) end) (= (aref data (1+ pos)) 62))
             (progn (setf (lexer-pos lexer) (+ pos 2))
                    (values 'pdf-eof :end-dict))
             (values 'pdf-eof (code-char byte))))
        (t
         (let* ((text (read-regular lexer))
                (number (and (or (digit-char-p (char text 0))
                                 (find (char text 0) "+-."))
                             (parse-number text))))
           (cond
             ((null number)
              (cond ((string= text "true") 'pdf-true)
                    ((string= text "false") 'pdf-false)
                    ((string= text "null") 'pdf-null)
                    (t (values (intern text *operators*)))))
             ((and (integerp number) (<= 0 number) (digit-char-p
                                                    (char text 0)))
              (or (try-reference lexer number) number))
             (t number))))))))

(defun try-reference (lexer number)
  "After the integer NUMBER, look for a generation and R, and when they
are there, move over them and return the reference, or else leave LEXER
where it is and return NIL."
  (let ((save (lexer-pos lexer)))
    (skip-white lexer)
    (let ((data (lexer-data lexer)) (pos (lexer-pos lexer))
          (end (lexer-end lexer)) (generation 0) (digits 0))
      (declare (type octets data) (type fixnum pos end generation digits))
      (loop :while (and (< pos end) (<= 48 (aref data pos) 57)
                        (< digits 6))
            :do (setf generation (+ (* generation 10) (- (aref data pos) 48)))
                (incf digits) (incf pos))
      (when (and (plusp digits)
                 (< pos end) (white-p (aref data pos)))
        (loop :while (and (< pos end) (white-p (aref data pos)))
              :do (incf pos))
        (when (and (< pos end) (= (aref data pos) 82)
                   (or (>= (1+ pos) end) (not (regular-p (aref data
                                                              (1+ pos))))))
          (setf (lexer-pos lexer) (1+ pos))
          (return-from try-reference (make-pdf-ref number generation)))))
    (setf (lexer-pos lexer) save)
    nil))

(defun parse-array (lexer depth)
  "Read the elements of an array, the bracket having been read."
  (let ((items '()))
    (loop
      (multiple-value-bind (object closing) (parse-object lexer (1+ depth))
        (declare (ignore closing))
        (when (pdf-eof-p object) (return))
        (push object items)))
    (coerce (nreverse items) 'simple-vector)))

(defun parse-dictionary (lexer depth)
  "Read the pairs of a dictionary, the opening of it having been read."
  (let ((dict (make-pdf-dict)) (key nil))
    (loop
      (multiple-value-bind (object closing) (parse-object lexer (1+ depth))
        (cond ((pdf-eof-p object)
               (when (or (eq closing :end-dict) (null closing)
                         (eql closing #\>))
                 (return))
               (when (eql closing #\])
                 nil))
              ((null key)
               (when (keywordp object) (setf key object)))
              (t (unless (pdf-operator-p object)
                   (dict-set dict key object))
                 (setf key nil)))))
    dict))
