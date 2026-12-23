(defpackage :yogi/library/pdf-file
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets
                #:octets)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:dict-keys
                #:dict-set
                #:lexer-end
                #:lexer-pos
                #:make-lexer
                #:make-pdf-dict
                #:make-pdf-ref
                #:make-pdf-stream
                #:parse-object
                #:pdf-dict-p
                #:pdf-eof-p
                #:pdf-false-p
                #:pdf-null
                #:pdf-null-p
                #:pdf-ref-generation
                #:pdf-ref-number
                #:pdf-ref-p
                #:pdf-stream-dict
                #:pdf-stream-end
                #:pdf-stream-p
                #:pdf-stream-source
                #:pdf-stream-start
                #:read-keyword-at
                #:skip-white
                #:white-p)
  (:import-from :yogi/library/pdf-crypt
                #:crypt-error
                #:crypt-p
                #:crypt-encrypt-metadata
                #:decrypt-store
                #:make-handler)
  (:import-from :yogi/library/pdf-filter
                #:decode-filter
                #:filter-name
                #:image-filter-p)
  (:export #:pdf-error
           #:pdf-document
           #:pdf-document-p
           #:open-pdf
           #:read-file-octets
           #:pdf-trailer
           #:pdf-version
           #:pdf-repaired-p
           #:pdf-encrypted-p
           #:get-object
           #:resolve
           #:ref
           #:ref-array
           #:ref-number
           #:stream-data
           #:stream-filters
           #:object-numbers)
  (:documentation "A PDF file, opened: the table that says where each object
is, the objects that are read when they are asked for, and the data of the
streams.

The table is read from the end of the file as the file says, and followed
back through the earlier ones it points to, tables and streams of tables
both. When the file does not have a good one, as when it was cut short or
changed after it was made, the whole file is scanned for its objects and
the last of each is taken, which is what the readers of PDF do. Objects that
are packed into streams are read from there.

Reading is lazy and keeps what it has read. A file that is encrypted with the
standard handler is decrypted with the empty password as it is read; one that
needs a password cannot be opened. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-file)

;;; Code:

(define-condition pdf-error (error)
  ((message :initarg :message :reader pdf-error-message))
  (:report (lambda (condition stream)
             (format stream "PDF: ~A" (pdf-error-message condition))))
  (:documentation "A file that cannot be read as a PDF."))

(defun fail (control &rest arguments)
  "Signal a PDF-ERROR with the message CONTROL and ARGUMENTS make."
  (error 'pdf-error :message (apply #'format nil control arguments)))

(defstruct (pdf-document (:conc-name doc-) (:constructor %make-document)
                         (:copier nil))
  "An open PDF: the bytes it is read from, DATA, where the header started,
the table of OBJECTS, and what has been read."
  (data nil :type octets)
  (header 0 :type fixnum)
  (version "1.0")
  (xref (make-hash-table) :type hash-table)
  (cache (make-hash-table) :type hash-table)
  (trailer nil)
  (repaired nil)
  (busy '())
  (crypt nil)
  (encrypt-number nil)
  (streams (make-hash-table) :type hash-table))

(defun pdf-trailer (doc)
  "Return the trailer dictionary of DOC."
  (doc-trailer doc))

(defun pdf-version (doc)
  "Return the version that the header of DOC says, as a string."
  (doc-version doc))

(defun pdf-repaired-p (doc)
  "True when the table of objects of DOC was not good and was made by
scanning the file."
  (doc-repaired doc))

(defun pdf-encrypted-p (doc)
  "True when the trailer of DOC has an Encrypt entry."
  (and (dict-get (doc-trailer doc) :|Encrypt|) t))

(defun object-numbers (doc)
  "Return the numbers of the objects that DOC has, sorted."
  (sort (loop :for key :being :the :hash-keys :of (doc-xref doc)
              :collect key)
        #'<))

(defun read-file-octets (path)
  "Return the bytes of the file at PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((data (make-octets (file-length in))))
      (read-sequence data in)
      data)))

;;; Searching

(defun search-octets (needle data &key (start 0) (end (length data))
                                    from-end)
  "Return the place of the string NEEDLE in DATA between START and END, the
first, or the last when FROM-END is true, or NIL."
  (declare (type octets data) (type simple-string needle)
           (type fixnum start end) (optimize speed))
  (let* ((n (length needle))
         (first (char-code (char needle 0))))
    (declare (type fixnum n first))
    (flet ((at (i)
             (and (= (aref data i) first)
                  (loop :for k :from 1 :below n
                        :always (= (aref data (+ i k))
                                   (char-code (char needle k)))))))
      (if from-end
          (loop :for i :from (- end n) :downto start
                :when (at i) :return i)
          (loop :for i :from start :to (- end n)
                :when (at i) :return i)))))

;;; Reading an object

(defun make-doc-lexer (doc position)
  "Return a lexer on the data of DOC at POSITION, counting from the header."
  (make-lexer (doc-data doc) (+ position (doc-header doc))))

(defun read-integer-token (lexer)
  "Read the next word as an integer, or return NIL and leave LEXER where
it was."
  (let ((save (lexer-pos lexer)))
    (let ((object (parse-object lexer)))
      (if (integerp object)
          object
          (progn (setf (lexer-pos lexer) save) nil)))))

(defun skip-eol (data pos end)
  "Return the place after the end of the line at POS in DATA."
  (declare (type octets data) (type fixnum pos end))
  (cond ((and (< pos end) (= (aref data pos) 13))
         (if (and (< (1+ pos) end) (= (aref data (1+ pos)) 10))
             (+ pos 2)
             (1+ pos)))
        ((and (< pos end) (= (aref data pos) 10)) (1+ pos))
        (t pos)))

(defun stream-length (doc dict)
  "Return the Length that DICT says, resolving a reference, or NIL when
there is none that makes sense."
  (let ((length (ignore-errors (resolve doc (dict-get dict :|Length|)))))
    (and (integerp length) (>= length 0) length)))

(defun find-stream-end (data start end)
  "Return where the bytes of a stream that starts at START in DATA end,
which is before the end of line that comes before endstream, looking from
START, or END when there is no endstream."
  (let ((mark (search-octets "endstream" data :start start :end end)))
    (if mark
        (let ((stop mark))
          (when (and (> stop start) (= (aref data (1- stop)) 10))
            (decf stop))
          (when (and (> stop start) (= (aref data (1- stop)) 13))
            (decf stop))
          stop)
        end)))

(defun read-indirect (doc position &optional number)
  "Read the object that starts at POSITION as N G obj, and return it and
its number and generation. When NUMBER is given the object must have it.
Return NIL when what is there is not such an object."
  (let* ((lexer (make-doc-lexer doc position))
         (data (doc-data doc))
         (end (lexer-end lexer))
         (n (read-integer-token lexer))
         (g (and n (read-integer-token lexer)))
         (word (and g (read-keyword-at lexer))))
    (when (and word (string= word "obj") (or (null number) (= n number)))
      (let ((object (parse-object lexer)))
        (when (pdf-eof-p object) (setf object 'pdf-null))
        (when (pdf-dict-p object)
          (let ((word (let ((save (lexer-pos lexer)))
                        (prog1 (read-keyword-at lexer)
                          (setf (lexer-pos lexer) save)))))
            (when (and word (string= word "stream"))
              (read-keyword-at lexer)
              (let* ((start (skip-eol data (lexer-pos lexer) end))
                     (length (stream-length doc object))
                     (stop (and length (<= (+ start length) end)
                                (+ start length))))
                (unless (and stop
                             (let ((check (make-lexer data stop end)))
                               (equal "endstream"
                                      (let ((w (read-keyword-at check)))
                                        (and w (subseq w 0
                                                       (min 9
                                                            (length w))))))))
                  (setf stop (find-stream-end data start end)))
                (setf object (make-pdf-stream object data start stop))))))
        (values object n g)))))

;;; Table of objects

(defun note-entry (doc number entry)
  "Record ENTRY for the object NUMBER in DOC unless it has one."
  (unless (nth-value 1 (gethash number (doc-xref doc)))
    (setf (gethash number (doc-xref doc)) entry)))

(defun read-xref-table (doc lexer)
  "Read the sections of an xref table at LEXER, after the word xref, and
the trailer after them. Return the trailer."
  (loop
    (skip-white lexer)
    (let ((save (lexer-pos lexer)))
      (let ((first (read-integer-token lexer)))
        (cond
          ((null first)
           (setf (lexer-pos lexer) save)
           (let ((word (read-keyword-at lexer)))
             (unless (equal word "trailer")
               (fail "no trailer after the table"))
             (let ((trailer (parse-object lexer)))
               (unless (pdf-dict-p trailer) (fail "bad trailer"))
               (return trailer))))
          (t
           (let ((count (or (read-integer-token lexer)
                            (fail "bad xref section"))))
             (dotimes (i count)
               (let ((offset (read-integer-token lexer))
                     (generation (read-integer-token lexer))
                     (flag (read-keyword-at lexer)))
                 (unless (and offset generation flag)
                   (fail "bad xref entry"))
                 (when (string= flag "n")
                   (note-entry doc (+ first i)
                               (list :offset offset generation))))))))))))

(defun field-value (data pos width)
  "Return the number of WIDTH bytes at POS in DATA, big end first."
  (declare (type octets data) (type fixnum pos width))
  (let ((value 0))
    (dotimes (i width value)
      (setf value (+ (* value 256) (aref data (+ pos i)))))))

(defun read-xref-stream (doc stream)
  "Read the entries of the xref stream STREAM into DOC, and return its
dictionary, which is the trailer."
  (let* ((dict (pdf-stream-dict stream))
         (widths (map 'list #'identity (dict-get dict :|W|)))
         (size (dict-get dict :|Size| 0))
         (index (let ((i (dict-get dict :|Index|)))
                  (if (vectorp i) (map 'list #'identity i) (list 0 size))))
         (data (stream-data doc stream))
         (row (reduce #'+ widths))
         (pos 0))
    (unless (and (= (length widths) 3) (plusp row)) (fail "bad xref stream"))
    (loop :for (first count) :on index :by #'cddr
          :do (dotimes (i count)
                (when (> (+ pos row) (length data)) (return))
                (let* ((type (if (zerop (first widths))
                                 1
                                 (field-value data pos (first widths))))
                       (a (field-value data (+ pos (first widths))
                                       (second widths)))
                       (b (field-value data (+ pos (first widths)
                                              (second widths))
                                       (third widths))))
                  (incf pos row)
                  (case type
                    (1 (note-entry doc (+ first i) (list :offset a b)))
                    (2 (note-entry doc (+ first i) (list :packed a b)))))))
    dict))

(defun read-xref-at (doc position)
  "Read the table, or the stream that is a table, at POSITION, and the ones
that it leads back to. Return the trailer of the first."
  (let ((seen '()) (first nil))
    (loop
      (when (member position seen) (return))
      (push position seen)
      (let* ((lexer (make-doc-lexer doc position))
             (save (lexer-pos lexer))
             (word (read-keyword-at lexer))
             (trailer
               (cond
                 ((equal word "xref") (read-xref-table doc lexer))
                 (t (setf (lexer-pos lexer) save)
                    (let ((object (read-indirect doc position)))
                      (unless (and (pdf-stream-p object)
                                   (eq :|XRef|
                                       (dict-get object :|Type|)))
                        (fail "no xref at ~D" position))
                      (read-xref-stream doc object))))))
        (unless first (setf first trailer))
        (let ((hybrid (dict-get trailer :|XRefStm|)))
          (when (integerp hybrid)
            (ignore-errors (read-xref-at-stream-only doc hybrid))))
        (let ((previous (dict-get trailer :|Prev|)))
          (if (integerp previous)
              (setf position previous)
              (return)))))
    first))

(defun read-xref-at-stream-only (doc position)
  "Read the xref stream at POSITION into DOC, for a hybrid file."
  (let ((object (read-indirect doc position)))
    (when (pdf-stream-p object)
      (read-xref-stream doc object))))

(defun find-startxref (doc)
  "Return the place that the last startxref of DOC points to, or NIL."
  (let* ((data (doc-data doc))
         (end (length data))
         (mark (search-octets "startxref" data
                              :start (max 0 (- end 2048)) :from-end t)))
    (when mark
      (let ((lexer (make-lexer data (+ mark 9) end)))
        (let ((number (parse-object lexer)))
          (and (integerp number) number))))))

;;; Repair

(defun scan-objects (doc)
  "Find the objects of DOC by looking through the whole file, noting the
last of each, and look for trailers. Return a trailer dictionary, or NIL."
  (let* ((data (doc-data doc))
         (end (length data))
         (trailer nil)
         (found (make-hash-table))
         (streams '()))
    (declare (type octets data) (type fixnum end))
    ;; objects: a number, a generation and obj, at the start of a word
    (let ((i 0))
      (declare (type fixnum i))
      (loop :while (< i end)
            :do (let ((mark (search-octets "obj" data :start i)))
                  (unless mark (return))
                  (setf i (+ mark 3))
                  (when (and (> mark 3)
                             (or (>= (+ mark 3) end)
                                 (not (<= 97 (aref data (+ mark 3)) 122)))
                             (white-p (aref data (1- mark))))
                    (let ((p (1- mark)))
                      (loop :while (and (>= p 0) (white-p (aref data p)))
                            :do (decf p))
                      (let ((g-end (1+ p)))
                        (loop :while (and (>= p 0) (<= 48 (aref data p) 57))
                              :do (decf p))
                        (let ((g-start (1+ p)))
                          (when (and (< g-start g-end) (>= p 0)
                                     (white-p (aref data p)))
                            (loop :while (and (>= p 0)
                                              (white-p (aref data p)))
                                  :do (decf p))
                            (let ((n-end (1+ p)))
                              (loop :while (and (>= p 0)
                                                (<= 48 (aref data p) 57))
                                    :do (decf p))
                              (let ((n-start (1+ p)))
                                (when (and (< n-start n-end)
                                           (or (< p 0)
                                               (not (<= 48 (aref data p)
                                                        57))))
                                  (let ((number
                                          (parse-integer
                                           (map 'string #'code-char
                                                (subseq data n-start n-end))))
                                        (gen (parse-integer
                                              (map 'string #'code-char
                                                   (subseq data g-start
                                                           g-end)))))
                                    (setf (gethash number found)
                                          (list :offset
                                                (- n-start (doc-header doc))
                                                gen))))))))))))))
    (setf (doc-xref doc) found)
    ;; trailers
    (let ((i 0))
      (loop
        (let ((mark (search-octets "trailer" data :start i)))
          (unless mark (return))
          (setf i (+ mark 7))
          (let* ((lexer (make-lexer data i end))
                 (object (ignore-errors (parse-object lexer))))
            (when (and (pdf-dict-p object) (dict-get object :|Root|))
              (setf trailer object))))))
    ;; xref streams and object streams
    (loop :for number :being :the :hash-keys :of found
          :using (hash-value entry)
          :do (let ((object (ignore-errors
                             (read-indirect doc (second entry) number))))
                (when (pdf-stream-p object)
                  (case (dict-get object :|Type|)
                    (:|XRef| (when (dict-get object :|Root|)
                               (setf trailer (pdf-stream-dict object))))
                    (:|ObjStm| (push (cons number object) streams))))))
    (dolist (item (sort streams #'< :key #'car))
      (ignore-errors (register-object-stream doc (car item) (cdr item))))
    (unless trailer
      ;; no trailer: look for the catalog
      (loop :for number :being :the :hash-keys :of (doc-xref doc)
            :do (let ((object (ignore-errors (get-object doc number))))
                  (when (and (pdf-dict-p object)
                             (eq :|Catalog| (dict-get object :|Type|)))
                    (setf trailer (make-pdf-dict))
                    (dict-set trailer :|Root| (make-pdf-ref number 0))
                    (return)))))
    trailer))

(defun register-object-stream (doc number stream)
  "Note the objects that the object stream NUMBER packs, for the repair of
a table, those that the file does not already have."
  (let* ((data (stream-data doc stream))
         (count (dict-get stream :|N| 0))
         (lexer (make-lexer data)))
    (dotimes (i count)
      (let ((object-number (read-integer-token lexer))
            (offset (read-integer-token lexer)))
        (declare (ignorable offset))
        (when object-number
          (let ((old (gethash object-number (doc-xref doc))))
            (unless (and old (eq (first old) :offset))
              (setf (gethash object-number (doc-xref doc))
                    (list :packed number i)))))))))

;;; Objects

(defun decrypt-object (doc object number generation)
  "Return OBJECT, read from the object NUMBER with GENERATION, with its
strings and the data of its streams decrypted. Dictionaries and arrays are
changed in place."
  (let ((crypt (doc-crypt doc)))
    (labels ((walk (x)
               (cond
                 ((typep x '(simple-array (unsigned-byte 8) (*)))
                  (decrypt-store crypt :string number generation x))
                 ((simple-vector-p x)
                  (dotimes (i (length x) x)
                    (setf (aref x i) (walk (aref x i)))))
                 ((pdf-dict-p x)
                  (dolist (key (dict-keys x) x)
                    (dict-set x key (walk (dict-get x key)))))
                 (t x))))
      (if (pdf-stream-p object)
          (let* ((dict (pdf-stream-dict object))
                 (type (dict-get dict :|Type|)))
            (walk dict)
            (if (or (eq type :|XRef|)
                    (and (eq type :|Metadata|)
                         (not (crypt-encrypt-metadata crypt)))
                    (identity-crypt-p doc object))
                object
                (let ((data (decrypt-store
                             crypt :stream number generation
                             (subseq (pdf-stream-source object)
                                     (pdf-stream-start object)
                                     (pdf-stream-end object)))))
                  (make-pdf-stream dict data 0 (length data)))))
          (walk object)))))

(defun identity-crypt-p (doc stream)
  "True when the filters of STREAM start with a Crypt filter that is the
identity, so that the data is not encrypted."
  (let ((first (first (stream-filters doc stream))))
    (and first (eq (first first) :|Crypt|)
         (let ((params (second first)))
           (or (null params)
               (member (dict-get params :|Name|) '(nil :|Identity|)))))))

(defun read-decrypted (doc position number)
  "Read the object NUMBER at POSITION as READ-INDIRECT does, and decrypt it
when the file is encrypted. The object that holds the Encrypt dictionary is
not."
  (multiple-value-bind (object n g) (read-indirect doc position number)
    (cond ((null object) nil)
          ((and (crypt-p (doc-crypt doc))
                (not (eql number (doc-encrypt-number doc))))
           (values (decrypt-object doc object n g) n g))
          (t (values object n g)))))

(defun get-object (doc number)
  "Return the object NUMBER of DOC, reading it the first time, or the PDF
null when it is not there."
  (multiple-value-bind (cached found) (gethash number (doc-cache doc))
    (cond
      (found cached)
      ((member number (doc-busy doc)) 'pdf-null)
      (t
       (push number (doc-busy doc))
       (unwind-protect
            (let* ((entry (gethash number (doc-xref doc)))
                   (object
                     (handler-case
                         (case (first entry)
                           (:offset (or (read-decrypted doc (second entry)
                                                        number)
                                        (and (not (doc-repaired doc))
                                             (progn (repair doc)
                                                    (get-object doc
                                                                number)))
                                        'pdf-null))
                           (:packed (read-packed doc number (second entry)
                                                 (third entry)))
                           (t 'pdf-null))
                       (pdf-error () 'pdf-null))))
              (setf (gethash number (doc-cache doc)) object))
         (pop (doc-busy doc)))))))

(defun repair (doc)
  "Make the table of DOC again by scanning the file, once."
  (setf (doc-repaired doc) t)
  (clrhash (doc-cache doc))
  (let ((trailer (scan-objects doc)))
    (when (and trailer (not (dict-get (doc-trailer doc) :|Root|)))
      (setf (doc-trailer doc) trailer))
    (when (and trailer (null (doc-trailer doc)))
      (setf (doc-trailer doc) trailer))))

(defun packed-objects (doc stream-number)
  "Return the vector of the objects of the object stream STREAM-NUMBER of
DOC, read once."
  (or (gethash stream-number (doc-streams doc))
      (setf (gethash stream-number (doc-streams doc))
            (let* ((stream (get-object doc stream-number)))
              (unless (pdf-stream-p stream) (fail "no object stream"))
              (let* ((data (stream-data doc stream))
                     (count (or (resolve doc (dict-get stream :|N|)) 0))
                     (first (or (resolve doc (dict-get stream :|First|)) 0))
                     (lexer (make-lexer data))
                     (pairs '()))
                (dotimes (i count)
                  (let ((n (read-integer-token lexer))
                        (o (read-integer-token lexer)))
                    (when (and n o) (push (cons n o) pairs))))
                (setf pairs (nreverse pairs))
                (coerce
                 (loop :for (n . o) :in pairs
                       :collect (cons n
                                      (let ((l (make-lexer data (+ first o))))
                                        (let ((object (parse-object l)))
                                          (if (pdf-eof-p object)
                                              'pdf-null
                                              object)))))
                 'simple-vector))))))

(defun read-packed (doc number stream-number index)
  "Return the object NUMBER that is the INDEXth of the object stream
STREAM-NUMBER."
  (let* ((objects (packed-objects doc stream-number))
         (item (and (< index (length objects)) (aref objects index))))
    (if (and item (= (car item) number))
        (cdr item)
        (let ((other (find number objects :key #'car)))
          (if other (cdr other) 'pdf-null)))))

(defun resolve (doc object)
  "Return OBJECT, or the object it refers to when it is a reference, and so
on through references."
  (loop :repeat 32
        :while (pdf-ref-p object)
        :do (setf object (get-object doc (pdf-ref-number object))))
  (if (pdf-ref-p object) 'pdf-null object))

(defun ref (doc dict key &optional default)
  "Return what KEY has in the dictionary DICT, resolved, or DEFAULT when it
has none or has the null."
  (let ((value (resolve doc (dict-get dict key))))
    (if (or (null value) (pdf-null-p value)) default value)))

(defun ref-array (doc dict key)
  "Return the array that KEY has in DICT, with its elements resolved, or
NIL when there is none."
  (let ((value (ref doc dict key)))
    (and (simple-vector-p value)
         (map 'simple-vector (lambda (x) (resolve doc x)) value))))

(defun ref-number (doc dict key &optional default)
  "Return the number that KEY has in DICT, resolved, or DEFAULT."
  (let ((value (ref doc dict key)))
    (if (realp value) value default)))

;;; Streams

(defun stream-filters (doc stream)
  "Return the filters of STREAM as a list of the names and the parameters
of each, a dictionary or NIL."
  (let* ((dict (pdf-stream-dict stream))
         (filter (resolve doc (or (dict-get dict :|Filter|)
                                  (dict-get dict :|F|))))
         (params (resolve doc (or (dict-get dict :|DecodeParms|)
                                  (dict-get dict :|DP|)))))
    (cond ((keywordp filter)
           (list (list filter (if (pdf-dict-p params) params
                                  (and (simple-vector-p params)
                                       (plusp (length params))
                                       (resolve doc (aref params 0)))))))
          ((simple-vector-p filter)
           (loop :for i :from 0 :below (length filter)
                 :collect (list (resolve doc (aref filter i))
                                (let ((p (and (simple-vector-p params)
                                              (< i (length params))
                                              (resolve doc (aref params
                                                                 i)))))
                                  (and (pdf-dict-p p) p)))))
          (t '()))))

(defun raw-data (stream)
  "Return the bytes of STREAM as they are in the file."
  (subseq (pdf-stream-source stream) (pdf-stream-start stream)
          (pdf-stream-end stream)))

(defun stream-data (doc stream)
  "Return the bytes of STREAM with its filters undone. When a filter that
makes a picture comes first, stop there and return the bytes as they are
then, and the name and parameters of that filter as the second and third
values. The bytes of a stream in an encrypted file were decrypted when the
object was read."
  (when (and (pdf-encrypted-p doc)
             (not (crypt-p (doc-crypt doc)))
             (not (eq :|XRef| (dict-get stream :|Type|))))
    (fail "~A" (if (stringp (doc-crypt doc))
                   (doc-crypt doc)
                   "the file is encrypted")))
  (let ((data (raw-data stream)))
    (dolist (item (stream-filters doc stream) (values data nil nil))
      (destructuring-bind (name params) item
        (when (image-filter-p name)
          (return (values data (filter-name name) params)))
        (let ((result
                (decode-filter
                 name data
                 :predictor (if params (ref-number doc params :|Predictor| 1)
                                1)
                 :columns (if params (ref-number doc params :|Columns| 1) 1)
                 :colors (if params (ref-number doc params :|Colors| 1) 1)
                 :bits (if params
                           (ref-number doc params :|BitsPerComponent| 8)
                           8)
                 :early-change (if params
                                   (ref-number doc params :|EarlyChange| 1)
                                   1))))
          (unless result (fail "cannot undo the filter ~A" name))
          (setf data result))))))

;;; Encryption

(defun crypt-method (doc encrypt filter-name)
  "Return the method of the crypt filter FILTER-NAME of the ENCRYPT
dictionary: :NONE, :RC4, :AES or :AES256."
  (if (or (null filter-name) (eq filter-name :|Identity|))
      :none
      (let* ((cf (ref doc encrypt :|CF|))
             (filter (and (pdf-dict-p cf) (ref doc cf filter-name)))
             (cfm (and (pdf-dict-p filter) (ref doc filter :|CFM|))))
        (cond ((eq cfm :|V2|) :rc4)
              ((eq cfm :|AESV2|) :aes)
              ((eq cfm :|AESV3|) :aes256)
              (t :none)))))

(defun setup-encryption (doc)
  "Make the key of DOC when its trailer has an Encrypt entry, for the empty
password. When that cannot be done, keep the reason in the CRYPT slot as a
string, and reading the data of streams then signals PDF-ERROR."
  (let ((entry (dict-get (doc-trailer doc) :|Encrypt|)))
    (setf (doc-crypt doc) nil)
    (when entry
      (setf (doc-encrypt-number doc)
            (and (pdf-ref-p entry) (pdf-ref-number entry)))
      (clrhash (doc-cache doc))
      (setf (doc-crypt doc)
            (handler-case
                (let* ((encrypt (resolve doc entry))
                       (version (ref-number doc encrypt :|V| 0))
                       (revision (ref-number doc encrypt :|R| 2))
                       (ids (ref doc (doc-trailer doc) :|ID|))
                       (id (if (and (simple-vector-p ids) (plusp (length ids)))
                               (resolve doc (aref ids 0))
                               (make-octets 0)))
                       (modern (>= version 4)))
                  (unless (and (pdf-dict-p encrypt)
                               (eq (ref doc encrypt :|Filter|) :|Standard|))
                    (fail "the encryption is not the standard one"))
                  (make-handler
                   :version version :revision revision
                   :o (ref doc encrypt :|O|) :u (ref doc encrypt :|U|)
                   :oe (ref doc encrypt :|OE|) :ue (ref doc encrypt :|UE|)
                   :p (round (ref-number doc encrypt :|P| 0))
                   :id id
                   :bits (if (>= version 4)
                             128
                             (round (ref-number doc encrypt :|Length| 40)))
                   :encrypt-metadata
                   (not (pdf-false-p (ref doc encrypt :|EncryptMetadata|)))
                   :string-method
                   (and modern (crypt-method doc encrypt
                                             (ref doc encrypt :|StrF|)))
                   :stream-method
                   (and modern (crypt-method doc encrypt
                                             (ref doc encrypt :|StmF|)))))
              (crypt-error (c)
                (format nil "~A" c))
              (pdf-error (c)
                (format nil "~A" c))))
      (clrhash (doc-cache doc)))))

;;; Opening

(defun open-pdf (source)
  "Open the PDF in SOURCE, the bytes of it, or the name of a file. Signal
a PDF-ERROR if it is not one."
  (let* ((data (if (typep source 'octets) source (read-file-octets source)))
         (doc (%make-document :data data))
         (header (search-octets "%PDF-" data :end (min (length data) 1024))))
    (unless header (fail "not a PDF file"))
    (setf (doc-header doc) header)
    (let ((end (min (length data) (+ header 12))))
      (setf (doc-version doc)
            (string-trim '(#\Space #\Return #\Newline)
                         (map 'string #'code-char
                              (subseq data (+ header 5) (min end
                                                             (+ header 8)))))))
    (let ((start (find-startxref doc)))
      (handler-case
          (progn
            (unless start (fail "no startxref"))
            (setf (doc-trailer doc) (read-xref-at doc start))
            (setup-encryption doc)
            (unless (and (pdf-dict-p (doc-trailer doc))
                         (dict-get (doc-trailer doc) :|Root|)
                         (pdf-dict-p (resolve doc (dict-get
                                                   (doc-trailer doc)
                                                   :|Root|)))
                         (let ((pages (ref doc (resolve doc (dict-get
                                                             (doc-trailer doc)
                                                             :|Root|))
                                           :|Pages|)))
                           (pdf-dict-p pages)))
              (fail "the table does not lead to the pages")))
        (error ()
          (clrhash (doc-xref doc))
          (clrhash (doc-cache doc))
          (setf (doc-repaired doc) t
                (doc-trailer doc) (scan-objects doc))
          (when (pdf-dict-p (doc-trailer doc)) (setup-encryption doc))
          (unless (pdf-dict-p (doc-trailer doc))
            (fail "no catalog found")))))
    (when (stringp (doc-crypt doc)) (fail "~A" (doc-crypt doc)))
    doc))
