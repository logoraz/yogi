(defpackage :yogi/tests/library/pdf-file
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
  (:import-from :yogi/library/inflate
                #:make-octets)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:octets-string
                #:pdf-dict-p
                #:pdf-null-p
                #:pdf-stream-p
                #:string-octets)
  (:import-from :yogi/library/pdf-file
                #:get-object
                #:open-pdf
                #:pdf-encrypted-p
                #:pdf-error
                #:pdf-repaired-p
                #:pdf-version
                #:ref
                #:resolve
                #:stream-data)
  (:import-from :yogi/library/pdf-page
                #:document-pages
                #:page-content
                #:page-count
                #:page-crop-box
                #:page-media-box
                #:page-rotate
                #:page-size)
  (:documentation "Tests for YOGI/LIBRARY/PDF-FILE and PDF-PAGE."))

(in-package :yogi/tests/library/pdf-file)

;;; Code:

(in-suite library-suite)

(defun build-pdf (objects &key (trailer "") (tail t))
  "Return the bytes of a PDF whose objects are the strings OBJECTS, the
first being object 1, with a table at the end that has their places when
TAIL is true, and a trailer that has /Root 1 0 R and TRAILER."
  (let ((out (make-string-output-stream)) (offsets '()) (position 0))
    (flet ((emit (text)
             (write-string text out)
             (incf position (length text))))
      (emit (format nil "%PDF-1.4~%"))
      (loop :for object :in objects
            :for number :from 1
            :do (push position offsets)
                (emit (format nil "~D 0 obj~%~A~%endobj~%" number object)))
      (setf offsets (nreverse offsets))
      (let ((table position))
        (when tail
          (emit (format nil "xref~%0 ~D~%0000000000 65535 f ~%"
                        (1+ (length objects))))
          (dolist (offset offsets)
            (emit (format nil "~10,'0D 00000 n ~%" offset)))
          (emit (format nil "trailer~%<< /Size ~D /Root 1 0 R ~A >>~%"
                        (1+ (length objects)) trailer))
          (emit (format nil "startxref~%~D~%%%EOF~%" table)))))
    (string-octets (get-output-stream-string out))))

(defparameter *pages*
  '("<< /Type /Catalog /Pages 2 0 R >>"
    "<< /Type /Pages /Kids [3 0 R 4 0 R] /Count 2 /MediaBox [0 0 200 100]
       /Rotate 90 >>"
    "<< /Type /Page /Parent 2 0 R /Contents 5 0 R >>"
    "<< /Type /Page /Parent 2 0 R /MediaBox [10 10 110 210]
       /CropBox [0 0 60 60] /Rotate 0 /Contents [5 0 R 6 0 R] >>"
    "<< /Length 5 >>
stream
0 0 m
endstream"
    "<< /Length 99 >>
stream
1 w
endstream")
  "A catalog, two pages that take the box and the turn from their parent
or have their own, and two content streams, the length of the second
being wrong.")

(test a-file-is-opened-through-its-table
  "The trailer, the catalog and the version are found from the table at
the end."
  (let ((doc (open-pdf (build-pdf *pages*))))
    (is (equal "1.4" (pdf-version doc)))
    (is (not (pdf-repaired-p doc)))
    (is (not (pdf-encrypted-p doc)))
    (is (pdf-dict-p (resolve doc (dict-get (yogi/library/pdf-file:pdf-trailer
                                            doc)
                                           :|Root|))))))

(test pages-take-what-their-parents-have
  "A page has the box and the turn of the node above when it has none, and
its own when it does."
  (let* ((doc (open-pdf (build-pdf *pages*)))
         (pages (document-pages doc)))
    (is (= 2 (page-count doc)))
    (let ((a (aref pages 0)) (b (aref pages 1)))
      (is (equal '(0d0 0d0 200d0 100d0) (page-media-box a)))
      (is (= 90 (page-rotate a)))
      (is (equal '(100d0 200d0) (multiple-value-list (page-size a))))
      (is (equal '(10d0 10d0 110d0 210d0) (page-media-box b)))
      (is (equal '(10d0 10d0 60d0 60d0) (page-crop-box b)))
      (is (= 0 (page-rotate b))))))

(test content-streams-are-joined-and-lengths-are-checked
  "The content of a page is its streams with a line between them, and a
length that does not lead to endstream is not believed."
  (let* ((doc (open-pdf (build-pdf *pages*)))
         (pages (document-pages doc)))
    (is (equal (format nil "0 0 m~%")
               (octets-string (page-content (aref pages 0)))))
    (is (equal (format nil "0 0 m~%1 w~%")
               (octets-string (page-content (aref pages 1)))))))

(test a-file-with-a-bad-table-is-repaired
  "When startxref leads nowhere, the objects are found by looking through
the file."
  (let* ((good (octets-string (build-pdf *pages*)))
         (mark (search "startxref" good :from-end t))
         (bad (string-octets (concatenate 'string (subseq good 0 mark)
                                          (format nil "startxref~%7~%")))))
    (let ((doc (open-pdf bad)))
      (is (pdf-repaired-p doc))
      (is (= 2 (page-count doc))))))

(test a-file-with-no-table-is-repaired
  "A file that was cut before its table is read from its objects."
  (let ((doc (open-pdf (build-pdf *pages* :tail nil))))
    (is (pdf-repaired-p doc))
    (is (= 2 (page-count doc)))))

(test junk-before-the-header-moves-the-places
  "The places in the file count from the header, not from the first byte."
  (let* ((good (build-pdf *pages*))
         (junk (string-octets (format nil "garbage~%")))
         (all (concatenate '(simple-array (unsigned-byte 8) (*)) junk good))
         (doc (open-pdf all)))
    (is (not (pdf-repaired-p doc)))
    (is (= 2 (page-count doc)))))

(test a-file-that-is-not-a-pdf-signals
  "Bytes that do not start a PDF are an error that says so."
  (signals pdf-error (open-pdf (string-octets "hello"))))

(test references-are-followed
  "RESOLVE and REF go from a reference to the object, and a number that
no object has is the null."
  (let* ((doc (open-pdf (build-pdf *pages*)))
         (root (get-object doc 1)))
    (is (pdf-dict-p (ref doc root :|Pages|)))
    (is (pdf-null-p (get-object doc 99)))
    (is (eq :|Catalog| (ref doc root :|Type|)))))

(test filters-are-undone-in-order
  "A stream with ASCIIHex and then Flate gives the bytes that were
compressed."
  (let* ((hex (concatenate 'string
                           "78dacbc94f2e2d292d56c8c14e0300c9170c9d>"))
         (stream (format nil "<< /Filter [/ASCIIHexDecode /FlateDecode]
/Length ~D >>~%stream~%~A~%endstream" (length hex) hex))
         (doc (open-pdf (build-pdf (list "<< /Type /Catalog /Pages 3 0 R >>"
                                         stream
                                         "<< /Type /Pages /Kids [] >>")))))
    (let ((object (get-object doc 2)))
      (is (pdf-stream-p object))
      (is (equal "locutus locutus locutus locutus"
                 (octets-string (stream-data doc object)))))))

(test an-encryption-that-cannot-be-undone-stops-the-opening
  "A file whose trailer has an Encrypt that is not the standard handler
cannot be opened, and the error is a PDF-ERROR."
  (signals pdf-error
    (open-pdf (build-pdf *pages* :trailer "/Encrypt << >>"))))
