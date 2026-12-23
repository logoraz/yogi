(defpackage :yogi/tests/library/pdf-object
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/pdf-object
                #:dict-count
                #:dict-get
                #:make-lexer
                #:octets-string
                #:parse-object
                #:pdf-dict-p
                #:pdf-eof-p
                #:pdf-false-p
                #:pdf-null-p
                #:pdf-operator-p
                #:pdf-ref-generation
                #:pdf-ref-number
                #:pdf-ref-p
                #:pdf-string-text
                #:pdf-true-p
                #:string-octets)
  (:documentation "Tests for YOGI/LIBRARY/PDF-OBJECT."))

(in-package :yogi/tests/library/pdf-object)

;;; Code:

(in-suite library-suite)

(defun read-one (text)
  "Return the first object that TEXT writes."
  (parse-object (make-lexer (string-octets text))))

(defun read-all (text)
  "Return a list of the objects that TEXT writes."
  (let ((lexer (make-lexer (string-octets text))))
    (loop :for object := (parse-object lexer)
          :until (pdf-eof-p object)
          :collect object)))

(test numbers-are-integers-and-doubles
  "Integers stay integers, reals are doubles, and signs and points are
read as the readers of PDF do."
  (is (eql 42 (read-one "42")))
  (is (eql -7 (read-one "-7")))
  (is (eql 5 (read-one "+5")))
  (is (eql 3.5d0 (read-one "3.5")))
  (is (eql -0.25d0 (read-one "-.25")))
  (is (eql 4.0d0 (read-one "4.")))
  (is (eql -5 (read-one "--5"))))

(test the-three-words-are-not-names
  "true, false and null are symbols that no name is."
  (destructuring-bind (a b c d) (read-all "true false null /true")
    (is (pdf-true-p a))
    (is (pdf-false-p b))
    (is (pdf-null-p c))
    (is (eq :|true| d))
    (is (not (eq d a)))))

(test names-keep-their-case-and-escapes
  "A name is a keyword with the case written, and #20 is a space."
  (is (eq :|Type| (read-one "/Type")))
  (is (eq :|A B| (read-one "/A#20B")))
  (is (eq :|| (read-one "/ ")))
  (is (eq :|Name| (read-one "/Name("))))

(test strings-have-their-escapes
  "Literal strings take escapes, octal codes, nesting and line breaks;
hex strings pad an odd digit."
  (is (equal "a(b)c" (octets-string (read-one "(a(b)c)"))))
  (is (equal (format nil "a~Cb~Cc" #\Newline #\Tab)
             (octets-string (read-one "(a\\nb\\tc)"))))
  (is (equal "A!" (octets-string (read-one "(\\101\\41)"))))
  (is (equal "ab" (octets-string (read-one (format nil "(a\\~%b)")))))
  (is (equal "Hi" (octets-string (read-one "<4869>"))))
  (is (equal (string (code-char #xa0)) (octets-string (read-one "<A>")))))

(test utf-16-strings-are-text
  "A string that starts with the byte order mark is read as UTF-16."
  (is (equal "Hi" (pdf-string-text (read-one "<FEFF00480069>")))))

(test arrays-and-dictionaries-nest
  "Arrays are simple vectors and dictionaries have names for keys."
  (let ((array (read-one "[1 /A (s) [2 3] << /K 4 >>]")))
    (is (simple-vector-p array))
    (is (= 5 (length array)))
    (is (equalp #(2 3) (aref array 3)))
    (is (= 4 (dict-get (aref array 4) :|K|))))
  (let ((dict (read-one "<< /A 1 /B [1 2] /C << /D 5 >> >>")))
    (is (pdf-dict-p dict))
    (is (= 3 (dict-count dict)))
    (is (= 5 (dict-get (dict-get dict :|C|) :|D|)))))

(test a-reference-needs-both-numbers-and-r
  "12 0 R is a reference, and 12 0 is two numbers."
  (let ((ref (read-one "12 3 R")))
    (is (pdf-ref-p ref))
    (is (= 12 (pdf-ref-number ref)))
    (is (= 3 (pdf-ref-generation ref))))
  (is (equal '(12 0) (read-all "12 0")))
  (is (= 3 (length (read-one "[1 0 R 2 0 R 3]")))))

(test other-words-are-operators
  "A word in a content stream is an operator, and comments are skipped."
  (let ((items (read-all (format nil "1 0 0 RG % comment~%BT /F1 12 Tf"))))
    (is (equal '("RG" "BT" "Tf")
               (mapcar #'symbol-name
                       (remove-if-not #'pdf-operator-p items))))
    (is (= 5 (length (remove-if #'pdf-operator-p items))))))

(test unbalanced-data-does-not-signal
  "A dictionary or an array that is not closed ends at the end of the data."
  (is (simple-vector-p (read-one "[1 2 3")))
  (is (pdf-dict-p (read-one "<< /A 1"))))
