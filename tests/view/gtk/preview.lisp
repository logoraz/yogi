(defpackage :yogi/tests/view/gtk/preview
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/view/gtk/preview
                #:json-string)
  (:documentation "Tests for YOGI/VIEW/GTK/PREVIEW, the parts that need no
WebKit."))

(in-package :yogi/tests/view/gtk/preview)


;;; Code:

(in-suite view-suite)

(test text-becomes-a-string-of-javascript
  "Quotes, backslashes, line ends and the < that could close a tag are
escaped, so that a text cannot leave the string."
  (is (string= "\"a\\\"b\\\\c\\nd\\u003c/script>\""
               (json-string (format nil "a\"b\\c~%d</script>"))))
  (is (string= "\"\\u0001\"" (json-string (string (code-char 1))))))
