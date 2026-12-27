(defpackage :yogi-tests/ui/gtk/preview
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/ui/gtk/preview
                #:json-string)
  (:documentation "Tests for YOGI/UI/GTK/PREVIEW, the parts that need no
WebKit."))

(in-package :yogi-tests/ui/gtk/preview)


;;; Code:

(in-suite workbench-suite)

(test text-becomes-a-string-of-javascript
  "Quotes, backslashes, line ends and the < that could close a tag are
escaped, so that a text cannot leave the string."
  (is (string= "\"a\\\"b\\\\c\\nd\\u003c/script>\""
               (json-string (format nil "a\"b\\c~%d</script>"))))
  (is (string= "\"\\u0001\"" (json-string (string (code-char 1))))))
