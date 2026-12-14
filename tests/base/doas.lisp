(defpackage :yogi/tests/base/doas
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/doas
                #:*program*
                #:disable-doas
                #:doas-active-p
                #:doas-output
                #:enable-doas
                #:run-doas)
  (:import-from :yogi/base/operations
                #:perform)
  (:documentation "Tests for YOGI/BASE/DOAS, with a stand-in for doas
that asks for a password on the terminal as the real one does."))

(in-package :yogi/tests/base/doas)

(in-suite base-suite)


;;; Code:

(defparameter *script*
  "#!/bin/sh
# A doas that wants the password locutus, asked for on the terminal.
[ \"$1\" = \"--\" ] && shift
printf 'doas (locutus@host) password: ' > /dev/tty
stty -echo < /dev/tty
read -r word < /dev/tty
stty echo < /dev/tty
printf '\\n' > /dev/tty
if [ \"$word\" != \"locutus\" ]; then
  echo 'doas: Authentication failed' >&2
  exit 1
fi
exec \"$@\"
"
  "The text of the stand-in for doas.")

(defmacro with-stand-in ((directory) &body body)
  "Run BODY with doas stood in for by a script in DIRECTORY, a temporary
directory, and doas off before and after."
  `(with-temp-tree (,directory '(("bin") ("work" ("a.txt" . "alpha"))))
     (let ((script (tree-path ,directory "bin/doas")))
       (with-open-file (out script :direction :output)
         (write-string *script* out))
       (sb-posix:chmod script #o755)
       (let ((*program* script))
         (disable-doas)
         (unwind-protect (progn ,@body)
           (disable-doas))))))

(test doas-is-off-to-begin-with
  "Nothing is done as root until a password was taken."
  (disable-doas)
  (is (not (doas-active-p)))
  (is (null (doas-output (list "true")))))

(test doas-takes-the-right-password
  "The right password turns doas on and a command runs through it."
  (with-stand-in (directory)
    (is (null (enable-doas "locutus")))
    (is (doas-active-p))
    (multiple-value-bind (status text)
        (doas-output (list "sh" "-c" "echo out; echo err >&2; exit 3"))
      (is (eql 3 status))
      (is (string= (format nil "out~%err") text)))
    (is (null (run-doas (list "true"))))))

(test doas-refuses-the-wrong-password
  "A wrong password says why, and leaves doas off."
  (with-stand-in (directory)
    (is (string= "doas: Authentication failed" (enable-doas "borg")))
    (is (not (doas-active-p)))))

(test doas-turns-off
  "Turning doas off forgets the password."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (disable-doas)
    (is (not (doas-active-p)))
    (is (null (doas-output (list "true"))))))

(test doas-reports-a-failure
  "A command that fails is reported with what it wrote."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (is (search "No such file"
                (run-doas (list "ls" "--" "/no/such/place"))))))

(test doas-runs-file-operations
  "A copy is done through doas when it is on."
  (with-stand-in (directory)
    (enable-doas "locutus")
    (multiple-value-bind (done failed)
        (perform :copy (list (tree-path directory "work/a.txt"))
                 (tree-path directory "bin"))
      (is (= 1 (length done)))
      (is (null failed))
      (is (probe-file (tree-path directory "bin/a.txt"))))))
