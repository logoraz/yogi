(defsystem "yogi-tests"
  :description "Unit Tests."
  :class :package-inferred-system
  :pathname "tests"
  :depends-on #.(let ((directory (merge-pathnames
                                  "tests/"
                                  (make-pathname
                                   :name nil :type nil :version nil
                                   :defaults (or *load-truename*
                                                 *compile-file-truename*)))))
                  (append
                   '("fiveam" "yogi")
                   ;; Self-registering independent modules
                   (sort (mapcar (lambda (file)
                                   (concatenate
                                    'string "yogi-tests/"
                                    (namestring
                                     (make-pathname
                                      :type nil
                                      :defaults (uiop:enough-pathname
                                                 file directory)))))
                                 (directory
                                  (merge-pathnames "**/*.lisp" directory)))
                         #'string<)))
  :perform (test-op (o c)
             (symbol-call :fiveam :run!
                          (find-symbol "SUITE" :yogi-tests/suite))))
