(defpackage :yogi-tests/core/search-basket
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/basket
                #:basket-act
                #:basket-badge
                #:basket-status-spans
                #:basket-footers
                #:basket-title
                #:basket-field-delay
                #:basket-field-value
                #:basket-fields
                #:basket-items
                #:basket-refresh
                #:basket-shape
                #:basket-status
                #:field-key
                #:item-action
                #:item-branch-p
                #:item-children
                #:item-count
                #:item-detail
                #:item-name
                #:watch-basket)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/search-basket
                #:hit-item
                #:hit-item-hit
                #:hit-matches
                #:match-item
                #:name-item
                #:search-basket
                #:search-basket-busy-p
                #:search-basket-history
                #:search-history-entries
                #:search-basket-file-count
                #:search-basket-matches)
  (:documentation "Tests for YOGI/CORE/SEARCH-BASKET."))

(in-package :yogi-tests/core/search-basket)

(in-suite core-suite)


;;; Code:

(defparameter *tree*
  '(("code" . (("a.lisp" . "one locutus here
nothing
locutus again")
               ("b.lisp" . "no match")
               ("c.md" . "a locutus in markdown")))
    ("locutus.txt" . "locutus"))
  "A directory with some text to look for.")

(defun wait (basket)
  "Wait until the search of BASKET is over, for a few seconds at most."
  (loop :repeat 3000
        :while (search-basket-busy-p basket)
        :do (sleep 0.001)))

(defun searching (root)
  "Return a search basket whose project is ROOT."
  (make-instance 'search-basket :root-function (lambda () root)
                                :directory-function (lambda () "/")))

(defun reset-settings ()
  "Put the three toggles of the search back."
  (setf (setting :search-match-case) nil
        (setting :search-whole-word) nil
        (setting :search-regex) nil))

(test search-basket-shape
  "A search is drawn with its inputs over its rows, and has the inputs
of the Search view."
  (let ((basket (searching "/")))
    (is (eq :fields (basket-shape basket)))
    (is (equal '(:query :case :word :regex :replace-arrow :replace :names
                 :folders :details :include :exclude :scope)
               (mapcar #'field-key (basket-fields basket))))))

(test search-basket-values
  "Lines start empty, toggles off, and what is set is what is read."
  (reset-settings)
  (let ((basket (searching "/")))
    (is (equal "" (basket-field-value basket :query)))
    (is (not (basket-field-value basket :names)))
    (setf (basket-field-value basket :query) "locutus"
          (basket-field-value basket :names) t
          (basket-field-value basket :case) t)
    (is (equal "locutus" (basket-field-value basket :query)))
    (is (basket-field-value basket :names))
    (is (setting :search-match-case))
    (reset-settings)))

(test search-basket-delays
  "Typing waits a moment, and the buttons for the case do not search
while it is names that are looked for."
  (reset-settings)
  (let ((basket (searching "/")))
    (is (eql 300 (basket-field-delay basket :query)))
    (is (eql 300 (basket-field-delay basket :case)))
    (is (null (basket-field-delay basket :replace)))
    (setf (basket-field-value basket :names) t)
    (is (null (basket-field-delay basket :case)))
    (is (eql 300 (basket-field-delay basket :names)))))

(test search-basket-finds-text
  "A search of text has an item for each file with a match, the lines
under it, and a status."
  (reset-settings)
  (with-temp-tree (root *tree*)
    (let ((basket (searching root)))
      (setf (basket-field-value basket :query) "locutus")
      (basket-refresh basket)
      (wait basket)
      (let ((items (basket-items basket)))
        (is (equal '("a.lisp" "c.md" "locutus.txt")
                   (sort (mapcar #'item-name items) #'string<)))
        (is (every (lambda (item) (typep item 'hit-item)) items))
        (let ((a (find "a.lisp" items :key #'item-name :test #'string=)))
          (is (= 2 (item-count a)))
          (is (equal "code" (item-detail a)))
          (is (not (item-branch-p a)))
          (is (equal (list :result (format nil "~A/code/a.lisp" root)
                           (hit-matches (hit-item-hit a)))
                     (item-action a)))
          (is (equal '(1 4 11)
                     (first (third (item-action a)))))))
      (is (= 4 (search-basket-matches basket)))
      (is (= 3 (search-basket-file-count basket)))
      (is (search "Matches: 4/3 files" (basket-status basket)))
      (is (equal '((9 10 :matches) (11 12 :files))
                 (basket-status-spans basket)))
      (multiple-value-bind (count active) (basket-badge basket)
        (is (eql 3 count))
        (is (eq t active))))))

(test search-basket-narrowed
  "The globs and the directory narrow a search."
  (reset-settings)
  (with-temp-tree (root *tree*)
    (let ((basket (searching root)))
      (setf (basket-field-value basket :query) "locutus"
            (basket-field-value basket :include) "*.md")
      (basket-refresh basket)
      (wait basket)
      (is (equal '("c.md") (mapcar #'item-name (basket-items basket))))
      (setf (basket-field-value basket :include) ""
            (basket-field-value basket :exclude) "*.md, *.txt"
            (basket-field-value basket :scope) "code")
      (basket-refresh basket)
      (wait basket)
      (is (equal '("a.lisp") (mapcar #'item-name (basket-items basket)))))))

(test search-basket-finds-names
  "A search of names has an item for each name, which opens it."
  (reset-settings)
  (with-temp-tree (root *tree*)
    (let ((basket (searching root)))
      (setf (basket-field-value basket :query) "locutus"
            (basket-field-value basket :names) t)
      (basket-refresh basket)
      (wait basket)
      (let ((items (basket-items basket)))
        (is (member "locutus.txt" (mapcar #'item-name items)
                    :test #'string=))
        (is (every (lambda (item) (typep item 'name-item)) items))
        (is (eq :name (first (item-action (first items)))))
        (is (every (lambda (item) (stringp (item-detail item))) items))))))

(test search-basket-problems
  "A pattern that is wrong, and a directory that is not there, are said
and nothing is found."
  (reset-settings)
  (let ((basket (searching "/nowhere/at/all")))
    (setf (basket-field-value basket :query) "locutus")
    (basket-refresh basket)
    (is (search "is not a directory" (basket-status basket))))
  (with-temp-tree (root *tree*)
    (let ((basket (searching root)))
      (setf (setting :search-regex) t
            (basket-field-value basket :query) "(")
      (basket-refresh basket)
      (is (plusp (length (basket-status basket))))
      (is (null (basket-items basket)))
      (reset-settings))))

(test search-basket-clear
  "Clearing empties the inputs and what was found."
  (reset-settings)
  (with-temp-tree (root *tree*)
    (let ((basket (searching root))
          (calls 0))
      (setf (basket-field-value basket :query) "locutus")
      (basket-refresh basket)
      (wait basket)
      (watch-basket basket (lambda () (incf calls)))
      (basket-act basket :clear)
      (is (null (basket-items basket)))
      (is (equal "" (basket-field-value basket :query)))
      (is (plusp calls)))))

(test search-basket-scope-buttons
  "The buttons beside the directory to look in set it to that of the pane,
or empty it for the project."
  (let ((basket (make-instance 'search-basket
                               :directory-function (lambda () "/tmp"))))
    (basket-act basket :scope-here)
    (is (equal "/tmp" (basket-field-value basket :scope)))
    (basket-act basket :scope-project)
    (is (equal "" (basket-field-value basket :scope)))))

(test search-basket-replaces
  "A replacement is made in the files that were found, said, and the
search is made again."
  (reset-settings)
  (with-temp-tree (root *tree*)
    (let ((basket (searching root))
          (said '()))
      (setf (yogi/core/search-basket:search-basket-messenger basket)
            (lambda (text) (push text said)))
      (setf (basket-field-value basket :query) "locutus"
            (basket-field-value basket :replace) "picard")
      (basket-refresh basket)
      (wait basket)
      (yogi/core/search-basket:search-replace
       basket (reverse (yogi/core/search-basket:search-files-found
                        basket)))
      (loop :repeat 3000
            :until said
            :do (sleep 0.001))
      (wait basket)
      (is (search "Replaced 4 match" (first said)))
      (is (search "in 3 file" (first said)))
      (is (null (basket-items basket)))
      (is (equal (format nil "one picard here~%nothing~%picard again")
                 (with-open-file (in (tree-path root "code" "a.lisp"))
                   (let ((text (make-string (file-length in))))
                     (subseq text 0 (read-sequence text in)))))))))

(test search-history-section
  "Under the search goes a section called History, whose count is gray
while it has no searches."
  (let* ((basket (searching "/"))
         (footers (basket-footers basket)))
    (is (equal (list (search-basket-history basket)) footers))
    (is (equal "History" (basket-title (first footers))))
    (is (null (basket-items (first footers))))
    (multiple-value-bind (count active) (basket-badge (first footers))
      (is (eql 0 count))
      (is (null active)))
    (push "locutus" (search-history-entries (first footers)))
    (multiple-value-bind (count active) (basket-badge (first footers))
      (is (eql 1 count))
      (is (eq t active)))))
