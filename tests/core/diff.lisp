(defpackage :yogi-tests/core/diff
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:skip
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-name
                #:buffer-viewed
                #:note-buffer-viewed
                #:recent-buffers
                #:unregister-buffer)
  (:import-from :yogi/core/diff
                #:change-diff
                #:diff-buffer-path
                #:diff-buffer-rows
                #:diff-row-kind
                #:diff-row-left-number
                #:diff-row-left-text
                #:diff-row-right-number
                #:diff-row-right-text
                #:diff-row-target-line
                #:diff-side-tokens
                #:make-diff-row
                #:open-diff-buffer
                #:parse-diff)
  (:import-from :yogi/core/yogit
                #:change-group
                #:git-available-p
                #:initialize-repository
                #:repository-changes
                #:run-git)
  (:documentation "Tests for YOGI/CORE/DIFF."))

(in-package :yogi-tests/core/diff)

;;; Code:

(in-suite core-suite)

(defun nl-join (&rest lines)
  "Return LINES as one string, each ended by a line break."
  (format nil "~{~A~%~}" lines))

(defun kinds (rows)
  "Return the kinds of ROWS."
  (mapcar #'diff-row-kind rows))

(test a-diff-is-laid-out-as-context-changes-and-runs
  "Context lines have both sides, a removed line and an added one are a
change, and the extra lines of a run are only removed or only added."
  (let ((rows (parse-diff
               (nl-join "diff --git a/a b/a" "index 1..2 100644"
                        "--- a/a" "+++ b/a" "@@ -1,5 +1,5 @@"
                        " one" "-two" "+TWO" " three" "-four" "-five"
                        "+FOUR" "+FIVE" "+SIX"))))
    (is (equal '(:context :changed :context :changed :changed :added)
               (kinds rows)))
    (is (equal '("one" "one" 1 1)
               (list (diff-row-left-text (first rows))
                     (diff-row-right-text (first rows))
                     (diff-row-left-number (first rows))
                     (diff-row-right-number (first rows)))))
    (is (equal '(2 "two" 2 "TWO")
               (list (diff-row-left-number (second rows))
                     (diff-row-left-text (second rows))
                     (diff-row-right-number (second rows))
                     (diff-row-right-text (second rows)))))
    (is (null (diff-row-left-number (sixth rows))))
    (is (equal 6 (diff-row-right-number (sixth rows))))))

(test a-diff-without-lines-or-with-binary-has-notes
  "No lines make no rows, a binary file one note, a conflict one note."
  (is (null (parse-diff "")))
  (is (equal '(:note)
             (kinds (parse-diff
                     (nl-join "diff --git a/x b/x"
                              "Binary files a/x and b/x differ")))))
  (is (equal '(:note)
             (kinds (parse-diff (nl-join "diff --cc x" "@@@ -1 -1 +1 @@@"
                                         " x"))))))

(test the-line-to-go-to-is-the-next-one-of-the-new-file
  "A removed line goes to the next line the new file has, and at the end
to the last."
  (let ((rows (list (make-diff-row :kind :context :left-number 1
                                   :left-text "a" :right-number 1
                                   :right-text "a")
                    (make-diff-row :kind :removed :left-number 2
                                   :left-text "b")
                    (make-diff-row :kind :context :left-number 3
                                   :left-text "c" :right-number 2
                                   :right-text "c")
                    (make-diff-row :kind :removed :left-number 4
                                   :left-text "d"))))
    (is (eql 1 (diff-row-target-line rows 0)))
    (is (eql 2 (diff-row-target-line rows 1)))
    (is (eql 2 (diff-row-target-line rows 3)))))

(defmacro with-diff-repository ((work) &body body)
  "Run BODY with WORK the directory of a repository that has one
committed file, a.lisp, of three lines, and can commit."
  `(if (git-available-p)
       (with-temp-tree (root '(("work")))
         (let ((,work (tree-path root "work")))
           (initialize-repository ,work)
           (run-git ,work "config" "user.name" "locutus")
           (run-git ,work "config" "user.email" "locutus@example.com")
           (run-git ,work "config" "commit.gpgsign" "false")
           (with-open-file (out (format nil "~A/a.lisp" ,work)
                                :direction :output)
             (format out "one~%two~%three~%"))
           (run-git ,work "add" "a.lisp")
           (run-git ,work "commit" "-q" "-m" "first")
           ,@body))
       (skip "git is not installed")))

(test the-diff-of-a-change-is-read-from-git
  "An unstaged change is the index against the working tree, a staged one
HEAD against the index, and a file git does not know is all added."
  (with-diff-repository (work)
    (with-open-file (out (format nil "~A/a.lisp" work)
                         :direction :output :if-exists :supersede)
      (format out "one~%TWO~%three~%"))
    (with-open-file (out (format nil "~A/n.lisp" work) :direction :output)
      (format out "x~%y~%"))
    (let ((changes (repository-changes work)))
      (is (equal '(:added :added)
                 (kinds (change-diff
                         work
                         (find :untracked changes
                               :key #'change-group)))))
      (multiple-value-bind (rows left right)
          (change-diff work (find :unstaged changes
                                  :key #'change-group))
        (is (equal '(:context :changed :context) (kinds rows)))
        (is (equal '("Index" "Working Tree") (list left right))))
      (run-git work "add" "a.lisp")
      (multiple-value-bind (rows left right)
          (change-diff work (find :staged (repository-changes work)
                                  :key #'change-group))
        (is (equal '(:context :changed :context) (kinds rows)))
        (is (equal '("HEAD" "Index") (list left right)))))))

(test a-diff-buffer-is-reused-and-read-again
  "Opening the diff of a change twice gives the same buffer, with the
rows as they are the second time."
  (with-diff-repository (work)
    (with-open-file (out (format nil "~A/a.lisp" work)
                         :direction :output :if-exists :supersede)
      (format out "one~%TWO~%three~%"))
    (let ((change (first (repository-changes work))))
      (multiple-value-bind (buffer new-p) (open-diff-buffer work change)
        (unwind-protect
             (progn
               (is (eq t new-p))
               (is (eq :diff (buffer-kind buffer)))
               (is (equal "a.lisp (Working Tree)" (buffer-name buffer)))
               (is (equal (format nil "~A/a.lisp" work)
                          (diff-buffer-path buffer)))
               (with-open-file (out (format nil "~A/a.lisp" work)
                                    :direction :output
                                    :if-exists :supersede)
                 (format out "one~%TWO~%THREE~%"))
               (multiple-value-bind (again new-again)
                   (open-diff-buffer work change)
                 (is (eq buffer again))
                 (is (not new-again))
                 (is (equal '(:context :changed :changed)
                            (kinds (diff-buffer-rows again))))))
          (unregister-buffer buffer))))))

(test buffers-are-listed-by-when-they-were-viewed
  "The buffer viewed last comes first, and those never viewed come after
in the order they are in."
  (let ((a (make-instance 'yogi/core/buffer:scratch-buffer :name "a"))
        (b (make-instance 'yogi/core/buffer:scratch-buffer :name "b"))
        (c (make-instance 'yogi/core/buffer:scratch-buffer :name "c")))
    (is (equal '("a" "b" "c")
               (mapcar #'buffer-name (recent-buffers (list a b c)))))
    (note-buffer-viewed b)
    (note-buffer-viewed c)
    (note-buffer-viewed b)
    (is (equal '("b" "c" "a")
               (mapcar #'buffer-name (recent-buffers (list a b c)))))
    (is (plusp (buffer-viewed b)))
    (is (zerop (buffer-viewed a)))))

(test the-code-of-a-side-is-read-by-the-lexer-of-its-file
  "The tokens of a side are placed after the number of each line, on the
line they are of, and a file that has no lexer has none."
  (let ((rows (list (make-diff-row :kind :context
                                   :left-number 1 :left-text ";; hi"
                                   :right-number 1 :right-text ";; hi")
                    (make-diff-row :kind :added
                                   :right-number 2
                                   :right-text "(define a 1)")))
        (lines (list "  1  ;; hi" "  2  (define a 1)")))
    (let ((tokens (diff-side-tokens "x.scm" rows :right lines 5)))
      (is (equal '(5 10 :comment) (first tokens)))
      (is (every (lambda (token) (>= (first token) 17)) (rest tokens))
          "~S" tokens)
      (is (rest tokens) "~S" tokens))
    (is (null (diff-side-tokens "x.bin" rows :right lines 5)))))
