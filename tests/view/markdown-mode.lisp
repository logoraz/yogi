(defpackage :yogi/tests/view/markdown-mode
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:view-suite)
  (:import-from :yogi/core/keymap
                #:chord-string
                #:command-context
                #:lookup-key)
  (:import-from :yogi/view/markdown-mode)
  (:documentation "Tests for the keys of Markdown, in
YOGI/VIEW/MARKDOWN-MODE."))

(in-package :yogi/tests/view/markdown-mode)

(in-suite view-suite)


;;; Code:

(test table-keys-are-the-keys-of-the-markdown-mode
  "Tab and Shift+Tab move in a table from the keymap of the Markdown mode,
not from the :EDITOR keymap, which every text has."
  (is (eq :table-next-cell (lookup-key :markdown (list "Tab"))))
  (is (eq :table-previous-cell (lookup-key :markdown (list "S-Tab"))))
  (is (null (lookup-key :editor (list "Tab"))))
  (is (eq :view (command-context :table-next-cell))))

(test shift-tab-is-a-key-with-a-name
  "The key that GTK gives for Shift+Tab, with Shift down, is S-Tab."
  (is (equal "S-Tab" (chord-string 65056 '(:shift-mask))))
  (is (equal "Tab" (chord-string 65289 '()))))
