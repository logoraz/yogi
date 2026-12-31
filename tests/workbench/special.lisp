(defpackage :yogi-tests/workbench/special
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/keymap
                #:lookup-key
                #:parse-keys)
  (:import-from :yogi/workbench/special
                #:special-next
                #:special-open
                #:special-previous)
  (:import-from :yogi/workbench/providers
                #:find-provider
                #:make-pick
                #:minibuffer-buffer-chosen
                #:minibuffer-buffer-for
                #:minibuffer-buffer-picks
                #:minibuffer-buffer-provider
                #:outline
                #:pick-text
                #:provider-for-text
                #:provider-prefixes
                #:provider-query
                #:update-minibuffer-buffer)
  (:documentation "Tests for the special buffers: the keys that every one
of them has, and the providers of the Command Palette."))

(in-package :yogi-tests/workbench/special)

(in-suite workbench-suite)


;;; Code:

(test special-keymaps-inherit-from-special
  "Every basket keymap has the keys of :SPECIAL, and a list has the keys
that are plain characters, which an entry does not."
  (dolist (name '(:basket :places-basket :scribe-basket :buffers-basket
                  :yogit-basket :extensions-basket :search-basket))
    (is (eq :special-open (lookup-key name (parse-keys "Return"))))
    (is (eq :special-next (lookup-key name (parse-keys "C-n"))))
    (is (eq :special-leave (lookup-key name (parse-keys "Escape")))))
  (is (null (lookup-key :special (parse-keys "n"))))
  (is (eq :special-next (lookup-key :special-list (parse-keys "n")))))

(test providers-are-found-by-their-prefix
  "The text of the minibuffer asks for the provider of its first
character, and what follows is the query."
  (is (string= "#%:>@" (sort (copy-seq (provider-prefixes)) #'char<)))
  (is (eq :symbols (provider-name (provider-for-text "@ def"))))
  (is (string= "def" (provider-query "@ def")))
  (is (null (provider-for-text "~/src")))
  (is (null (provider-for-text ""))))

(defun provider-name (provider)
  "Return the name of PROVIDER."
  (yogi/workbench/providers:provider-name provider))

(test lisp-outline-lists-the-definitions
  "A Lisp file is listed by the forms that start a line with (def."
  (let ((text (format nil "(defun alpha (x) x)~%  (defun inner ())~%~
                           (defvar *beta* 1)~%(in-package :x)~%")))
    (is (equal '("defun alpha" "defvar *beta*")
               (mapcar #'first (outline text "x.lisp"))))
    (is (equal '(0) (list (second (first (outline text "x.lisp"))))))))

(test markdown-outline-lists-the-headings
  "A Markdown file is listed by its headings, not by lines in a fence."
  (let ((text (format nil "# One~%text~%```~%# not~%```~%## Two~%")))
    (is (equal '("# One" "## Two")
               (mapcar #'first (outline text "x.md"))))))

(test html-outline-lists-headings-and-ids
  "An HTML file is listed by its headings and the elements with an id."
  (let ((text "<h1>Title</h1><div id=\"main\"><p>x</p></div>"))
    (is (equal '("h1 Title" "<div> #main")
               (mapcar #'first (outline text "x.html"))))))

(test other-files-have-no-outline
  "A file that is no Lisp, Markdown or HTML lists nothing."
  (is (null (outline "(defun a ())" "x.txt"))))

(test eval-provider-lists-one-pick
  "The : provider has one row, that says what it evaluates, and none
for an empty query."
  (let ((provider (find-provider #\:)))
    (is (= 1 (length (yogi/workbench/providers:provider-picks
                      provider "(+ 1 2)" nil))))
    (is (null (yogi/workbench/providers:provider-picks provider "" nil)))))

(test minibuffer-buffer-holds-picks-and-moves
  "The special buffer of the minibuffer holds the picks of the provider
and chooses the first, and next and previous move the chosen one and stop
at the ends."
  (let* ((view (list :view))
         (buffer (update-minibuffer-buffer view ": (+ 1 2)")))
    (is (eq buffer (minibuffer-buffer-for view)))
    (is (eq :eval (provider-name (minibuffer-buffer-provider buffer))))
    (is (= 1 (length (minibuffer-buffer-picks buffer))))
    (is (eql 0 (minibuffer-buffer-chosen buffer)))
    (is (eq t (special-next buffer view)))
    (is (eql 0 (minibuffer-buffer-chosen buffer)))
    (is (eq t (special-previous buffer view)))))

(test minibuffer-buffer-with-no-prefix-lists-nothing
  "Text that asks for no provider lists nothing, and opening it has
nothing to do."
  (let* ((view (list :view))
         (buffer (update-minibuffer-buffer view "~/")))
    (is (null (minibuffer-buffer-picks buffer)))
    (is (null (minibuffer-buffer-chosen buffer)))
    (is (eq :pass (special-open buffer view)))
    (is (string= "x" (pick-text (make-pick "x"))))))

(test frame-keymap-inherits-the-generic-keys
  "The generic keys of a window are bound in :FRAME-BASE, and :FRAME has
them as well, also after a prefix such as C-x."
  (loop :for (keys command) :in '(("C-g" :quit) ("C-x o" :cycle-focus)
                                  ("C-x w" :focus-pane)
                                  ("C-Tab" :next-rail-view)
                                  ("C-h e" :show-messages))
        :do (is (eq command (lookup-key :frame-base (parse-keys keys))))
            (is (eq command (lookup-key :frame (parse-keys keys)))))
  (is (null (lookup-key :frame-base (parse-keys "C-x 3"))))
  (is (eq :split-pane (lookup-key :frame (parse-keys "C-x 3")))))
