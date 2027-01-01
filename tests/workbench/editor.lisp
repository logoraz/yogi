(defpackage :yogi-tests/workbench/editor
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:import-from :yogi/core/buffer
                #:buffer-insert
                #:buffer-string
                #:make-text-buffer)
  (:import-from :yogi/core/keymap
                #:command-context
                #:lookup-key)
  (:import-from :yogi/core/mode
                #:buffer-setting)
  (:import-from :yogi/workbench/pane
                #:*saving-functions*)
  (:import-from :yogi/workbench/startup
                #:minibuffer-commands)
  (:import-from :yogi/workbench/editor)
  (:documentation "Tests for YOGI/WORKBENCH/EDITOR."))

(in-package :yogi-tests/workbench/editor)

(in-suite workbench-suite)


;;; Code:

(defparameter *keys*
  '(("C-f" :editor-forward-char) ("C-b" :editor-backward-char)
    ("C-n" :editor-next-line) ("C-p" :editor-previous-line)
    ("C-a" :editor-line-start) ("C-e" :editor-line-end)
    ("M-f" :editor-forward-word) ("M-b" :editor-backward-word)
    ("C-v" :editor-page-down) ("M-v" :editor-page-up)
    ("M-<" :editor-buffer-start) ("M->" :editor-buffer-end)
    ("C-d" :editor-delete-char) ("C-k" :editor-kill-line)
    ("C-w" :editor-kill-region) ("M-w" :editor-copy-region)
    ("C-y" :editor-yank) ("C-/" :editor-undo)
    ("C-SPC" :editor-set-mark) ("C-g" :editor-quit))
  "The Emacs keys of the editor, and the commands they are bound to.")

(test emacs-keys-are-bound
  "Each of the Emacs keys runs its command, which is for a view."
  (loop :for (keys command) :in *keys*
        :do (is (eq command (lookup-key :editor (list keys))))
            (is (eq :view (command-context command)))))

(test word-wrap-and-line-numbers-are-for-the-palette
  "The commands that turn the settings of a text around are for a view,
and are not bound to a key, so that the palette lists them."
  (loop :for command :in '(:toggle-word-wrap :toggle-line-numbers)
        :do (is (eq :view (command-context command)))
            (is (member command (minibuffer-commands)))))

(test editor-commands-are-not-for-the-palette
  "The palette does not list commands that only work in the text."
  (is (notany (lambda (name)
                (search "EDITOR-" (symbol-name name)))
              (minibuffer-commands))))

(test hard-wrapping-has-its-keys-and-its-toggle
  "M-q fills in the text, the space is the key of the :AUTO-FILL keymap,
which the palette does not list, and the toggle is for the palette."
  (is (eq :fill-paragraph (lookup-key :editor (list "M-q"))))
  (is (eq :auto-fill-space (lookup-key :auto-fill (list "SPC"))))
  (is (member :toggle-auto-fill (minibuffer-commands)))
  (is (not (member :auto-fill-space (minibuffer-commands))))
  (is (eq :view (command-context :toggle-auto-fill))))

(test the-point-follows-the-words-through-a-fill
  "The place after a number of words that are not blank is found again in
the filled text, and a large text is looked at in a part about the point."
  (let ((count (yogi/workbench/editor::word-count-before
                (format nil "aa  b~%cc d") 8)))
    (is (= 5 count))
    (is (= 7 (yogi/workbench/editor::place-after-words
              (format nil "aa b~%cc d") count))))
  (is (= 0 (yogi/workbench/editor::place-after-words "abc" 0))))

(test recentering-is-on-a-key-that-is-not-the-palette-key
  "C-M-l recenters the text, as C-l does in Emacs, and C-l stays the
key of the palette."
  (is (eq :recenter-top-bottom (lookup-key :editor (list "C-M-l"))))
  (is (eq :view (command-context :recenter-top-bottom)))
  (is (eq :edit-minibuffer (lookup-key :pane (list "C-l")))))

(test trailing-whitespace-has-a-command-for-the-palette
  "The command is for a view, has no key, and the palette lists it."
  (is (eq :view (command-context :delete-trailing-whitespace)))
  (is (member :delete-trailing-whitespace (minibuffer-commands))))

(test a-text-is-cleaned-when-it-is-saved-if-the-setting-says-so
  "What a save does first cleans the text only when the setting is true."
  (let ((buffer (make-text-buffer "/tmp/locutus.txt"))
        (text (format nil "a  ~%b~%")))
    (buffer-insert buffer 0 text)
    (dolist (function *saving-functions*)
      (funcall function nil buffer))
    (is (string= text (buffer-string buffer)))
    (setf (buffer-setting buffer :delete-trailing-whitespace-on-save) t)
    (dolist (function *saving-functions*)
      (funcall function nil buffer))
    (is (string= (format nil "a~%b~%") (buffer-string buffer)))))
