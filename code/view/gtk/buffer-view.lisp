(defpackage :yogi/view/gtk/buffer-view
  (:use :cl)
  (:import-from :gtk
                #:+orientation-vertical+
                #:box-append
                #:connect
                #:label-text
                #:label-xalign
                #:list-box-append
                #:list-box-get-row-at-index
                #:list-box-selected-row
                #:list-box-remove-all
                #:list-box-row-index
                #:make-box
                #:make-label
                #:make-list-box
                #:make-scrolled-window
                #:scrolled-window-child
                #:stack-add-named
                #:stack-remove
                #:stack-visible-child-name
                #:widget-add-css-class
                #:widget-grab-focus
                #:widget-hexpand-p
                #:widget-margin-bottom
                #:widget-margin-end
                #:widget-margin-start
                #:widget-margin-top
                #:widget-parent
                #:widget-vexpand-p)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:add-change-hook
                #:begin-change-group
                #:buffer-delete
                #:buffer-insert
                #:buffer-kind
                #:buffer-modified-p
                #:buffer-size
                #:buffer-store
                #:buffer-string
                #:cancel-buffer-job
                #:close-editor
                #:editor-on-close
                #:editor-buffer
                #:editor-point
                #:end-change-group
                #:open-editor
                #:remove-change-hook
                #:make-search-buffer
                #:buffer-label
                #:buffer-name
                #:find-text-buffer
                #:log-message
                #:neighbor-buffer
                #:notify-buffers
                #:make-text-buffer
                #:register-buffer
                #:text-buffer-modified-p
                #:text-buffer-path
                #:scratch-buffer
                #:the-scratch-buffer
                #:the-welcome-buffer
                #:the-messages-buffer
                #:save-buffer-text
                #:unregister-buffer
                #:watch-buffers)
  (:import-from :yogi/core/text
                #:store-longest-line)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/mode
                #:buffer-setting)
  (:import-from :yogi/core/files
                #:cache-directory)
  (:import-from :yogi/core/dired
                #:directory-location
                #:open-entry)
  (:import-from :yogi/core/rail
                #:listed-buffers)
  (:import-from :yogi/view/gtk/style
                #:window-translucent-p)
  (:import-from :yogi/view/editor
                #:all-editor-states
                #:editor-state
                #:forget-editor-state
                #:register-editor-state)
  (:import-from :yogi/view/pane
                #:*file-opened-functions*
                #:*saved-functions*
                #:act
                #:focus-entries
                #:pane-buffer
                #:pane-directory
                #:pane-editors
                #:pane-frame
                #:pane-mode
                #:refresh-echo
                #:show-browser
                #:show-home)
  (:import-from :yogi/view/buffer
                #:forget-editor
                #:show-buffer)
  (:import-from :yogi/view/gtk/browser-view
                #:browser-view
                #:browser-view-entry-stack
                #:browser-view-status-label)
  (:import-from :yogi/view/gtk/location
                #:fit-bar)
  (:import-from :yogi/view/frame
                #:frame-active
                #:set-zone
                #:frame-views
                #:say
                #:select-view)
  (:import-from :yogi/view/pane
                #:entry-at-point)
  (:import-from :yogi/view/gtk/search-view
                #:make-search-page)
  (:import-from :yogi/view/gtk/welcome-view
                #:make-welcome-page)
  (:import-from :yogi/view/minibuffer
                #:ask-path
                #:ask-yes-or-no)
  (:export #:*source-buffer-functions*
           #:*editor-functions*
           #:update-editor-wrap
           #:apply-editor-settings
           #:emit
           #:refresh-editor-settings
           #:iter-at
           #:make-source-buffer
           #:sbuf-of
           #:watch-status)
  (:documentation "Buffers in panes. A pane shows its directory, or the
text of a file, which is edited in a GtkSourceView with the language of
the file, or the messages, which is the log of what yogi said.

A buffer may be shown in more than one pane. The text is the buffer's,
and each pane has an editor of its own on it, with a cursor and a mark
that are markers of the buffer, and a GtkSource buffer that copies the
text: a change made in one is put in the others, by the buffer. Typing
goes to the buffer first, from the signals of the GtkSource buffer, so
the buffer is the only place the text is kept.

C-x C-f opens a file, C-x C-s or C-x s saves it and C-x k closes the
buffer, which asks first when there is unsaved text. C-x d goes back to
the directory and C-h e shows the messages. e, in a directory, opens the
file at the point."))

(in-package :yogi/view/gtk/buffer-view)


;;; Code:

(defvar *source* nil
  "The GtkSource namespace, once it has been loaded.")

(defun source ()
  "Return the GtkSource namespace, loading it the first time."
  (or *source*
      (let ((namespace (gir:require-namespace "GtkSource" "5")))
        (gir:invoke (namespace "init"))
        (setf *source* namespace))))

(defparameter *schemes*
  `(("yogi-dark" . ,(format nil "~
<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<style-scheme id=\"yogi-dark\" name=\"Yogi Dark\" version=\"1.0\"
              parent-scheme=\"Adwaita-dark\">
  <style name=\"selection\" background=\"#5e81ac66\"/>
  <style name=\"selection-unfocused\" background=\"#5e81ac40\"/>
  <style name=\"bracket-match\" foreground=\"#d08770\" bold=\"true\"/>
  <style name=\"bracket-mismatch\" foreground=\"#bf616a\" bold=\"true\"
         underline=\"error\"/>
  <style name=\"current-line-number\" background=\"#00000000\"
         foreground=\"#88c0d0\"/>
  <style name=\"line-numbers\" background=\"#00000000\"
         foreground=\"#5E5C64\"/>
</style-scheme>
"))
    ("yogi-glass" . ,(format nil "~
<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<style-scheme id=\"yogi-glass\" name=\"Yogi Glass\" version=\"1.0\"
              parent-scheme=\"Adwaita-dark\">
  <style name=\"selection\" background=\"#5e81ac66\"/>
  <style name=\"selection-unfocused\" background=\"#5e81ac40\"/>
  <style name=\"bracket-match\" foreground=\"#d08770\" bold=\"true\"/>
  <style name=\"bracket-mismatch\" foreground=\"#bf616a\" bold=\"true\"
         underline=\"error\"/>
  <style name=\"current-line\" background=\"#00000033\"/>
  <style name=\"current-line-number\" background=\"#00000040\"
         foreground=\"#88c0d0\"/>
  <style name=\"line-numbers\" background=\"#00000040\"
         foreground=\"#5E5C64\"/>
</style-scheme>
")))
  "The color schemes of the text, by their id: Adwaita dark with the
selection in Nord blue and the bracket next to the point, and the one it
pairs with, in orange. The line numbers are gray, the one of the line of
the point Nord cyan, and the gutter has the color of the text. The glass
one has the line of the point as a clear shade of black over the window,
not a solid color, so that it is as see-through as the window is, and
the gutter the same shade as the text, which the window paints twice.")

(defvar *scheme-installed* nil
  "True once the schemes of yogi were written and made known.")

(defun install-scheme (manager)
  "Write the schemes of yogi under the cache, if that was not done, and
tell the scheme MANAGER where to look for them. Return true when they are
there."
  (unless *scheme-installed*
    (let ((directory (concatenate 'string (cache-directory) "/styles")))
      (ensure-directories-exist
       (sb-ext:parse-native-namestring (concatenate 'string directory "/")))
      (loop :for (id . text) :in *schemes*
            :do (with-open-file
                    (out (sb-ext:parse-native-namestring
                          (format nil "~A/~A.xml" directory id))
                         :direction :output :if-exists :supersede
                         :external-format :utf-8)
                  (write-string text out)))
      (gir:invoke (manager 'append-search-path) directory)
      (setf *scheme-installed* t)))
  *scheme-installed*)

(defun style-scheme ()
  "Return the color scheme of the text, a dark one, or NIL when the
installation has none. It is the scheme of yogi, with the gutter that
shows the window through it when the window is see-through. It is chosen
as a text is opened, so a change of the opacity shows in the texts opened
after it."
  (let ((manager (gir:invoke ((source) "StyleSchemeManager" 'get-default))))
    (or (and (ignore-errors (install-scheme manager))
             (gir:invoke (manager 'get-scheme)
                         (if (window-translucent-p)
                             "yogi-glass"
                             "yogi-dark")))
        (gir:invoke (manager 'get-scheme) "Adwaita-dark"))))

;;; Copying the text

(defun sbuf-of (widget)
  "Return the GtkSource buffer that WIDGET shows."
  (gir:property widget "buffer"))

(defun iter-at (sbuf offset)
  "Return the iterator of SBUF at the character OFFSET."
  (nth-value 1 (gir:invoke (sbuf 'get-iter-at-offset) offset)))

(defvar *source-buffer-functions* '()
  "Functions called with a text buffer and the GtkSource buffer of an editor
of it when the latter is made, to give it a mode, as the Lisp mode colors
Lisp.")

(defvar *editor-functions* '()
  "Functions called with a text buffer, the GtkSource buffer of an editor
of it, the GtkSource view and the scrolled window that holds it when an
editor is made, as the Lisp mode does to color only what is on show.")

(defvar *mirroring* nil
  "True while a change of the buffer is being put in a GtkSource buffer,
which then says nothing of it, as the buffer knows already.")

(defvar *text-iter* nil
  "The class of GtkTextIter, once it has been looked up.")

(defun iter-offset (pointer)
  "Return the offset of the GtkTextIter that POINTER points to, as a
signal gives it."
  (let ((class (or *text-iter*
                   (setf *text-iter*
                         (gir:nget (gir:require-namespace "Gtk" "4.0")
                                   "TextIter")))))
    (gir:invoke ((gir::build-struct-ptr class pointer) 'get-offset))))

(defun inserted-text (text length)
  "Return what a signal of an insert gives for TEXT, of which only LENGTH
bytes are put in, or all of it when LENGTH is -1."
  (if (< length 0)
      text
      (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
        (if (< length (length octets))
            (sb-ext:octets-to-string octets :end length
                                            :external-format :utf-8)
            text))))

(defun put-change (sbuf start deleted inserted)
  "Put a change of the text in SBUF: INSERTED in place of the DELETED
text that began at START."
  (let ((*mirroring* t))
    (when (plusp (length deleted))
      (gir:invoke (sbuf 'delete) (iter-at sbuf start)
                  (iter-at sbuf (+ start (length deleted)))))
    (when (plusp (length inserted))
      (gir:invoke (sbuf 'insert) (iter-at sbuf start) inserted -1))))

(defun make-source-buffer (buffer editor)
  "Return a GtkSource buffer that copies the text of BUFFER for EDITOR,
with the language of its file, and keeps it so: a change of the text is
put in it, and what is typed in it is put in the text first. The text
keeps what is to be undone, so the GtkSource buffer does not."
  (let* ((source (source))
         (sbuf (gir:invoke (source "Buffer" 'new) nil))
         (text-p (eq (buffer-kind buffer) :text))
         (manager (gir:invoke (source "LanguageManager" 'get-default)))
         (language (and text-p
                        (text-buffer-path buffer)
                        (gir:invoke (manager 'guess-language)
                                    (text-buffer-path buffer) nil)))
         (scheme (style-scheme)))
    (setf (gir:property sbuf "enable-undo") nil)
    (let ((*mirroring* t))
      (setf (gir:property sbuf "text") (buffer-string buffer)))
    (when (and text-p (null language) (null (text-buffer-path buffer)))
      (setf language (gir:invoke (manager 'get-language) "commonlisp")))
    (when language
      (gir:invoke (sbuf 'set-language) language))
    (when scheme
      (gir:invoke (sbuf 'set-style-scheme) scheme))
    (connect sbuf "insert-text"
                 (lambda (sbuf location text length)
                   (declare (ignore sbuf))
                   (unless *mirroring*
                     (buffer-insert buffer (iter-offset location)
                                    (inserted-text text length)
                                    :origin editor))))
    (connect sbuf "delete-range"
                 (lambda (sbuf start end)
                   (declare (ignore sbuf))
                   (unless *mirroring*
                     (buffer-delete buffer (iter-offset start)
                                    (iter-offset end) :origin editor))))
    (connect sbuf "begin-user-action"
                 (lambda (sbuf)
                   (declare (ignore sbuf))
                   (unless *mirroring* (begin-change-group buffer))))
    (connect sbuf "end-user-action"
                 (lambda (sbuf)
                   (declare (ignore sbuf))
                   (unless *mirroring* (end-change-group buffer))))
    (connect sbuf "notify::cursor-position"
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (unless *mirroring*
                     (setf (editor-point editor)
                           (gir:property sbuf "cursor-position")))))
    (let ((hook (add-change-hook
                 buffer
                 (lambda (buffer start deleted inserted origin)
                   (declare (ignore buffer))
                   (unless (eq origin editor)
                     (put-change sbuf start deleted inserted))))))
      (editor-on-close editor
                       (lambda () (remove-change-hook buffer hook))))
    (setf (editor-point editor) (gir:property sbuf "cursor-position"))
    (dolist (function *source-buffer-functions*)
      (funcall function buffer sbuf))
    sbuf))

(defun page-name (buffer)
  "Return the name of the page of BUFFER in the stack of a pane."
  (format nil "buffer:~A" (buffer-name buffer)))

(defun emit (editor signal &rest integers)
  "Emit SIGNAL, a string, on EDITOR, which the keys of GtkTextView are
signals of, with INTEGERS as its arguments."
  (let ((pointer (gir::this-of editor))
        (name (cffi:foreign-symbol-pointer "g_signal_emit_by_name")))
    (ecase (length integers)
      (0 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal :void))
      (1 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :void))
      (2 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :int (second integers)
                                                :void))
      (3 (cffi:foreign-funcall-pointer name () :pointer pointer
                                                :string signal
                                                :int (first integers)
                                                :int (second integers)
                                                :int (third integers)
                                                :void)))))

(defconstant +wrap-none+ 0 "The wrap mode of GtkTextView that does not wrap.")

(defconstant +wrap-word+ 2 "The wrap mode of GtkTextView that wraps at words.")

(defun wrap-mode-for (buffer)
  "Return the wrap mode that BUFFER asks for, which is no wrapping when
it has a line longer than :MAX-WRAPPED-LINE, as wrapping those is slow."
  (if (and (buffer-setting buffer :word-wrap)
           (<= (store-longest-line (buffer-store buffer))
               (buffer-setting buffer :max-wrapped-line)))
      +wrap-word+
      +wrap-none+))

(defun update-editor-wrap (editor buffer)
  "Wrap or stop wrapping the lines of EDITOR, a GtkSource view of BUFFER,
as BUFFER asks, when that is not what it does now. This is made for
each change, so it takes what the rope knows of its longest line."
  (let ((mode (wrap-mode-for buffer)))
    (unless (eql mode (gir:property editor "wrap-mode"))
      (setf (gir:property editor "wrap-mode") mode))))

(defun apply-editor-settings (editor buffer)
  "Give EDITOR, a GtkSource view of BUFFER, the settings that BUFFER has:
the width of a tab and of an indent, spaces or tabs, whether a line wraps
at the window, whether lines are numbered, and the fill column, which is
shown as a line in the margin when it is asked for. Only a text has line
numbers and the line."
  (let ((text-p (eq (buffer-kind buffer) :text)))
    (setf (gir:property editor "tab-width") (buffer-setting buffer :tab-width)
          (gir:property editor "indent-width")
          (buffer-setting buffer :indent-width)
          (gir:property editor "insert-spaces-instead-of-tabs")
          (not (buffer-setting buffer :indent-with-tabs))
          (gir:property editor "wrap-mode") (wrap-mode-for buffer)
          (gir:property editor "show-line-numbers")
          (and text-p (buffer-setting buffer :line-numbers) t)
          (gir:property editor "right-margin-position")
          (buffer-setting buffer :fill-column)
          (gir:property editor "show-right-margin")
          (and text-p (buffer-setting buffer :show-fill-column) t))))

(defun refresh-editor-settings ()
  "Apply the settings again to every editor there is, after a setting was
changed, as when the config file was read."
  (loop :for (widget . state) :in (all-editor-states)
        :do (apply-editor-settings widget (editor-buffer state))))

(defun make-editor (view buffer)
  "Return a GtkSource view of the text of BUFFER, for the pane VIEW,
which is in a scrolled window in the stack of the pane. A text is edited,
and the messages are only read."
  (let* ((state (open-editor buffer))
         (sbuf (make-source-buffer buffer state))
         (editor (gir:invoke ((source) "View" 'new-with-buffer) sbuf))
         (scroller (make-scrolled-window))
         (text-p (eq (buffer-kind buffer) :text)))
    (register-editor-state editor state)
    (setf (gir:property editor "monospace") t
          (gir:property editor "editable") text-p
          (gir:property editor "highlight-current-line") text-p
          (gir:property editor "auto-indent") t
          (gir:property editor "left-margin") 8
          (gir:property editor "top-margin") 4
          (widget-hexpand-p scroller) t
          (widget-vexpand-p scroller) t
          (scrolled-window-child scroller) editor)
    (apply-editor-settings editor buffer)
    (widget-add-css-class editor "yogi-editor")
    ;; Setting the text leaves the cursor at its end; a file is opened
    ;; at its start, and the scratch buffer is left ready for commands.
    (unless (and text-p (null (text-buffer-path buffer)))
      (emit editor "move-cursor" 8 -1 0))
    (when text-p
      (let* ((modified (buffer-modified-p buffer))
             (hook (add-change-hook
                    buffer
                    (lambda (buffer &rest changes)
                      (declare (ignore changes))
                      (update-editor-wrap editor buffer)
                      (unless (eq modified (buffer-modified-p buffer))
                        (setf modified (buffer-modified-p buffer))
                        (notify-buffers)
                        (refresh-echo view))))))
        (editor-on-close state
                         (lambda () (remove-change-hook buffer hook)))))
    (dolist (function *editor-functions*)
      (funcall function buffer sbuf editor scroller))
    (stack-add-named (browser-view-entry-stack view) scroller
                     (page-name buffer))
    editor))

(defun ensure-editor (view buffer)
  "Return the widget that shows BUFFER in the pane VIEW, making it if
the pane has none yet."
  (or (gethash buffer (pane-editors view))
      (setf (gethash buffer (pane-editors view))
            (case (buffer-kind buffer)
              (:search (make-search-page view buffer (page-name buffer)))
              (:welcome
               (make-welcome-page view buffer (page-name buffer)))
              (t (make-editor view buffer))))))

(defmethod show-buffer ((view browser-view) buffer &key (focus t))
  (let ((stack (browser-view-entry-stack view))
        (changed (and (eq (buffer-kind buffer) :directory)
                      (not (eq buffer (pane-directory view))))))
    (cond ((eq (buffer-kind buffer) :directory)
           (setf (pane-directory view) buffer
                 (pane-buffer view) buffer
                 (stack-visible-child-name stack)
                 (string-downcase
                  (symbol-name (pane-mode view))))
           (when changed
             (show-browser view)))
          (t
           (ensure-editor view buffer)
           (setf (pane-buffer view) buffer
                 (stack-visible-child-name stack) (page-name buffer))))
    (fit-bar view)
    (when focus
      (focus-entries view))
    (refresh-echo view)))

(defmethod forget-editor ((view browser-view) buffer)
  (let ((editor (gethash buffer (pane-editors view))))
    (when editor
      (stack-remove (browser-view-entry-stack view) (widget-parent editor))
      (remhash buffer (pane-editors view))
      (let ((state (editor-state editor)))
        (when state
          (forget-editor-state editor)
          (close-editor state))))))


;;; Files

(defun watch-status (view)
  "Put each thing the status line of VIEW says in the messages, except
the keys of a prefix that are waited on, which end in -."
  (connect (browser-view-status-label view) "notify::label"
           (lambda (label pspec)
             (declare (ignore pspec))
             (let ((text (label-text label)))
               (when (and (plusp (length text))
                          (not (and (> (length text) 2)
                                    (string= " -" text
                                             :start2 (- (length text)
                                                        2)))))
                 (log-message (the-messages-buffer) text))))))

(pushnew 'refresh-editor-settings
         yogi/view/config:*config-loaded-functions*)
(pushnew 'refresh-editor-settings yogi/view/editor:*editors-refresh-functions*)
