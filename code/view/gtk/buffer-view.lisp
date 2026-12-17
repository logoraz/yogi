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
  (:import-from :yogi/view/gtk/style
                #:window-translucent-p)
  (:import-from :yogi/view/gtk/browser-view
                #:act
                #:browser-view-directory
                #:browser-view-buffer
                #:browser-view-editors
                #:browser-view-frame
                #:browser-view-groups
                #:browser-view-entry-stack
                #:browser-view-mode
                #:browser-view-status-label
                #:focus-entries
                #:refresh-echo
                #:show-browser
                #:show-home)
  (:import-from :yogi/view/gtk/location
                #:fit-bar)
  (:import-from :yogi/view/gtk/frame
                #:*pane-selected-functions*
                #:frame-active
                #:frame-focusers
                #:frame-lists
                #:frame-shelf
                #:set-zone
                #:frame-views
                #:say
                #:select-view)
  (:import-from :yogi/view/gtk/listing
                #:entry-at-point)
  (:import-from :yogi/view/gtk/search-view
                #:make-search-page)
  (:import-from :yogi/view/gtk/welcome-view
                #:make-welcome-page)
  (:import-from :yogi/view/gtk/minibuffer
                #:ask-path
                #:ask-yes-or-no)
  (:export #:sync-rail
           #:*file-opened-functions*
           #:*saved-functions*
           #:*source-buffer-functions*
           #:*editor-functions*
           #:update-editor-wrap
           #:apply-editor-settings
           #:emit
           #:refresh-editor-settings
           #:editor-state
           #:iter-at
           #:make-source-buffer
           #:sbuf-of
           #:show-buffer
           #:show-group
           #:buffer-group
           #:make-buffers-page
           #:open-text-file
           #:save-text-buffer
           #:close-text-buffer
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
  <style name=\"current-line-number\" background=\"#00000033\"
         foreground=\"#9A9996\"/>
  <style name=\"line-numbers\" background=\"#00000000\"
         foreground=\"#5E5C64\"/>
</style-scheme>
")))
  "The color schemes of the text, by their id: Adwaita dark with the
selection in Nord blue and the bracket next to the point, and the one it
pairs with, in orange, and the same with the gutter and the line of the
point as a clear shade of black over the window, not a solid color, so
that they are as see-through as the window is.")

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

(defvar *editor-states* (make-hash-table :test #'eq :weakness :key)
  "The editor of the core that goes with each widget that edits a text.")

(defun editor-state (widget)
  "Return the editor of the core, with the cursor and the mark, that goes
with WIDGET, a GtkSource view, or NIL."
  (gethash widget *editor-states*))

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
  (let ((editors '()))
    (maphash (lambda (widget state) (push (cons widget state) editors))
             *editor-states*)
    (loop :for (widget . state) :in editors
          :do (apply-editor-settings widget (editor-buffer state)))))

(defun make-editor (view buffer)
  "Return a GtkSource view of the text of BUFFER, for the pane VIEW,
which is in a scrolled window in the stack of the pane. A text is edited,
and the messages are only read."
  (let* ((state (open-editor buffer))
         (sbuf (make-source-buffer buffer state))
         (editor (gir:invoke ((source) "View" 'new-with-buffer) sbuf))
         (scroller (make-scrolled-window))
         (text-p (eq (buffer-kind buffer) :text)))
    (setf (gethash editor *editor-states*) state)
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
  (or (gethash buffer (browser-view-editors view))
      (setf (gethash buffer (browser-view-editors view))
            (case (buffer-kind buffer)
              (:search (make-search-page view buffer (page-name buffer)))
              (:welcome
               (make-welcome-page view buffer (page-name buffer)))
              (t (make-editor view buffer))))))

(defun buffer-group (buffer)
  "Return the group of BUFFER, the name of the view of the rail that goes
with it: Favorites for a directory, Search for a search, and Project for
any text, the messages and the welcome page."
  (cond ((eq (buffer-kind buffer) :directory) "favorites")
        ((eq (buffer-kind buffer) :search) "search")
        (t "project")))

(defun sync-rail (frame)
  "Make the sidebar of FRAME show the page of the group of what its active
pane shows, so that the rail follows the pane: the files for a directory,
the project for a text. It does not show or hide the sidebar."
  (let ((sidebar (frame-shelf frame)))
    (when sidebar
      (setf (stack-visible-child-name sidebar)
            (buffer-group (browser-view-buffer (frame-active frame)))))))

(pushnew 'sync-rail *pane-selected-functions*)

(defun show-buffer (view buffer &key (focus t))
  "Make the pane VIEW show BUFFER: its text or messages, or, for a
directory buffer, its listing, which becomes the directory the pane
browses. The focus goes to it, and the rail follows it, unless FOCUS is
false, which is for a look at it. The pane remembers BUFFER as the last
of its group."
  (setf (gethash (buffer-group buffer) (browser-view-groups view)) buffer)
  (let ((stack (browser-view-entry-stack view))
        (changed (and (eq (buffer-kind buffer) :directory)
                      (not (eq buffer (browser-view-directory view))))))
    (cond ((eq (buffer-kind buffer) :directory)
           (setf (browser-view-directory view) buffer
                 (browser-view-buffer view) buffer
                 (stack-visible-child-name stack)
                 (string-downcase
                  (symbol-name (browser-view-mode view))))
           (when changed
             (show-browser view)))
          (t
           (ensure-editor view buffer)
           (setf (browser-view-buffer view) buffer
                 (stack-visible-child-name stack) (page-name buffer))))
    (fit-bar view)
    (when focus
      (focus-entries view))
    (refresh-echo view)
    (let ((frame (browser-view-frame view)))
      (when (and focus frame (eq view (frame-active frame)))
        (sync-rail frame)))))

(defun group-target (view group)
  "Return the buffer that the pane VIEW is to show for GROUP, a view of
the rail: the last it showed of that group, if it is still open, else the
directory of the pane for Favorites and the welcome page for Project; a
group that has none gives NIL."
  (let ((last (gethash group (browser-view-groups view))))
    (cond ((and last (or (eq (buffer-kind last) :directory)
                         (member last *buffers*)
                         (eq (buffer-kind last) :welcome)))
           last)
          ((string= group "favorites") (browser-view-directory view))
          ((string= group "project") (the-welcome-buffer)))))

(defun show-group (frame group)
  "Make every pane of FRAME show what it showed last of GROUP, a view of
the rail, as the files for Favorites, the texts for Project and the
searches for Search. A pane that shows one of the group already is left
as it is, and the groups without panes, Buffers and Extensions, change
nothing. The focus stays in the active pane."
  (when (member group '("favorites" "project" "search")
                :test #'string=)
    (dolist (view (frame-views frame))
      (unless (string= group (buffer-group (browser-view-buffer view)))
        (let ((target (group-target view group)))
          (when target
            (show-buffer view target)))))
    (focus-entries (frame-active frame))))

(defmethod show-home ((view yogi/view/gtk/browser-view:browser-view))
  (show-buffer view (browser-view-directory view)))

(defun forget-editor (view buffer)
  "Take the widget that shows BUFFER out of the pane VIEW."
  (let ((editor (gethash buffer (browser-view-editors view))))
    (when editor
      (stack-remove (browser-view-entry-stack view) (widget-parent editor))
      (remhash buffer (browser-view-editors view))
      (let ((state (editor-state editor)))
        (when state
          (remhash editor *editor-states*)
          (close-editor state))))))


;;; Files

(defvar *file-opened-functions* '()
  "Functions called with the path of a file when it has been opened as
text, in the pane it was opened in, as the project view needs to know.")

(defun open-text-file (view path)
  "Show the file at PATH, as text, in the pane VIEW, opening a buffer
for it if there is none. When it cannot be read as text, say so and
leave the pane as it was. Return true when it was opened."
  (handler-case
      (let ((buffer (or (find-text-buffer path)
                        (let ((new (make-text-buffer path)))
                          (buffer-size new)
                          (register-buffer new)))))
        (show-buffer view buffer)
        (dolist (function *file-opened-functions*)
          (funcall function path))
        t)
    (error (condition)
      (setf (label-text (browser-view-status-label view))
            (princ-to-string condition))
      nil)))

(defun save-text-buffer (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW. The
scratch buffer is not saved: it says so. A buffer with no file yet asks
for where to put it."
  (cond
    ((typep buffer 'scratch-buffer)
     (setf (label-text (browser-view-status-label view))
           "The scratch buffer cannot be saved"))
    ((text-buffer-path buffer)
     (write-buffer-file view buffer))
    (t
     (ask-path view "Write file:"
               (format nil "~A/" (directory-location
                                  (browser-view-directory view)))
               (lambda (path)
                 (setf (text-buffer-path buffer) path)
                 (write-buffer-file view buffer)
                 (notify-buffers))))))

(defvar *saved-functions* '()
  "Functions called with a pane and the text buffer that was written from
it, after a file is written, as the config file is read again.")

(defun write-buffer-file (view buffer)
  "Write the text of BUFFER to its file, and say so in the pane VIEW."
  (handler-case
      (progn
        (save-buffer-text buffer (text-buffer-path buffer))
        (notify-buffers)
        (refresh-echo view)
        (setf (label-text (browser-view-status-label view))
              (format nil "Wrote ~A" (text-buffer-path buffer)))
        (dolist (function *saved-functions*)
          (funcall function view buffer)))
    (error (condition)
      (setf (label-text (browser-view-status-label view))
            (princ-to-string condition)))))

(defun close-text-buffer (frame buffer)
  "Close the text BUFFER: every pane of FRAME that shows it goes back to
its directory, and the text is let go."
  (dolist (view (frame-views frame))
    (when (eq (browser-view-buffer view) buffer)
      (show-home view))
    (forget-editor view buffer))
  (cancel-buffer-job buffer)
  (unregister-buffer buffer))

(defun listed-buffers ()
  "Return the open buffers that the list of buffers shows: all but the
special ones, which no pane shows."
  (remove :special *buffers* :key #'buffer-kind))

(defun make-buffer-row (buffer)
  "Return what a row of the list of buffers holds: the name of BUFFER,
and under it what it holds."
  (let ((box (make-box :orientation +orientation-vertical+ :spacing 0))
        (name (make-label :str (buffer-name buffer)))
        (what (make-label :str (buffer-label buffer))))
    (setf (label-xalign name) 0.0
          (label-xalign what) 0.0
          (widget-margin-start box) 8
          (widget-margin-end box) 8
          (widget-margin-top box) 4
          (widget-margin-bottom box) 4
          (gir:property what "ellipsize") 1)
    (widget-add-css-class what "dim-label")
    (widget-add-css-class what "caption")
    (box-append box name)
    (box-append box what)
    box))

(defun go-to-buffer (frame buffer)
  "Show BUFFER in FRAME: a directory buffer in the pane that browses it,
which becomes the active one, or else in the active pane; any other
buffer in the active pane."
  (let ((view (and (eq (buffer-kind buffer) :directory)
                   (find buffer (frame-views frame)
                         :key #'browser-view-directory))))
    (cond (view
           (select-view frame view)
           (show-home view))
          (t (show-buffer (frame-active frame) buffer)))))

(defun peek-buffer (frame buffer)
  "Show BUFFER in the active pane of FRAME to look at it: the focus stays
where it is, and so does the rail. A directory is the one of its pane,
which is shown only when that pane is the active one."
  (let ((view (frame-active frame)))
    (when (or (not (eq (buffer-kind buffer) :directory))
              (eq buffer (browser-view-directory view)))
      (show-buffer view buffer :focus nil))))

(defun make-buffers-page (frame)
  "Return the page of the Buffers view of the sidebar of FRAME: a list of
the open buffers, which is made again whenever they change. A click on
one shows it."
  (let ((list-box (make-list-box))
        (scroller (make-scrolled-window))
        (shown (vector)))
    (widget-add-css-class list-box "navigation-sidebar")
    (setf (widget-vexpand-p scroller) t
          (scrolled-window-child scroller) list-box)
    (flet ((fill-list ()
             (list-box-remove-all list-box)
             (setf shown (coerce (listed-buffers) 'vector))
             (loop :for buffer :across shown
                   :do (list-box-append list-box
                                        (make-buffer-row buffer)))))
      (fill-list)
      (watch-buffers #'fill-list))
    (setf (gir:property list-box "activate-on-single-click") nil)
    (connect list-box "row-selected"
             (lambda (list-box row)
               (declare (ignore list-box))
               (when row
                 (let ((index (list-box-row-index row)))
                   (when (< -1 index (length shown))
                     (peek-buffer frame (aref shown index)))))))
    (connect list-box "row-activated"
             (lambda (list-box row)
               (declare (ignore list-box))
               (let ((index (list-box-row-index row)))
                 (when (< -1 index (length shown))
                   (go-to-buffer frame (aref shown index))))))
    (push (cons "buffers" list-box) (frame-lists frame))
    (push (cons "buffers"
                (lambda ()
                  (let ((row (or (list-box-selected-row list-box)
                                 (list-box-get-row-at-index list-box 0))))
                    (when row
                      (set-zone frame :shelf)
                      (widget-grab-focus row)
                      t))))
          (frame-focusers frame))
    scroller))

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


;;; Commands

(define-command :edit-entry (view)
  "Edit the file at the point as text, or go into a directory."
  (let ((entry (entry-at-point view)))
    (cond ((null entry) :pass)
          ((entry-directory-p entry)
           (act view (lambda ()
                       (open-entry (browser-view-directory view) entry))))
          (t (open-text-file view (entry-path entry))))))

(define-command :find-file (frame)
  "Ask for a file, and edit it as text."
  (let ((view (frame-active frame)))
    (ask-path view "Find file:"
              (format nil "~A/" (directory-location
                                 (browser-view-directory view)))
              (lambda (path) (open-text-file view path)))))

(define-command :save-buffer (frame)
  "Save the text in the active pane to its file."
  (let* ((view (frame-active frame))
         (buffer (browser-view-buffer view)))
    (if (eq (buffer-kind buffer) :text)
        (save-text-buffer view buffer)
        (say frame "Nothing to save"))))

(define-command :close-buffer (frame)
  "Close the buffer of the active pane, asking first when its text has
not been saved. A directory has nothing to close."
  (let* ((view (frame-active frame))
         (buffer (browser-view-buffer view)))
    (cond ((eq (buffer-kind buffer) :directory)
           (say frame "Nothing to close"))
          ((member (buffer-kind buffer) '(:messages :welcome))
           (show-home view))
          ((and (eq (buffer-kind buffer) :text)
                (not (typep buffer 'scratch-buffer))
                (text-buffer-modified-p buffer))
           (ask-yes-or-no view
                          (format nil "~A has unsaved changes. Close it?"
                                  (buffer-name buffer))
                          (lambda () (close-text-buffer frame buffer))))
          (t (close-text-buffer frame buffer)))))

(define-command :search-files (frame)
  "Search for files by name under the directory of the active pane, and
show what is found, as it is found, in that pane."
  (let* ((view (frame-active frame))
         (root (directory-location (browser-view-directory view)))
         (buffer (register-buffer (make-search-buffer root))))
    (show-buffer view buffer)))

(defun cycle-buffer (frame step)
  "Show the buffer STEP places on from the one in the active pane of
FRAME, among the open buffers of its group, going round at the ends,
which is what C-x Right and C-x Left do."
  (let* ((current (browser-view-buffer (frame-active frame)))
         (group (buffer-group current))
         (buffers (remove-if-not
                   (lambda (buffer) (string= group (buffer-group buffer)))
                   (listed-buffers)))
         (target (neighbor-buffer buffers current step)))
    (cond ((null target) (say frame "No buffer in this group"))
          ((eq target current) (say frame "Only buffer in this group"))
          (t (go-to-buffer frame target)))))

(define-command :next-buffer (frame)
  "Show the next buffer of the group of the active pane."
  (cycle-buffer frame 1))

(define-command :previous-buffer (frame)
  "Show the previous buffer of the group of the active pane."
  (cycle-buffer frame -1))

(define-command :show-scratch (frame)
  "Show the scratch buffer, in the active pane."
  (show-buffer (frame-active frame) (the-scratch-buffer)))

(define-command :show-messages (frame)
  "Show what yogi has said, in the active pane."
  (show-buffer (frame-active frame) (the-messages-buffer)))

(define-command :show-directory (frame)
  "Show the directory of the active pane again."
  (show-home (frame-active frame)))

(bind-key :frame "C-x C-f" :find-file)
(bind-key :frame "C-x C-s" :save-buffer)
(bind-key :frame "C-x s" :save-buffer)
(bind-key :frame "C-x k" :close-buffer)
(bind-key :frame "C-x d" :show-directory)
(bind-key :frame "C-h e" :show-messages)
(bind-key :frame "C-x x s" :show-scratch)
(bind-key :frame "C-x Right" :next-buffer)
(bind-key :frame "C-x Left" :previous-buffer)
(bind-key :frame "M-s f" :search-files)
(bind-key :dired "e" :edit-entry)
