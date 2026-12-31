(defpackage :yogi/workbench/minibuffer
  (:use :cl)
  (:import-from :yogi/core/files
                #:complete-path
                #:directory-matches
                #:resolve-path)
  (:import-from :yogi/core/completion
                #:fuzzy-filter)
  (:import-from :yogi/core/dired
                #:directory-location
                #:navigate)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command
                #:run-command
                #:run-key)
  (:import-from :yogi/workbench/pane
                #:act-load
                #:alert-pane
                #:focus-entries
                #:focus-zone
                #:pane-directory
                #:pane-listing-p
                #:pane-prompt
                #:say-pane
                #:sidebar-list-focused-p)
  (:import-from :yogi/workbench/prompt
                #:ask-in-minibuffer
                #:matches-text)
  (:import-from :yogi/workbench/frame
                #:frame-active)
  (:export #:minibuffer-text
           #:minibuffer-kind
           #:minibuffer-focused-p
           #:put-minibuffer-text
           #:replace-minibuffer
           #:edit-minibuffer
           #:show-minibuffer
           #:fit-minibuffer
           #:setting-minibuffer-p
           #:set-minibuffer-text
           #:command-minibuffer-p
           #:typing-p
           #:hide-minibuffer-list
           #:minibuffer-list-open-p
           #:minibuffer-list-tab
           #:show-minibuffer-list
           #:set-minibuffer-question
           #:begin-minibuffer-task
           #:minibuffer-task-p
           #:destination-matches
           #:finish-minibuffer-task
           #:start-typing
           #:stop-typing
           #:complete-minibuffer
           #:go-typed
           #:pane-key)
  (:documentation "The minibuffer, whatever draws it: the path of the
directory as buttons, or a text entry, with completion, to type a place
or, in a pane that shows text, a command. The toolkit has methods of the
generics that show the bar one way or the other and hold what is typed."))

(in-package :yogi/workbench/minibuffer)


;;; Code:

(defgeneric minibuffer-text (view)
  (:documentation "Return the text in the address entry of VIEW."))

(defgeneric minibuffer-kind (view)
  (:documentation "Return :ENTRY when the minibuffer of VIEW shows the
text entry, or :CRUMBS when it shows the buttons of the path."))

(defgeneric minibuffer-focused-p (view)
  (:documentation "True when the address entry of VIEW has the focus, or
had it last."))

(defgeneric put-minibuffer-text (view text)
  (:documentation "Put TEXT in the address entry of VIEW."))

(defgeneric replace-minibuffer (view text)
  (:documentation "Put TEXT in the address entry of VIEW, as if typed, with
the cursor at its end."))

(defgeneric edit-minibuffer (view text)
  (:documentation "Show the address entry of VIEW, holding TEXT, give it
the focus and put the cursor at its end."))

(defgeneric show-minibuffer (view kind)
  (:documentation "Show the minibuffer of VIEW as KIND says, :ENTRY or
:CRUMBS."))

(defvar *setting-minibuffer* nil
  "True while the program sets the text of a minibuffer, as against the
user typing in it.")

(defvar *command-minibuffers* (make-hash-table :test #'eq :weakness :key)
  "The views whose minibuffer is for commands, as they show a text and
not a directory, which a path is no use for.")

(defun setting-minibuffer-p ()
  "True while the text of a minibuffer is being set by the program."
  *setting-minibuffer*)

(defun command-minibuffer-p (view)
  "True when the minibuffer of VIEW is for commands, not for places."
  (gethash view *command-minibuffers*))

(defgeneric show-minibuffer-list (view kind &optional choices)
  (:documentation "List what KIND says under the minibuffer of VIEW: the
folders that match what is typed when it is :DIRECTORIES, or CHOICES, a
list of strings, that what is typed narrows down, when it is :CHOICES.")
  (:method (view kind &optional choices)
    (declare (ignore view kind choices))
    nil))

(defgeneric set-minibuffer-question (view text)
  (:documentation "Show TEXT in the address entry of VIEW while it is
empty, as the question that is asked there. An empty TEXT takes it away.")
  (:method (view text)
    (declare (ignore view text))
    nil))

(defgeneric minibuffer-list-open-p (view)
  (:documentation "True when the list under the minibuffer of VIEW is
shown.")
  (:method (view)
    (declare (ignore view))
    nil))

(defgeneric minibuffer-list-tab (view)
  (:documentation "Do what Tab does in the list under the minibuffer of
VIEW while it is shown, and return true, or return NIL when it is not.")
  (:method (view)
    (declare (ignore view))
    nil))

(defgeneric hide-minibuffer-list (view)
  (:documentation "Shut the list under the minibuffer of VIEW, if it is
shown.")
  (:method (view)
    (declare (ignore view))
    nil))

(defvar *minibuffer-tasks* (make-hash-table :test #'eq :weakness :key)
  "For each view that has a question in its minibuffer, the function that
takes the answer.")

(defun minibuffer-task-p (view)
  "True when the minibuffer of VIEW holds a question, not a place."
  (and (gethash view *minibuffer-tasks*) t))

(defun begin-minibuffer-task (view question text function
                       &key (kind :directories) choices)
  "Ask QUESTION in the minibuffer of VIEW, which holds TEXT, and have
FUNCTION called with the answer when Enter is pressed. KIND says what is
listed under the bar: the folders that match what is typed, for
:DIRECTORIES, nothing, for :TEXT, or CHOICES, a list of strings, for
:CHOICES, which is also what Enter takes from the row chosen. The question
is said on the status line, and in the bar while it is empty. Escape, or
any other way of leaving the bar, drops the question."
  (setf (gethash view *minibuffer-tasks*) function)
  (edit-minibuffer view text)
  (focus-zone view :bar)
  (say-pane view question)
  (set-minibuffer-question view question)
  (case kind
    (:directories (show-minibuffer-list view :directories))
    (:choices (show-minibuffer-list view :choices choices)))
  t)

(defun finish-minibuffer-task (view text)
  "Answer the question in the minibuffer of VIEW with TEXT, changing the
bar back, and return true. Nothing is done, and NIL is returned, when it
holds no question. An empty answer drops the question. What goes wrong is
said on the status line."
  (let ((function (gethash view *minibuffer-tasks*)))
    (when function
      (let ((answer (string-trim " " text)))
        (stop-typing view)
        (when (plusp (length answer))
          (handler-case (funcall function answer)
            (error (condition)
              (alert-pane view (princ-to-string condition))))))
      t)))

(defun destination-matches (text base)
  "Return the folders that the location TEXT, a path being typed, may be
completed to, with BASE for a path that is not absolute: the text up to
and with its last slash, and a list of (NAME POSITIONS) for the folders
there, the ones that the rest of TEXT fuzzy matches, the best first, or
all of them when nothing follows the slash. POSITIONS are the places of
the letters of NAME that matched."
  (let* ((slash (position #\/ text :from-end t))
         (head (if slash (subseq text 0 (1+ slash)) ""))
         (fragment (if slash (subseq text (1+ slash)) text))
         (names (directory-matches (resolve-path head base)
                                   (if (and (plusp (length fragment))
                                            (char= (char fragment 0) #\.))
                                       "."
                                       ""))))
    (values head
            (if (string= fragment "")
                (mapcar (lambda (name) (list name '())) names)
                (mapcar (lambda (match) (list (first match) (third match)))
                        (fuzzy-filter fragment names))))))

(defun set-minibuffer-text (view text)
  "Put TEXT in the minibuffer of VIEW, as the program and not the user
typing it, so that nothing reacts to it."
  (let ((*setting-minibuffer* t))
    (put-minibuffer-text view text)))

(defun fit-minibuffer (view)
  "Make the minibuffer of VIEW fit what the pane shows. A directory has
the buttons of its path. Anything else, a text or the messages, has no
path to show, so the bar is the entry for commands, holding > until one
is typed. It is not given the focus."
  (cond ((pane-listing-p view)
         (when (command-minibuffer-p view)
           (remhash view *command-minibuffers*)
           (show-minibuffer view :crumbs)))
        ((not (command-minibuffer-p view))
         (setf (gethash view *command-minibuffers*) t)
         (set-minibuffer-text view ">")
         (show-minibuffer view :entry))))

(defun typing-p (view)
  "True when the minibuffer of VIEW is a text entry that is being
typed in. The entry for commands that a text pane has is not, until it
has the focus."
  (and (eq (minibuffer-kind view) :entry)
       (or (not (command-minibuffer-p view))
           (minibuffer-focused-p view))
       t))

(defun start-typing (view &optional text)
  "Change the minibuffer of VIEW into a text entry holding TEXT, which
defaults to the location with a slash after it, and put the cursor at
its end."
  (remhash view *minibuffer-tasks*)
  (let ((location (directory-location (pane-directory view))))
    (edit-minibuffer view
                  (or text (if (string= location "/")
                               location
                               (concatenate 'string location "/"))))
    (focus-zone view :bar)))

(defun stop-typing (view)
  "Change the minibuffer of VIEW back into the path buttons, or when it
is for commands, to the empty entry for them, and give the focus to the
list."
  (when (gethash view *minibuffer-tasks*)
    (remhash view *minibuffer-tasks*)
    (set-minibuffer-question view "")
    (say-pane view ""))
  (hide-minibuffer-list view)
  (if (command-minibuffer-p view)
      (set-minibuffer-text view ">")
      (show-minibuffer view :crumbs))
  (focus-entries view)
  (focus-zone view :pane))

(defun complete-minibuffer (view)
  "Complete the text in the minibuffer of VIEW, as Tab does, and list
the directories that match on the status line."
  (multiple-value-bind (text matches)
      (complete-path (minibuffer-text view)
                     (directory-location (pane-directory view)))
    (replace-minibuffer view text)
    (alert-pane view (if (rest matches) (matches-text matches) ""))
    (values text matches)))

(defun go-typed (view)
  "Go to the place typed in the minibuffer of VIEW, and change the
bar back to buttons if that worked. A command is not a place, and is
left to the list of commands."
  (let* ((browser (pane-directory view))
         (text (string-trim " " (minibuffer-text view))))
    (cond
      ((finish-minibuffer-task view text)
       nil)
      ((and (plusp (length text)) (char= (char text 0) #\>))
       nil)
      ((string= text "")
       (stop-typing view))
      (t
       (let ((path (resolve-path text (directory-location browser))))
         (act-load view path
                   (lambda () (navigate browser path))
                   :on-success (lambda () (stop-typing view))))))))

(define-command :complete-minibuffer (view)
  "Complete the text in the location entry as far as it goes, and list
the directories that match. When nothing has been typed yet, or there is
nothing more to complete, show the history, to choose a place from. While
a list is shown, do what Tab does there."
  (unless (minibuffer-list-tab view)
    (let* ((location (directory-location (pane-directory view)))
           (start (if (string= location "/")
                      location
                      (concatenate 'string location "/")))
           (before (minibuffer-text view)))
      (if (string= before start)
          (run-command :show-history view)
          (when (string= before (complete-minibuffer view))
            (run-command :show-history view))))))

(bind-key :minibuffer "Tab" :complete-minibuffer)

(define-command :stop-typing (view)
  "Give up typing a location, and show the buttons again."
  (stop-typing view))

(define-command :edit-minibuffer (view)
  "Type a location, starting from the current one."
  (start-typing view))

(define-command :edit-minibuffer-root (view)
  "Type a location, starting at the root, unless one is being typed."
  (if (typing-p view)
      :pass
      (start-typing view "/")))

(define-command :edit-minibuffer-home (view)
  "Type a location, starting at the home directory, unless one is being
typed."
  (if (typing-p view)
      :pass
      (start-typing view "~/")))

(define-command :focus-minibuffer (frame)
  "Go to the minibuffer of the active pane, to type a place, or, in a
pane that shows text, a command."
  (let ((view (frame-active frame)))
    (start-typing view (and (not (pane-listing-p view)) ">"))))

(bind-key :frame-base "C-x a" :focus-minibuffer)

(bind-key :pane "C-l" :edit-minibuffer)
(bind-key :pane "/" :edit-minibuffer-root)
(bind-key :pane "~" :edit-minibuffer-home)

(defun pane-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :PANE
keymap has it, if it does anything. Return true if it did. Nothing is
done while a question is open, while a location is typed, or when the
pane shows no directory."
  (unless (or (pane-prompt view)
              (typing-p view)
              (sidebar-list-focused-p view)
              (not (pane-listing-p view)))
    (run-key :pane keyval state view)))
