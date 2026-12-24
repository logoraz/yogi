(defpackage :yogi/workbench/location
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
  (:import-from :yogi/workbench/echelon
                #:ask-in-bar
                #:matches-text)
  (:import-from :yogi/workbench/window
                #:act-load
                #:alert-pane
                #:focus-entries
                #:focus-zone
                #:frame-active
                #:pane-directory
                #:pane-listing-p
                #:pane-prompt
                #:say-pane
                #:shelf-list-focused-p)
  (:export #:address-text
           #:address-kind
           #:address-focused-p
           #:put-address-text
           #:replace-address
           #:edit-address
           #:show-address
           #:fit-bar
           #:setting-bar-p
           #:set-bar-text
           #:command-bar-p
           #:typing-p
           #:hide-address-list
           #:show-address-list
           #:set-address-question
           #:begin-bar-task
           #:bar-task-p
           #:destination-matches
           #:finish-bar-task
           #:start-typing
           #:stop-typing
           #:complete-location
           #:go-typed
           #:pane-key)
  (:documentation "The location bar, whatever draws it: the path of the
directory as buttons, or a text entry, with completion, to type a place
or, in a pane that shows text, a command. The toolkit has methods of the
generics that show the bar one way or the other and hold what is typed."))

(in-package :yogi/workbench/location)


;;; Code:

(defgeneric address-text (view)
  (:documentation "Return the text in the address entry of VIEW."))

(defgeneric address-kind (view)
  (:documentation "Return :ENTRY when the address bar of VIEW shows the
text entry, or :CRUMBS when it shows the buttons of the path."))

(defgeneric address-focused-p (view)
  (:documentation "True when the address entry of VIEW has the focus, or
had it last."))

(defgeneric put-address-text (view text)
  (:documentation "Put TEXT in the address entry of VIEW."))

(defgeneric replace-address (view text)
  (:documentation "Put TEXT in the address entry of VIEW, as if typed, with
the cursor at its end."))

(defgeneric edit-address (view text)
  (:documentation "Show the address entry of VIEW, holding TEXT, give it
the focus and put the cursor at its end."))

(defgeneric show-address (view kind)
  (:documentation "Show the address bar of VIEW as KIND says, :ENTRY or
:CRUMBS."))

(defvar *setting-bar* nil
  "True while the program sets the text of an address bar, as against the
user typing in it.")

(defvar *command-bars* (make-hash-table :test #'eq :weakness :key)
  "The views whose address bar is for commands, as they show a text and
not a directory, which a path is no use for.")

(defun setting-bar-p ()
  "True while the text of an address bar is being set by the program."
  *setting-bar*)

(defun command-bar-p (view)
  "True when the address bar of VIEW is for commands, not for places."
  (gethash view *command-bars*))

(defgeneric show-address-list (view kind &optional choices)
  (:documentation "List what KIND says under the address bar of VIEW: the
folders that match what is typed when it is :DIRECTORIES, or CHOICES, a
list of strings, that what is typed narrows down, when it is :CHOICES.")
  (:method (view kind &optional choices)
    (declare (ignore view kind choices))
    nil))

(defgeneric set-address-question (view text)
  (:documentation "Show TEXT in the address entry of VIEW while it is
empty, as the question that is asked there. An empty TEXT takes it away.")
  (:method (view text)
    (declare (ignore view text))
    nil))

(defgeneric hide-address-list (view)
  (:documentation "Shut the list under the address bar of VIEW, if it is
shown.")
  (:method (view)
    (declare (ignore view))
    nil))

(defvar *bar-tasks* (make-hash-table :test #'eq :weakness :key)
  "For each view that has a question in its address bar, the function that
takes the answer.")

(defun bar-task-p (view)
  "True when the address bar of VIEW holds a question, not a place."
  (and (gethash view *bar-tasks*) t))

(defun begin-bar-task (view question text function
                       &key (kind :directories) choices)
  "Ask QUESTION in the address bar of VIEW, which holds TEXT, and have
FUNCTION called with the answer when Enter is pressed. KIND says what is
listed under the bar: the folders that match what is typed, for
:DIRECTORIES, nothing, for :TEXT, or CHOICES, a list of strings, for
:CHOICES, which is also what Enter takes from the row chosen. The question
is said on the status line, and in the bar while it is empty. Escape, or
any other way of leaving the bar, drops the question."
  (setf (gethash view *bar-tasks*) function)
  (edit-address view text)
  (focus-zone view :bar)
  (say-pane view question)
  (set-address-question view question)
  (case kind
    (:directories (show-address-list view :directories))
    (:choices (show-address-list view :choices choices)))
  t)

(defun finish-bar-task (view text)
  "Answer the question in the address bar of VIEW with TEXT, changing the
bar back, and return true. Nothing is done, and NIL is returned, when it
holds no question. An empty answer drops the question. What goes wrong is
said on the status line."
  (let ((function (gethash view *bar-tasks*)))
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

(defun set-bar-text (view text)
  "Put TEXT in the address bar of VIEW, as the program and not the user
typing it, so that nothing reacts to it."
  (let ((*setting-bar* t))
    (put-address-text view text)))

(defun fit-bar (view)
  "Make the address bar of VIEW fit what the pane shows. A directory has
the buttons of its path. Anything else, a text or the messages, has no
path to show, so the bar is the entry for commands, holding > until one
is typed. It is not given the focus."
  (cond ((pane-listing-p view)
         (when (command-bar-p view)
           (remhash view *command-bars*)
           (show-address view :crumbs)))
        ((not (command-bar-p view))
         (setf (gethash view *command-bars*) t)
         (set-bar-text view ">")
         (show-address view :entry))))

(defun typing-p (view)
  "True when the location bar of VIEW is a text entry that is being
typed in. The entry for commands that a text pane has is not, until it
has the focus."
  (and (eq (address-kind view) :entry)
       (or (not (command-bar-p view))
           (address-focused-p view))
       t))

(defun start-typing (view &optional text)
  "Change the location bar of VIEW into a text entry holding TEXT, which
defaults to the location with a slash after it, and put the cursor at
its end."
  (remhash view *bar-tasks*)
  (let ((location (directory-location (pane-directory view))))
    (edit-address view
                  (or text (if (string= location "/")
                               location
                               (concatenate 'string location "/"))))
    (focus-zone view :bar)))

(defun stop-typing (view)
  "Change the location bar of VIEW back into the path buttons, or when it
is for commands, to the empty entry for them, and give the focus to the
list."
  (when (gethash view *bar-tasks*)
    (remhash view *bar-tasks*)
    (set-address-question view "")
    (say-pane view ""))
  (hide-address-list view)
  (if (command-bar-p view)
      (set-bar-text view ">")
      (show-address view :crumbs))
  (focus-entries view)
  (focus-zone view :pane))

(defun complete-location (view)
  "Complete the text in the location bar of VIEW, as Tab does, and list
the directories that match on the status line."
  (multiple-value-bind (text matches)
      (complete-path (address-text view)
                     (directory-location (pane-directory view)))
    (replace-address view text)
    (alert-pane view (if (rest matches) (matches-text matches) ""))
    (values text matches)))

(defun go-typed (view)
  "Go to the place typed in the location bar of VIEW, and change the
bar back to buttons if that worked. A command is not a place, and is
left to the list of commands."
  (let* ((browser (pane-directory view))
         (text (string-trim " " (address-text view))))
    (cond
      ((finish-bar-task view text)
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

(define-command :complete-location (view)
  "Complete the text in the location entry as far as it goes, and list
the directories that match. When nothing has been typed yet, or there is
nothing more to complete, show the history, to choose a place from."
  (let* ((location (directory-location (pane-directory view)))
         (start (if (string= location "/")
                    location
                    (concatenate 'string location "/")))
         (before (address-text view)))
    (if (string= before start)
        (run-command :show-history view)
        (when (string= before (complete-location view))
          (run-command :show-history view)))))

(define-command :stop-typing (view)
  "Give up typing a location, and show the buttons again."
  (stop-typing view))

(define-command :edit-location (view)
  "Type a location, starting from the current one."
  (start-typing view))

(define-command :edit-location-root (view)
  "Type a location, starting at the root, unless one is being typed."
  (if (typing-p view)
      :pass
      (start-typing view "/")))

(define-command :edit-location-home (view)
  "Type a location, starting at the home directory, unless one is being
typed."
  (if (typing-p view)
      :pass
      (start-typing view "~/")))

(define-command :focus-address (frame)
  "Go to the address bar of the active pane, to type a place, or, in a
pane that shows text, a command."
  (let ((view (frame-active frame)))
    (start-typing view (and (not (pane-listing-p view)) ">"))))

(bind-key :frame "C-x a" :focus-address)

(bind-key :location-entry "Tab" :complete-location)
(bind-key :location-entry "Escape" :stop-typing)
(bind-key :location-entry "C-g" :stop-typing)

(bind-key :pane "C-l" :edit-location)
(bind-key :pane "/" :edit-location-root)
(bind-key :pane "~" :edit-location-home)

(defun pane-key (view keyval state)
  "Do what the key with the key value KEYVAL does in VIEW, as the :PANE
keymap has it, if it does anything. Return true if it did. Nothing is
done while a question is open, while a location is typed, or when the
pane shows no directory."
  (unless (or (pane-prompt view)
              (typing-p view)
              (shelf-list-focused-p view)
              (not (pane-listing-p view)))
    (run-key :pane keyval state view)))
