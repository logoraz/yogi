(defpackage :yogi/core/keymap
  (:use :cl)
  (:import-from :yogi/core/undo
                #:record-undo)
  (:export #:*recent-commands*
           #:*before-command-functions*
           #:*command-name*
           #:command-count
           #:command-usage
           #:restore-command-usage
           #:note-command-run
           #:keymap-error
           #:modifier-key-p
           #:chord-string
           #:parse-keys
           #:keys-string
           #:define-keymap
           #:find-keymap
           #:keymap-names
           #:keymap-bindings
           #:bind-key
           #:bind-keys
           #:define-key
           #:unbind-key
           #:lookup-key
           #:define-command
           #:command-names
           #:command-documentation
           #:command-context
           #:command-keymaps
           #:command-keys
           #:run-command
           #:run-key
           #:dispatch-key)
  (:documentation "Keys, and what they do, in one place.

A key is written as Emacs writes it: a character, such as m or U, or a
name, such as Tab, Escape, Delete or F9, after any of the modifiers C-
for Control, M- for Alt, S- for Shift and s- for Super. Keys pressed one
after the other are written with a space between, as in \"C-x 3\". Shift
is part of a character already, so only the keys that have a name take
S-. A chord is one such key in its canonical form, a string, which is
what CHORD-STRING makes of a key press and PARSE-KEYS of a written key.

A command is a function of one argument, its context, which is what the
keys are for, such as a pane or a window. It is defined by name, with
DEFINE-COMMAND, and a name is a keyword. A keymap binds chords to
commands, or to keymaps of their own, for the keys that follow a prefix
such as Control+X. A command may give :PASS, when it has nothing to do
in the state it is in, so that the key goes on to where it would have.

The keymaps that yogi has are named at the end of this file, with the
context that goes with each. The user binds keys with BIND-KEY, to the
names of the commands there are, or to a function of their own."))

(in-package :yogi/core/keymap)

;;; Code:

(define-condition keymap-error (simple-error) ()
  (:documentation "A key that is not a key, a name that is not a keymap
or a command, or a binding that can not be made."))

(defun keymap-error (control &rest arguments)
  "Signal a KEYMAP-ERROR, with the message that the format control
CONTROL makes of ARGUMENTS."
  (error 'keymap-error :format-control control
                       :format-arguments arguments))


;;; Keys

(defconstant +shift-mask+ 1 "The modifier bit of the Shift key.")

(defconstant +control-mask+ 4 "The modifier bit of the Control key.")

(defconstant +alt-mask+ 8 "The modifier bit of the Alt key.")

(defconstant +super-mask+ 64 "The modifier bit of the Super key.")

(defparameter *named-keys*
  (append '((32 . "SPC") (65289 . "Tab") (65307 . "Escape")
            (65293 . "Return") (65421 . "Return") (65288 . "BackSpace")
            (65056 . "Tab")
            (65535 . "Delete") (65439 . "Delete") (65379 . "Insert")
            (65360 . "Home") (65367 . "End") (65361 . "Left")
            (65362 . "Up") (65363 . "Right") (65364 . "Down")
            (65365 . "PageUp") (65366 . "PageDown"))
          (loop :for number :from 1 :to 12
                :collect (cons (+ 65469 number)
                               (format nil "F~D" number))))
  "The key values of the keys that have a name, and the names.")

(defun modifier-key-p (keyval)
  "True when KEYVAL is the key value of a key that only changes what
others do, such as Shift."
  (or (<= 65505 keyval 65518) (= keyval 65027)))

(defun mask-p (state bit keyword)
  "True when the modifier STATE of a key press, a number or a list of
keywords, has the modifier with the bit BIT, which KEYWORD names."
  (if (integerp state)
      (logtest state bit)
      (and (member keyword state) t)))

(defun keyval-name (keyval)
  "Return the name of the key with the key value KEYVAL, a string, which
is the character of a key that has one, or NIL if it has no name here."
  (if (<= 33 keyval 126)
      (string (code-char keyval))
      (cdr (assoc keyval *named-keys*))))

(defun make-chord (control alt shift super name)
  "Return the chord for the key NAME with the modifiers that are true."
  (format nil "~:[~;C-~]~:[~;M-~]~:[~;S-~]~:[~;s-~]~A"
          control alt shift super name))

(defun chord-string (keyval state)
  "Return the chord of the key press with the key value KEYVAL and the
modifier STATE, a number or a list of keywords, or NIL for a key with no
name here, such as Shift alone. Shift counts for the keys that have a
name, and not for a character, as the character is shifted already. A
letter pressed with Control, Alt or Super is the small one."
  (let ((name (keyval-name keyval)))
    (when name
      (let* ((character (= (length name) 1))
             (control (mask-p state +control-mask+ :control-mask))
             (alt (mask-p state +alt-mask+ :alt-mask))
             (super (mask-p state +super-mask+ :super-mask))
             (shift (and (not character)
                         (mask-p state +shift-mask+ :shift-mask))))
        (make-chord control alt shift super
                    (if (and character (or control alt super))
                        (string-downcase name)
                        name))))))

(defun parse-chord (token)
  "Return the chord that the written key TOKEN stands for, such as
\"C-x\", or signal a KEYMAP-ERROR if it is not a key."
  (let ((control nil) (alt nil) (shift nil) (super nil) (name token))
    (loop :while (and (> (length name) 2)
                      (char= (char name 1) #\-)
                      (find (char name 0) "CMSs"))
          :do (ecase (char name 0)
                (#\C (setf control t))
                (#\M (setf alt t))
                (#\S (setf shift t))
                (#\s (setf super t)))
              (setf name (subseq name 2)))
    (let ((character (and (= (length name) 1)
                          (<= 33 (char-code (char name 0)) 126))))
      (unless (or character (rassoc name *named-keys* :test #'string=))
        (keymap-error "~S is not a key." token))
      (when (and shift character)
        (keymap-error "~S: write the character that Shift makes, as A ~
                       is for Shift and a." token))
      (make-chord control alt shift super
                  (if (and character (or control alt super))
                      (string-downcase name)
                      name)))))

(defun parse-keys (keys)
  "Return the chords of KEYS, keys written with a space between, such as
\"C-x 3\", as a list of strings. Signal a KEYMAP-ERROR if there are none,
or one is not a key."
  (let ((tokens (remove "" (uiop:split-string keys :separator " ")
                        :test #'string=)))
    (unless tokens
      (keymap-error "There are no keys in ~S." keys))
    (mapcar #'parse-chord tokens)))

(defun keys-string (chords)
  "Return CHORDS, a list of strings, written with a space between."
  (format nil "~{~A~^ ~}" chords))


;;; Keymaps

(defstruct (keymap (:copier nil))
  "What keys do: a NAME, a keyword, or NIL for the keymap of a prefix, a
DOCUMENTATION, a TABLE of what each chord is bound to, which is a
command name, a function, or the keymap of the keys that follow it, and
a PARENT, a keymap or NIL, whose keys work where this one binds none."
  (name nil :read-only t)
  (documentation "" :read-only t)
  (table (make-hash-table :test #'equal) :read-only t)
  (parent nil))

(defvar *keymaps* (make-hash-table :test #'eq)
  "The keymaps, by name.")

(defun define-keymap (name &optional (documentation "") parent)
  "Define the keymap NAME, a keyword, with the DOCUMENTATION that says
what its context is, unless there is one. PARENT, the name of a keymap
or NIL, makes the keys of that keymap work in this one wherever it binds
none of its own. A keymap that is there keeps its bindings. Return it."
  (check-type name keyword)
  (let ((map (or (gethash name *keymaps*)
                 (progn
                   (record-undo (lambda () (remhash name *keymaps*)))
                   (setf (gethash name *keymaps*)
                         (make-keymap :name name
                                      :documentation documentation))))))
    (when parent
      (let ((old (keymap-parent map))
            (new (find-keymap parent)))
        (when (eq new map)
          (keymap-error "The keymap ~S can not be its own parent." name))
        (record-undo (lambda () (setf (keymap-parent map) old)))
        (setf (keymap-parent map) new)))
    map))

(defun find-keymap (keymap)
  "Return KEYMAP, or the keymap it names. Signal a KEYMAP-ERROR if there
is none by that name."
  (if (keymap-p keymap)
      keymap
      (or (gethash keymap *keymaps*)
          (keymap-error "There is no keymap ~S." keymap))))

(defun keymap-names ()
  "Return the names of the keymaps, sorted."
  (sort (loop :for name :being :the :hash-keys :of *keymaps*
              :collect name)
        #'string<))

(defun lookup-key (keymap chords)
  "Look the list CHORDS up in KEYMAP, a keymap or its name, and, where it
binds none, in its parent. Return what they are bound to and what it is:
a command, as a name or a function, and :COMMAND, a keymap of the keys
that go on, and :PREFIX, or NIL and NIL, if they are bound to nothing."
  (let ((map (find-keymap keymap)))
    (loop
      (multiple-value-bind (binding kind) (lookup-own-key map chords)
        (when (or kind (null (keymap-parent map)))
          (return (values binding kind)))
        (setf map (keymap-parent map))))))

(defun lookup-own-key (keymap chords)
  "Look CHORDS up in KEYMAP, which is a keymap, as LOOKUP-KEY does, but
leave its parent out."
  (let ((map keymap))
    (loop :for (chord . more) :on chords
          :for entry := (gethash chord (keymap-table map))
          :do (cond ((null entry)
                     (return (values nil nil)))
                    ((keymap-p entry)
                     (if more
                         (setf map entry)
                         (return (values entry :prefix))))
                    (more
                     (return (values nil nil)))
                    (t
                     (return (values entry :command))))
          :finally (return (values nil nil)))))

(defun bind-key (keymap keys binding)
  "Bind KEYS, written as \"C-x 3\" is, in KEYMAP, a keymap or its name,
to BINDING: the name of a command, a keyword, or a function of one
argument. Keys that had a binding have this one now; those that follow
a prefix make the keymap of the prefix, if it is not there. Signal a
KEYMAP-ERROR if a prefix in KEYS is bound to a command already. Return
BINDING."
  (check-type binding (or keyword function))
  (let ((map (find-keymap keymap))
        (chords (parse-keys keys)))
    (loop :for (chord . more) :on chords
          :for entry := (gethash chord (keymap-table map))
          :do (cond ((null more)
                     (let ((table (keymap-table map))
                           (key chord)
                           (old entry))
                       (record-undo
                        (lambda ()
                          (if old
                              (setf (gethash key table) old)
                              (remhash key table)))))
                     (setf (gethash chord (keymap-table map)) binding))
                    ((keymap-p entry)
                     (setf map entry))
                    (entry
                     (keymap-error "~A is a command, so it can not be ~
                                    a prefix, as in ~S." chord keys))
                    (t
                     (let ((prefix (make-keymap)))
                       (setf (gethash chord (keymap-table map)) prefix
                             map prefix)))))
    binding))

(defun global-keymaps ()
  "Return the names of the keymaps that :GLOBAL stands for: the ones that
work wherever a pane or a window is, with no question or entry in the
way."
  '(:window :frame-base :frame :pane))

(defun global-keymap (binding)
  "Return the name of the keymap that a global key bound to BINDING goes
in, which is the one whose context is the context of the command: :FRAME
for a command of a frame, :PANE for one of a view and :WINDOW for one of
a window. Signal a KEYMAP-ERROR when BINDING is not the name of a command
there is, or the command is for something that has no keys of its own to
every pane, such as a popup."
  (unless (and (keywordp binding) (command-context binding))
    (keymap-error "A key bound for everywhere has to be bound to the name ~
                   of a command, and ~S is none." binding))
  (case (command-context binding)
    (:frame :frame)
    (:view :pane)
    (:window :window)
    (t (keymap-error "~S is for a ~(~A~), which has keys of its own, so ~
                      bind it in a keymap." binding
                     (command-context binding)))))

(defun bind-keys (keymap keys binding)
  "Bind KEYS, written as \"C-x 3\" is, in KEYMAP as BIND-KEY does, with
three things more. KEYMAP may be :GLOBAL, and the keys go in the keymap
that suits the command (see GLOBAL-KEYMAP). A BINDING of NIL takes the
binding of KEYS away, from every global keymap for :GLOBAL. And a
BINDING that is the name of a command that is not there is an error, so
that a mistyped name is found when the keys are bound and not when they
are pressed. Return BINDING."
  (cond ((null binding)
         (dolist (map (if (eq keymap :global) (global-keymaps) (list keymap)))
           (unbind-key map keys)))
        (t
         (when (and (keywordp binding) (null (command-context binding)))
           (keymap-error "There is no command ~S." binding))
         (bind-key (if (eq keymap :global) (global-keymap binding) keymap)
                   keys binding)))
  binding)

(defmacro define-key (&rest arguments)
  "Bind keys in a keymap, from a list of keys and what they do, as the
user does in a config file. ARGUMENTS begin with the name of a keymap,
a keyword such as :DIRED, or :GLOBAL, which is what there is when none is
named, and go on as keys followed by their binding, which is the name of
a command, a function (a LAMBDA form, say) of the context, or NIL, to
take the keys away:

  (define-key :dired \"m\" :mark-entry \"x\" nil)
  (define-key \"C-c f\" :search-files)
  (define-key :frame \"C-c\" (\"m\" :show-messages \"d\" :show-directory))

A binding that is a list that begins with a string is a group of keys that
follow the keys before it, as the keys after a prefix do. Return the name
of the keymap."
  (let ((keymap (if (keywordp (first arguments))
                    (first arguments)
                    :global))
        (items (if (keywordp (first arguments))
                   (rest arguments)
                   arguments)))
    (labels ((group-p (binding)
               (and (consp binding) (stringp (first binding))))
             (expand (items prefix)
               (loop :while items
                     :for keys := (pop items)
                     :collect (progn
                                (unless (stringp keys)
                                  (error "DEFINE-KEY: ~S is not keys, as ~
                                          \"C-x 3\" is." keys))
                                (when (endp items)
                                  (error "DEFINE-KEY: ~S has no binding."
                                         keys))
                                (let ((full (if prefix
                                                (format nil "~A ~A"
                                                        prefix keys)
                                                keys))
                                      (binding (pop items)))
                                  (if (group-p binding)
                                      `(progn ,@(expand binding full))
                                      `(bind-keys ,keymap ,full
                                                  ,binding)))))))
      `(progn ,@(expand items nil)
              ,keymap))))

(defun unbind-key (keymap keys)
  "Take the binding of KEYS, written as \"C-x 3\" is, out of KEYMAP, a
keymap or its name. Return true if there was one."
  (let ((map (find-keymap keymap))
        (chords (parse-keys keys)))
    (dolist (chord (butlast chords))
      (let ((entry (gethash chord (keymap-table map))))
        (if (keymap-p entry)
            (setf map entry)
            (return-from unbind-key nil))))
    (let* ((table (keymap-table map))
           (key (car (last chords)))
           (old (gethash key table)))
      (when old
        (record-undo (lambda () (setf (gethash key table) old))))
      (and (remhash key table) t))))

(defun keymap-bindings (keymap)
  "Return the bindings of KEYMAP, a keymap or its name, as a list of
conses of the keys, written as \"C-x 3\" is, and what they are bound to,
sorted by the keys. The keys that follow a prefix are listed with it, and
so are those of the parents of KEYMAP that it does not bind itself."
  (let ((map (find-keymap keymap))
        (found '()))
    (loop :for each := (keymap-parent map) :then (keymap-parent each)
          :while each
          :do (dolist (binding (own-bindings each))
                (unless (assoc (car binding) found :test #'string=)
                  (push binding found))))
    (let ((own (own-bindings map)))
      (setf found (remove-if (lambda (binding)
                               (assoc (car binding) own :test #'string=))
                             found))
      (setf found (append own found)))
    (sort found #'string< :key #'car)))

(defun own-bindings (keymap)
  "Return the bindings of KEYMAP as KEYMAP-BINDINGS does, without those
of its parents."
  (let ((found '()))
    (labels ((walk (map before)
               (maphash (lambda (chord entry)
                          (let ((chords (append before (list chord))))
                            (if (keymap-p entry)
                                (walk entry chords)
                                (push (cons (keys-string chords) entry)
                                      found))))
                        (keymap-table map))))
      (walk (find-keymap keymap) '()))
    (sort found #'string< :key #'car)))


;;; Commands

(defstruct (command (:conc-name entry-) (:copier nil))
  "A command: its NAME, a keyword, the FUNCTION of its context that does
it, DOCUMENTATION that says what it does, and CONTEXT, a keyword that
says what the function is given, as :VIEW or :FRAME."
  (name nil :read-only t)
  (function nil :read-only t)
  (documentation "" :read-only t)
  (context nil :read-only t))

(defvar *commands* (make-hash-table :test #'eq)
  "The commands, by name.")

(defun register-command (name documentation function &optional context)
  "Make FUNCTION the command NAME, a keyword, which DOCUMENTATION says
the use of, and which takes what CONTEXT, a keyword, says. Return NAME."
  (check-type name keyword)
  (let ((old (gethash name *commands*)))
    (record-undo (lambda ()
                   (if old
                       (setf (gethash name *commands*) old)
                       (remhash name *commands*)))))
  (setf (gethash name *commands*)
        (make-command :name name :function function
                      :documentation documentation :context context))
  name)

(defmacro define-command (name (context) documentation &body body)
  "Define the command NAME, a keyword, as BODY, with CONTEXT bound to
what the keys are for. DOCUMENTATION says what it does. BODY may give
:PASS, if it has nothing to do, so that the key goes on. Defining a
name again replaces the command. The name of CONTEXT, as a keyword, is
what the command is for: a command with a CONTEXT of VIEW is for a view.
Return NAME."
  `(register-command ,name ,documentation
                     (lambda (,context)
                       (declare (ignorable ,context))
                       ,@body)
                     ,(intern (symbol-name context) :keyword)))

(defun command-names ()
  "Return the names of the commands, sorted."
  (sort (loop :for name :being :the :hash-keys :of *commands*
              :collect name)
        #'string<))

(defun command-documentation (name)
  "Return what the command NAME does, as a string, or NIL if there is no
such command."
  (let ((command (gethash name *commands*)))
    (and command (entry-documentation command))))

(defun command-context (name)
  "Return what the command NAME is for, a keyword such as :VIEW or
:FRAME, which is the name of what its function is given, or NIL if there
is no such command."
  (let ((command (gethash name *commands*)))
    (and command (entry-context command))))

(defun command-keymaps (name)
  "Return the names of the keymaps that have a key bound to the command
NAME."
  (loop :for keymap :in (keymap-names)
        :when (find name (keymap-bindings keymap) :key #'cdr)
          :collect keymap))

(defun command-keys (name)
  "Return the keys of the first binding of the command NAME, written as
\"C-x 3\" is, or NIL if it has none. The standard maps come first, the
one for the window, then the frame, then the panes."
  (let ((order '(:window :frame :pane :dired)))
    (dolist (keymap (append order
                            (set-difference (keymap-names) order)))
      (let ((binding (find name (keymap-bindings keymap) :key #'cdr)))
        (when binding
          (return (car binding)))))))

(defvar *before-command-functions* '()
  "Functions with no arguments, called just before a command runs, from
a key or from the palette, so that what the last one said can go.")

(defvar *command-name* nil
  "The name of the command that is about to run, while the
*BEFORE-COMMAND-FUNCTIONS* are called, or NIL when it is a function.")

(defun run-binding (binding context)
  "Run BINDING, the name of a command or a function, for CONTEXT. Return
true, unless it gave :PASS. Signal a KEYMAP-ERROR if there is no command
by the name. The *BEFORE-COMMAND-FUNCTIONS* are called first."
  (let ((*command-name* (and (symbolp binding) binding)))
    (dolist (function *before-command-functions*)
      (funcall function)))
  (let ((function (if (functionp binding)
                      binding
                      (let ((command (gethash binding *commands*)))
                        (unless command
                          (keymap-error "There is no command ~S."
                                        binding))
                        (entry-function command)))))
    (not (eq :pass (funcall function context)))))


;;; Keys at work

(defvar *recent-commands* '()
  "The names of the commands run by a key or from the palette, the last
one first.")

(defvar *command-counts* (make-hash-table :test 'eq)
  "How many times each command was run by a key or from the palette, by
name.")

(defun command-count (name)
  "Return how many times the command NAME was run by a key or from the
palette."
  (gethash name *command-counts* 0))

(defun note-command-run (name)
  "Make NAME the command run last, among *RECENT-COMMANDS*, and count it."
  (incf (gethash name *command-counts* 0))
  (setf *recent-commands*
        (cons name (remove name *recent-commands*))))

(defun command-usage ()
  "Return what was run, as a list of (NAME COUNT) for each command run by
a key or from the palette, the one run last first. It is what
RESTORE-COMMAND-USAGE takes, to keep the palette in order from one run to
the next."
  (loop :for name :in *recent-commands*
        :collect (list name (command-count name))))

(defun restore-command-usage (usage)
  "Make the commands count as USAGE, a list as COMMAND-USAGE returns, says,
the first having been run last. What was counted before is dropped. An
item that is no list of a command and a count above 0, or that names a
command there is no more, is left out, so a bad list does no harm."
  (clrhash *command-counts*)
  (setf *recent-commands* '())
  (dolist (item usage)
    (when (and (consp item)
               (keywordp (first item))
               (consp (rest item))
               (typep (second item) '(integer 1))
               (member (first item) (command-names))
               (not (member (first item) *recent-commands*)))
      (setf (gethash (first item) *command-counts*) (second item))
      (push (first item) *recent-commands*)))
  (setf *recent-commands* (nreverse *recent-commands*))
  *recent-commands*)

(defun run-key-command (name context)
  "Run the command NAME for CONTEXT as RUN-BINDING does, and note it among
*RECENT-COMMANDS* if it did not give :PASS. Return what RUN-BINDING does."
  (let ((used (run-binding name context)))
    (when used
      (note-command-run name))
    used))

(defun run-command (name context)
  "Run the command NAME, a keyword, for CONTEXT. Return true unless it
gave :PASS. Signal a KEYMAP-ERROR if there is no such command."
  (check-type name keyword)
  (run-binding name context))

(defun run-key (keymap keyval state context)
  "Run the command that the key press with the key value KEYVAL and the
modifier STATE is bound to in KEYMAP, a keymap or its name, for CONTEXT.
Return true if there was one, and it did not give :PASS."
  (let ((chord (chord-string keyval state)))
    (when chord
      (multiple-value-bind (binding kind) (lookup-key keymap (list chord))
        (and (eq kind :command)
             (run-key-command binding context))))))

(defun dispatch-key (keymap pending keyval state context)
  "Run what the key press with the key value KEYVAL and the modifier
STATE does in KEYMAP, a keymap or its name, after the chords PENDING,
which are the keys of a prefix that were pressed before, for CONTEXT.
Return three values: the chords that are pending now, a list or NIL,
true if the key was used, and, if PENDING and the key are bound to
nothing, the chords of them. A key that only changes what others do
leaves things as they were."
  (cond ((modifier-key-p keyval)
         (values pending nil nil))
        (t
         (let ((chords (append pending
                               (list (or (chord-string keyval state)
                                         "<unknown>")))))
           (multiple-value-bind (binding kind) (lookup-key keymap chords)
             (case kind
               (:prefix (values chords t nil))
               (:command (values nil (run-key-command binding context) nil))
               (t (if pending
                      (values nil t chords)
                      (values nil nil nil)))))))))


;;; The keymaps of yogi

(define-keymap :window
  "Keys that work anywhere in a window. The context is the frame of the
window.")

(define-keymap :frame-base
  "The generic keys of a window, which :FRAME inherits: to quit, to go
round the parts of the window and the views of the rail, and to ask for
help. A key that :FRAME binds itself wins over these. The context is the
frame.")

(define-keymap :frame
  "Keys for the panes of a window, which do nothing while the location is
being typed or a question is open. The context is the frame."
  :frame-base)

(define-keymap :pane
  "Keys for the active pane, which do nothing while a question is open.
The context is the view of the pane.")

(define-keymap :dired
  "Keys for working on files, which do nothing while the location is
being typed or a question is open. The context is the view of the pane.")


(define-keymap :prompt
  "Keys while a question for a path is open. The context is the view of
the pane.")

(define-keymap :special
  "Keys that every special buffer has, which are safe in a text entry as
well as in a list: to leave, to step to the next and the previous row,
and to go round the views of the rail. The context is the view of the
active pane."
  nil)

(define-keymap :special-list
  "Keys that every special buffer that is a list has, besides those of
:SPECIAL, which are plain characters, so only for a list, never an entry:
to open the row, and to make the rows again. The context is the view of
the active pane."
  :special)

(define-keymap :minibuffer
  "Keys of the Command Palette, in the entry in which a location, a
command or a question is typed and in the list that is shown under it,
which are one special buffer. They are those of :SPECIAL, safe in an
entry, with the keys that choose a row and open it. A key that does
nothing there, as there is no list, goes on to the entry. The context is
the view of the pane."
  :special)

(define-keymap :basket
  "Keys that every basket has, while its list has the focus in the
sidebar. The context is the view of the active pane."
  :special-list)

(define-keymap :places-basket
  "Keys while the places of the sidebar have the focus. The context is
the view of the active pane."
  :basket)

(define-keymap :scribe-basket
  "Keys while the tree of the project, or its file buffers, have the
focus in the sidebar. The context is the view of the active pane."
  :basket)

(define-keymap :buffers-basket
  "Keys while the list of the buffers has the focus in the sidebar. The
context is the view of the active pane."
  :basket)

(define-keymap :yogit-basket
  "Keys while the changes or the graph of Yogit have the focus in the
sidebar. The context is the view of the active pane."
  :basket)

(define-keymap :extensions-basket
  "Keys while the list of the extensions has the focus in the sidebar.
The context is the view of the active pane."
  :basket)

(define-keymap :search-basket
  "Keys while what a search found has the focus in the sidebar. The
context is the view of the active pane."
  :basket)

(define-keymap :editor
  "Keys for moving about and editing in the text of a pane, which do
nothing unless the text has the focus. The context is the view of the
pane.")

(define-keymap :lisp
  "Keys for editing Lisp by its structure, which work in a text in Lisp,
as well as those of the :EDITOR keymap. The context is the view of the
pane.")

(define-keymap :auto-fill
  "Keys that break a line at the fill column before they type, in a text
that does it. The context is the view of the pane.")

(define-keymap :search
  "Keys in the line a search for files is typed in. The context is the
view of the pane.")

(define-keymap :search-list
  "Keys in the list of what a search found. The context is the view of
the pane.")
