(defpackage :yogi/workbench/providers
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer-keymap
                #:buffer-kind
                #:buffer-string
                #:editor-point
                #:special-buffer
                #:text-buffer-path)
  (:import-from :yogi/core/completion
                #:fuzzy-filter)
  (:import-from :yogi/core/lisp
                #:*eval-package*
                #:eval-text)
  (:import-from :yogi/core/quick-open
                #:list-project-files)
  (:import-from :yogi/core/basket
                #:basket-field-value)
  (:import-from :yogi/core/rail
                #:find-rail-basket)
  (:import-from :yogi/workbench/editor
                #:editor-of)
  (:import-from :yogi/core/keymap
                #:run-command)
  (:import-from :yogi/workbench/minibuffer
                #:minibuffer-focused-p
                #:minibuffer-list-open-p)
  (:import-from :yogi/workbench/pane
                #:pane
                #:pane-buffer
                #:pane-frame
                #:say-pane)
  (:import-from :yogi/workbench/frame
                #:frame-rail
                #:rail-focus
                #:rail-show)
  (:import-from :yogi/workbench/quick-open
                #:quick-open-choose
                #:quick-open-root)
  (:import-from :yogi/workbench/special
                #:special-leave
                #:special-next
                #:special-open
                #:special-previous
                #:special-refresh
                #:view-special-buffer)
  (:export #:pick
           #:make-pick
           #:pick-text
           #:pick-detail
           #:pick-action
           #:provider
           #:provider-prefix
           #:provider-name
           #:provider-documentation
           #:define-provider
           #:find-provider
           #:provider-for-text
           #:provider-query
           #:provider-picks
           #:provider-prefixes
           #:minibuffer-buffer
           #:minibuffer-buffer-for
           #:minibuffer-buffer-text
           #:minibuffer-buffer-provider
           #:minibuffer-buffer-picks
           #:minibuffer-buffer-chosen
           #:update-minibuffer-buffer
           #:outline
           #:go-to-offset)
  (:documentation "What the Command Palette lists, by what is typed
first. The text typed in the minibuffer starts with a prefix that picks a
provider: > lists the commands, @ the symbols of the text in the pane, #
those of the files of the project, % looks for text in the files and :
evaluates Lisp in a package of the public symbols of yogi. A provider is
a function of what follows the prefix, and of the view, that returns the
picks to list, each with the text to show and what to do when it is
chosen. The minibuffer has a special buffer of its own, with its own
keymap, that holds the text, the picks and the one that is chosen, so
that what the toolkit draws is only what the buffer says."))

(in-package :yogi/workbench/providers)

;;; Code:

(defstruct (pick (:constructor make-pick (text &key detail action))
                 (:copier nil))
  "A row of the list of the Command Palette: the TEXT it shows, a DETAIL
that is shown beside it, or NIL, and the ACTION, a function of the view
that does what the row says when it is chosen."
  (text "" :type string)
  (detail nil)
  (action nil))

(defstruct (provider (:copier nil))
  "What lists the picks for a PREFIX, a character, under a NAME, a
keyword. The FUNCTION takes what follows the prefix, a string, and the
view, and returns a list of picks. DOCUMENTATION says what it lists."
  (prefix #\> :type character :read-only t)
  (name nil :type keyword :read-only t)
  (function nil :type function)
  (documentation "" :type string))

(defvar *providers* '()
  "The providers of the Command Palette, the first defined first.")

(defun register-provider (prefix name function documentation)
  "Make FUNCTION the provider NAME for PREFIX, with DOCUMENTATION. One
that has the prefix, or the name, is replaced. Return the provider."
  (let ((provider (make-provider :prefix prefix :name name
                                 :function function
                                 :documentation documentation)))
    (setf *providers*
          (append (remove-if (lambda (old)
                               (or (char= (provider-prefix old) prefix)
                                   (eq (provider-name old) name)))
                             *providers*)
                  (list provider)))
    provider))

(defmacro define-provider (name prefix (query view) documentation
                           &body body)
  "Define the provider NAME, a keyword, for PREFIX, a character. BODY
returns the list of picks for QUERY, what follows the prefix, in VIEW.
DOCUMENTATION says what it lists."
  `(register-provider ,prefix ,name
                      (lambda (,query ,view)
                        (declare (ignorable ,query ,view))
                        ,@body)
                      ,documentation))

(defun provider-prefixes ()
  "Return the prefixes of the providers, as a string."
  (map 'string #'provider-prefix *providers*))

(defun find-provider (prefix)
  "Return the provider for the character PREFIX, or NIL."
  (find prefix *providers* :key #'provider-prefix))

(defun provider-for-text (text)
  "Return the provider that the start of TEXT asks for, or NIL when it
starts with no prefix."
  (and (plusp (length text))
       (find-provider (char text 0))))

(defun provider-query (text)
  "Return what follows the prefix in TEXT, without the spaces around it."
  (string-trim " " (subseq text (min 1 (length text)))))

(defun provider-picks (provider query view)
  "Return the picks of PROVIDER for QUERY, in VIEW."
  (funcall (provider-function provider) query view))

(defun rank (query picks)
  "Return the PICKS that QUERY fuzzy matches by their text, the best
first, and all of them when QUERY is empty."
  (if (string= query "")
      picks
      (mapcar #'first (fuzzy-filter query picks :key #'pick-text))))


;;; The special buffer of the minibuffer

(defclass minibuffer-buffer (special-buffer)
  ((view :initarg :view :reader minibuffer-buffer-view)
   (text :initform "" :accessor minibuffer-buffer-text
         :documentation "What is typed in the minibuffer.")
   (provider :initform nil :accessor minibuffer-buffer-provider
             :documentation "The provider the text asks for, or NIL.")
   (picks :initform '() :accessor minibuffer-buffer-picks
          :documentation "The picks of the list, in the order of its
rows.")
   (chosen :initform nil :accessor minibuffer-buffer-chosen
           :documentation "The index of the pick that is chosen, or
NIL."))
  (:documentation "The special buffer of the minibuffer of a view: what
is typed, what that lists and which row is chosen. Its keys are those of
the :MINIBUFFER keymap, for the entry and for the list under it."))

(defmethod buffer-keymap ((buffer minibuffer-buffer))
  :minibuffer)

(defmethod view-special-buffer :around ((view pane))
  "The special buffer of the minibuffer while its entry has the focus, or
its list is shown, and else what the toolkit says."
  (if (or (minibuffer-focused-p view) (minibuffer-list-open-p view))
      (minibuffer-buffer-for view)
      (call-next-method)))

(defvar *minibuffer-buffers* (make-hash-table :test #'eq :weakness :key)
  "The special buffer of the minibuffer of each view.")

(defun minibuffer-buffer-for (view)
  "Return the special buffer of the minibuffer of VIEW, made the first
time it is asked for."
  (or (gethash view *minibuffer-buffers*)
      (setf (gethash view *minibuffer-buffers*)
            (make-instance 'minibuffer-buffer :name "*minibuffer*"
                                              :view view))))

(defun update-minibuffer-buffer (view text)
  "Make the special buffer of the minibuffer of VIEW hold TEXT, find its
provider and list the picks it gives, the best first, and choose the
first. Return the buffer. Text that starts with no prefix lists
nothing."
  (let* ((buffer (minibuffer-buffer-for view))
         (provider (provider-for-text text))
         (picks (and provider
                     (provider-picks provider (provider-query text)
                                     view))))
    (setf (minibuffer-buffer-text buffer) text
          (minibuffer-buffer-provider buffer) provider
          (minibuffer-buffer-picks buffer) picks
          (minibuffer-buffer-chosen buffer) (and picks 0))
    buffer))

(defun choose-pick (buffer index)
  "Choose the pick of BUFFER at INDEX, the nearest one if INDEX is past
an end. Return true when there are picks."
  (let ((count (length (minibuffer-buffer-picks buffer))))
    (when (plusp count)
      (setf (minibuffer-buffer-chosen buffer)
            (max 0 (min (1- count) index)))
      t)))

(defmethod special-next ((buffer minibuffer-buffer) view)
  (if (choose-pick buffer (1+ (or (minibuffer-buffer-chosen buffer) -1)))
      t
      :pass))

(defmethod special-previous ((buffer minibuffer-buffer) view)
  (if (choose-pick buffer (1- (or (minibuffer-buffer-chosen buffer) 0)))
      t
      :pass))

(defmethod special-open ((buffer minibuffer-buffer) view)
  (let* ((index (minibuffer-buffer-chosen buffer))
         (pick (and index (nth index (minibuffer-buffer-picks buffer))))
         (action (and pick (pick-action pick))))
    (cond (action (funcall action view) t)
          (t :pass))))

(defmethod special-leave ((buffer minibuffer-buffer) view)
  "Give up typing, as the keys that leave do."
  (run-command :stop-typing view)
  t)

(defmethod special-refresh ((buffer minibuffer-buffer) view)
  (update-minibuffer-buffer view (minibuffer-buffer-text buffer))
  t)


;;; Outlines: what @ and # list

(defun lisp-file-p (path)
  "True when PATH names a file of Lisp."
  (and path (member (pathname-type path) '("lisp" "asd" "cl" "el")
                    :test #'string-equal)))

(defun markdown-file-p (path)
  "True when PATH names a file of Markdown."
  (and path (member (pathname-type path) '("md" "markdown")
                    :test #'string-equal)))

(defun html-file-p (path)
  "True when PATH names a file of HTML."
  (and path (member (pathname-type path) '("html" "htm")
                    :test #'string-equal)))

(defun line-starts (text)
  "Return the offsets of the starts of the lines of TEXT, as a list."
  (cons 0 (loop :for at :from 0 :below (length text)
                :when (char= (char text at) #\Newline)
                  :collect (1+ at))))

(defun line-end (text start)
  "Return the offset of the end of the line of TEXT that starts at START."
  (or (position #\Newline text :start start) (length text)))

(defun lisp-outline (text)
  "Return the definitions of the Lisp TEXT: for each form that starts at
the start of a line with (def or (define, the head and the name, as a
string, and its offset, as a list."
  (loop :for start :in (line-starts text)
        :for end := (line-end text start)
        :when (and (< (+ start 4) end)
                   (char= (char text start) #\()
                   (or (string= "(def" text :start2 start :end2 (+ start 4))
                       (string= "(define"
                                text :start2 start
                                     :end2 (min end (+ start 7)))))
          :append (let* ((space (position #\Space text :start start
                                                       :end end))
                         (head (and space (subseq text (1+ start) space)))
                         (stop (and space
                                    (position-if
                                     (lambda (char)
                                       (member char '(#\Space #\( #\))))
                                     text :start (1+ space) :end end)))
                         (name (and space
                                    (subseq text (1+ space)
                                            (or stop end)))))
                    (and head name (plusp (length name))
                         (list (list (format nil "~A ~A" head name)
                                     start))))))

(defun markdown-outline (text)
  "Return the headings of the Markdown TEXT, as lists of the heading,
with its marks, and its offset, leaving out what is in a fence."
  (let ((fenced nil))
    (loop :for start :in (line-starts text)
          :for end := (line-end text start)
          :for line := (subseq text start end)
          :do (when (and (>= (length line) 3)
                         (or (string= "```" line :end2 3)
                             (string= "~~~" line :end2 3)))
                (setf fenced (not fenced)))
          :when (and (not fenced) (plusp (length line))
                     (char= (char line 0) #\#))
            :collect (list (string-trim " " line) start))))

(defun html-outline (text)
  "Return the headings and the elements with an id of the HTML TEXT, as
lists of the label and the offset."
  (let ((found '()) (at 0))
    (loop
      (let ((open (position #\< text :start at)))
        (unless open (return))
        (let* ((close (or (position #\> text :start open) (length text)))
               (tag (subseq text (1+ open) close))
               (name (subseq tag 0 (position-if
                                    (lambda (char)
                                      (member char '(#\Space #\Newline #\/)))
                                    tag)))
               (id (let ((mark (search "id=\"" tag)))
                     (and mark
                          (let ((stop (position #\" tag
                                                :start (+ mark 4))))
                            (and stop (subseq tag (+ mark 4) stop)))))))
          (cond ((and (= (length name) 2)
                      (char-equal (char name 0) #\h)
                      (digit-char-p (char name 1)))
                 (let ((stop (or (position #\< text :start (1+ close))
                                 (length text))))
                   (push (list (format nil "~A ~A" name
                                       (string-trim
                                        '(#\Space #\Newline)
                                        (subseq text (1+ close) stop)))
                               open)
                         found)))
                (id
                 (push (list (format nil "<~A> #~A" name id) open)
                       found)))
          (setf at (1+ close)))))
    (nreverse found)))

(defun outline (text path)
  "Return the symbols of TEXT, the text of the file at PATH, as lists of a
label and an offset: definitions in Lisp, headings in Markdown and
headings and ids in HTML, and nothing for any other file."
  (cond ((lisp-file-p path) (lisp-outline text))
        ((markdown-file-p path) (markdown-outline text))
        ((html-file-p path) (html-outline text))
        (t '())))

(defgeneric go-to-offset (view offset)
  (:documentation "Move the cursor of the text VIEW shows to OFFSET.")
  (:method (view offset)
    (let ((editor (editor-of view)))
      (when editor
        (setf (editor-point editor) (min offset
                                         (length (buffer-string
                                                  (pane-buffer view)))))
        t))))

(defun buffer-path (buffer)
  "Return the path of the file of BUFFER, or NIL when it is not a text."
  (and (eq (buffer-kind buffer) :text)
       (text-buffer-path buffer)))

(define-provider :symbols #\@ (query view)
  "The definitions, headings or ids of the text in the pane."
  (let* ((buffer (pane-buffer view))
         (path (buffer-path buffer)))
    (rank query
          (loop :for (label offset) :in (outline (buffer-string buffer)
                                                 path)
                :collect (let ((offset offset))
                           (make-pick label
                                      :action (lambda (view)
                                                (go-to-offset
                                                 view offset))))))))

(defvar *workspace-limit* 400
  "How many files of the project the # provider reads.")

(defvar *outline-cache* (make-hash-table :test #'equal)
  "The outline of each file read for #, by its path, as a list of the
date the file was written and the outline.")

(defun file-outline (path)
  "Return the outline of the file at PATH, read again when it changed."
  (let ((date (ignore-errors (file-write-date path)))
        (cached (gethash path *outline-cache*)))
    (cond ((null date) '())
          ((and cached (eql (first cached) date)) (second cached))
          (t (let ((found (ignore-errors
                           (outline (uiop:read-file-string path) path))))
               (setf (gethash path *outline-cache*) (list date found))
               found)))))

(define-provider :workspace-symbols #\# (query view)
  "The definitions, headings or ids of the files of the project."
  (let ((root (quick-open-root view))
        (picks '())
        (count 0))
    (dolist (path (list-project-files root))
      (when (or (lisp-file-p path) (markdown-file-p path)
                (html-file-p path))
        (when (> (incf count) *workspace-limit*)
          (return))
        (dolist (entry (file-outline path))
          (let ((path path) (offset (second entry)))
            (push (make-pick (first entry)
                             :detail (enough-namestring path root)
                             :action (lambda (view)
                                       (quick-open-choose view path)
                                       (go-to-offset view offset)))
                  picks)))))
    (rank query (nreverse picks))))

(define-provider :text-search #\% (query view)
  "A search for text in the files of the project."
  (and (plusp (length query))
       (list (make-pick (format nil "Search the project for ~A" query)
                        :action
                        (lambda (view)
                          (let* ((frame (pane-frame view))
                                 (search (and frame
                                              (find-rail-basket
                                               (frame-rail frame)
                                               "search"))))
                            (when (and search (rail-show frame "search"))
                              (setf (basket-field-value search :query)
                                    query)
                              (rail-focus frame "search"))))))))

(defvar *eval-package-name* "YOGI-USER"
  "The name of the package that : evaluates in, which has the public
symbols of yogi.")

(define-provider :eval #\: (query view)
  "Evaluation of Lisp in a package of the public symbols of yogi."
  (and (plusp (length query))
       (list (make-pick (format nil "Evaluate ~A" query)
                        :detail (string-downcase *eval-package-name*)
                        :action
                        (lambda (view)
                          (let ((*eval-package*
                                  (or (find-package *eval-package-name*)
                                      *eval-package*)))
                            (multiple-value-bind (text failed)
                                (eval-text query)
                              (say-pane view
                                        (if failed
                                            (format nil "Error: ~A" text)
                                            text)))))))))
