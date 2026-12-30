(defpackage :yogi/core/rail
  (:use :cl)
  (:import-from :yogi/core/files
                #:join-path
                #:normalize-path
                #:parent-directory
                #:perform)
  (:import-from :yogi/core/basket
                #:basket
                #:basket-actions
                #:basket-badge
                #:basket-act
                #:basket-close-all
                #:basket-collapsible-p
                #:basket-footers
                #:basket-item-open-p
                #:basket-items
                #:basket-members
                #:basket-note
                #:basket-open-p
                #:basket-refresh
                #:basket-opened
                #:basket-pending
                #:basket-shape
                #:basket-title
                #:basket-toggled
                #:directory-p
                #:basket-set-open
                #:item
                #:item-action
                #:item-active-p
                #:item-buttons
                #:item-children
                #:item-name
                #:item-directory-p
                #:item-detail
                #:item-key
                #:item-open-p
                #:item-operation
                #:item-path
                #:item-peek
                #:make-command-item
                #:make-file-item
                #:make-subsection
                #:nested-basket
                #:places-basket
                #:notify-basket
                #:path-under-p
                #:project-name
                #:project-root
                #:subsection-item
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-entries
                #:buffer-kind
                #:buffer-display-name
                #:buffer-label
                #:buffer-name
                #:recent-buffers
                #:rename-buffer-paths
                #:text-buffer-path
                #:watch-buffers)
  (:import-from :yogi/core/context
                #:active-context
                #:context-name
                #:context-owns-p
                #:contexts
                #:contexts-list)
  (:import-from :yogi/core/dired
                #:directory-buffer
                #:directory-location)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/extension
                #:disable-extension
                #:enable-extension
                #:extension-core-p
                #:extension-name
                #:extension-names
                #:extension-problem
                #:extension-readme-file
                #:extension-status
                #:extension-title
                #:extension-version
                #:find-extension
                #:install-extension
                #:uninstall-extension
                #:watch-extensions)
  (:import-from :yogi/core/search-basket
                #:search-basket)
  (:import-from :yogi/core/yogit
                #:yogit-basket)
  (:export #:scribe-basket
           #:file-buffer-item
           #:entry-files
           #:entry-files-basket
           #:buffer-origin
           #:file-folder
           #:scribe-basket-root
           #:scribe-watched-directories
           #:scribe-basket-start
           #:set-project-root
           #:restore-project-root
           #:recent-projects
           #:pinned-projects
           #:project-pinned-p
           #:pin-project
           #:unpin-project
           #:step-pinned-project
           #:watch-pins
           #:project-pin-item
           #:create-project-entry
           #:rename-project-entry
           #:buffers-basket
           #:buffer-group
           #:buffer-group-buffers
           #:buffer-group-kind
           #:buffer-subsection
           #:buffer-subsection-key
           #:watch-members
           #:buffer-item
           #:buffer-item-buffer
           #:listed-buffers
           #:extensions-basket
           #:extension-item
           #:extension-item-extension
           #:extension-section
           #:rail-entry
           #:rail-entry-name
           #:rail-entry-icon
           #:rail-entry-title
           #:rail-entry-basket
           #:make-rail-entries
           #:find-rail-basket)
  (:documentation "The baskets on the rail, which the sidebar shows one at
a time: the places, a search, the open buffers, Scribe, which is the tree
of the files under a root, Yogit, which is source control, and the
extensions. Each is made for one window, with the state of what it
shows: the root of Scribe, what a search asks.

The root of Scribe is found from the first file that is opened, as the
nearest directory above it with a marker of a project, or its own
directory when there is none."))

(in-package :yogi/core/rail)

;;; Code:

(define-setting :project-root nil
  :type '(or null string)
  :documentation "The directory of the project that was open when yogi
was left, which the tree shows again at the next start.")

(define-setting :restore-project t
  :type 'boolean :kind :config
  :documentation "True to open the project that was open when yogi was
left, in Scribe, at the next start. Otherwise yogi starts with none.")

(define-setting :show-scribe-page t
  :type 'boolean :kind :config
  :documentation "True to show the Scribe page when Scribe is chosen on
the rail. Otherwise it shows the scratch buffer.")

(define-setting :recent-projects '()
  :type 'list
  :documentation "The directories of the projects that were open, the last
one first, which the Scribe page lists.")

(define-setting :pinned-projects '()
  :type 'list
  :documentation "The directories of the projects that are pinned, in the
order they were pinned in, which stay in Scribe and in the list of buffers
until they are taken off, and are there again at the next start.")

(define-setting :basket-section-open nil
  :type 'boolean
  :documentation "True when the Basket section at the bottom of the Scribe
view is open while a project is.")


;;; Pinned projects

(defvar *pin-watchers* '()
  "The functions that are called when the pinned projects change.")

(defun watch-pins (function)
  "Have FUNCTION, with no arguments, called whenever a project is pinned
or taken off."
  (push function *pin-watchers*))

(defun notify-pins ()
  "Tell those who watch the pinned projects that they changed."
  (dolist (watcher (reverse *pin-watchers*))
    (funcall watcher)))

(defun pinned-projects ()
  "Return the directories of the pinned projects, in the order they were
pinned in, leaving out those that are not there any more."
  (remove-if-not #'directory-p (setting :pinned-projects)))

(defun project-pinned-p (root)
  "True when the directory ROOT is a pinned project."
  (and root
       (member (normalize-path root) (setting :pinned-projects)
               :test #'string=)
       t))

(defun pin-project (root)
  "Pin the directory ROOT as a project, after those that are pinned, and
keep it for the next run. Return true when it was not pinned yet."
  (let ((root (normalize-path root)))
    (unless (project-pinned-p root)
      (setf (setting :pinned-projects)
            (append (setting :pinned-projects) (list root)))
      (notify-pins)
      t)))

(defun unpin-project (root)
  "Take the directory ROOT off the pinned projects. Return true when it
was pinned."
  (let ((root (normalize-path root)))
    (when (project-pinned-p root)
      (setf (setting :pinned-projects)
            (remove root (setting :pinned-projects) :test #'string=))
      (notify-pins)
      t)))

(defun step-pinned-project (current step)
  "Return the pinned project STEP places on from the directory CURRENT in
the ring of the pinned projects, or NIL when there are none. When CURRENT
is not pinned, STEP 1 gives the first and STEP -1 the last."
  (let* ((list (pinned-projects))
         (count (length list))
         (at (and current
                  (position (normalize-path current) list
                            :test #'string=))))
    (when (plusp count)
      (nth (mod (if at (+ at step) (if (plusp step) 0 -1)) count)
           list))))

(defclass project-pin-item (item)
  ((current :initarg :current :initform nil :reader item-active-p
            :documentation "True for the project that is open."))
  (:documentation "A pinned project, in the Projects subsection of Scribe:
its name and nothing else. One click opens it, and a button that is seen
while the row is passed over takes it off."))

(defmethod item-key ((item project-pin-item))
  (concatenate 'string "pin:" (item-path item)))

(defmethod item-action ((item project-pin-item))
  (list :pinned-project (item-path item)))

(defmethod item-peek ((item project-pin-item))
  nil)

(defmethod item-buttons ((item project-pin-item))
  '(("window-close-symbolic" "Remove Project" (:basket :unpin))))

(defmethod item-operation ((item project-pin-item) operation)
  (when (eq operation :discard)
    (list :basket :unpin)))

(defun pin-items (root)
  "Return the items of the pinned projects, the one at ROOT, the project
that is open, marked."
  (mapcar (lambda (path)
            (make-instance 'project-pin-item
                           :name (project-name path)
                           :path path
                           :icon "folder-symbolic"
                           :current (equal path root)))
          (pinned-projects)))


;;; Scribe

(defclass start-basket (basket)
  ((scribe :initarg :scribe :reader start-basket-scribe)
   (shut :initform '() :accessor start-basket-shut
         :documentation "The names of the subsections that are shut, in
the order they were shut in.")
   (seen :initform '() :accessor start-basket-seen
         :documentation "The files that were listed last, to tell the
basket changed only when they are others, not when one is viewed."))
  (:default-initargs :title "BASKET")
  (:documentation "The ways to begin: the Scribe buffer first, then
the scratch buffer, and to open a file, a directory or a project."))

(defclass file-buffer-item (buffer-item)
  ((folder :initarg :folder :initform "" :reader file-buffer-item-folder))
  (:documentation "An open file in the subsection of the files, shown by
its name and the folder it is in. One click on it shows it."))

(defmethod item-detail ((item file-buffer-item))
  (file-buffer-item-folder item))

(defmethod item-peek ((item file-buffer-item))
  nil)

(defun file-folder (path root)
  "Return the folder of the file PATH as it is shown: relative to ROOT,
the root of the project, as it is in Yogit, and empty for a file at the
root itself. A file that is not under ROOT, or with no ROOT, has its whole
folder, with the home directory written as ~."
  (let* ((folder (string-right-trim "/" (directory-namestring path)))
         (top (and root (string-right-trim "/" root)))
         (home (string-right-trim "/" (namestring (user-homedir-pathname)))))
    (flet ((under-p (directory)
             (and directory (plusp (length directory))
                  (>= (length folder) (length directory))
                  (string= directory folder :end2 (length directory))
                  (or (= (length folder) (length directory))
                      (char= #\/ (char folder (length directory)))))))
      (cond ((under-p top)
             (string-left-trim "/" (subseq folder (length top))))
            ((under-p home)
             (concatenate 'string "~" (subseq folder (length home))))
            (t folder)))))

(defun visited-files ()
  "Return the open buffers of files, in the order they were opened in."
  (remove-if-not (lambda (buffer)
                   (and (eq (buffer-kind buffer) :text)
                        (text-buffer-path buffer)))
                 *buffers*))

(defun entry-files (name)
  "Return the open buffers of files that the view NAME of the rail showed,
which are the stack of that view, in the order they were opened in. A file
that several views showed is one buffer, and is in the stack of each."
  (remove-if-not (lambda (buffer)
                   (member name (buffer-entries buffer) :test #'equal))
                 (visited-files)))

(defparameter *entry-titles*
  '(("places" . "Dired") ("search" . "Search") ("buffers" . "Buffers")
    ("scribe" . "Scribe") ("yogit" . "Yogit")
    ("extensions" . "Extensions"))
  "How the views of the rail are called, by their names.")

(defun buffer-origin (buffer)
  "Return the title of the view of the rail that showed BUFFER first, or
NIL when none did."
  (let ((name (first (buffer-entries buffer))))
    (and name (or (cdr (assoc name *entry-titles* :test #'string=))
                  name))))

(defun file-buffer-items (files root)
  "Return the items of the open FILES, each by its name and the folder it
is in, which is shown as it is under ROOT."
  (mapcar (lambda (buffer)
            (make-instance 'file-buffer-item
                           :buffer buffer
                           :name (buffer-name buffer)
                           :path (buffer-name buffer)
                           :icon "yogi-file-symbolic"
                           :folder (file-folder (text-buffer-path buffer)
                                                root)))
          files))

(defclass entry-files-basket (basket)
  ((entry :initarg :entry :reader entry-files-entry
          :documentation "The name of the view of the rail it is for.")
   (root-function :initarg :root-function :initform (constantly nil)
                  :reader entry-files-root-function
                  :documentation "A function with no arguments that returns
the root of the project, or NIL, which the folders are shown from.")
   (seen :initform '() :accessor entry-files-seen
         :documentation "The files that were listed last, to tell the
basket changed only when they are others, not when one is viewed."))
  (:default-initargs :title "File Buffers")
  (:documentation "The stack of a view of the rail: the files that it
showed and that are still open. Closing one closes it for every view."))

(defmethod basket-items ((basket entry-files-basket))
  (file-buffer-items (entry-files (entry-files-entry basket))
                     (funcall (entry-files-root-function basket))))

(defmethod basket-badge ((basket entry-files-basket))
  "The number of the files that are open, drawn blue when there are
some and gray when there are none. The title stays either way."
  (let ((count (length (basket-items basket))))
    (values count (plusp count))))

(defmethod basket-collapsible-p ((basket entry-files-basket))
  t)

(defmethod initialize-instance :after ((basket entry-files-basket) &key)
  (setf (entry-files-seen basket) (entry-files (entry-files-entry basket)))
  (watch-buffers (lambda ()
                   (let ((files (entry-files (entry-files-entry basket))))
                     (unless (equal files (entry-files-seen basket))
                       (setf (entry-files-seen basket) files)
                       (notify-basket basket))))))

(defmethod basket-items ((basket start-basket))
  (let* ((files (entry-files "scribe"))
         (scribe (start-basket-scribe basket))
         (root (and scribe (scribe-basket-root scribe)))
         (subsections
           (append
            (and files
                 (list (make-subsection "File Buffers"
                                        (file-buffer-items files root)
                                        :badge-active t)))
            (and (pinned-projects)
                 (list (make-subsection "Projects" (pin-items root)
                                        :badge-active t)))
            (list (make-subsection
                   "Start"
                   (mapcar (lambda (entry)
                             (make-command-item (first entry)
                                                (second entry)))
                           '(("Scribe Buffer" :show-scribe-page)
                             ("Scratch Buffer" :show-scratch)
                             ("Open File" :quick-open)
                             ("Open Directory" :open-directory)
                             ("Open Project" :open-project))))))))
    ;; A subsection that is shut goes under those that are open, and the
    ;; one that was shut last goes at the very bottom.
    (let ((shut (remove-if (lambda (item) (basket-item-open-p basket item))
                           subsections)))
      (setf (start-basket-shut basket)
            (append (remove-if-not
                     (lambda (name)
                       (find name shut :key #'item-name :test #'string=))
                     (start-basket-shut basket))
                    (mapcar #'item-name
                            (remove-if
                             (lambda (item)
                               (member (item-name item)
                                       (start-basket-shut basket)
                                       :test #'string=))
                             shut))))
      (append (remove-if-not (lambda (item) (basket-item-open-p basket item))
                             subsections)
              (mapcar (lambda (name)
                        (find name shut :key #'item-name :test #'string=))
                      (start-basket-shut basket))))))

(defmethod basket-shape ((basket start-basket))
  :tree)

(defmethod initialize-instance :after ((basket start-basket) &key)
  (setf (start-basket-seen basket) (entry-files "scribe"))
  (watch-pins (lambda () (notify-basket basket)))
  (watch-buffers (lambda ()
                   (let ((files (entry-files "scribe")))
                     (unless (equal files (start-basket-seen basket))
                       (setf (start-basket-seen basket) files)
                       (notify-basket basket))))))

(defmethod basket-collapsible-p ((basket start-basket))
  t)

(defmethod basket-act ((basket start-basket) key &rest arguments)
  (when (and (eq key :unpin) (typep (first arguments) 'project-pin-item))
    (unpin-project (item-path (first arguments)))))

(defmethod basket-open-p ((basket start-basket))
  (or (null (scribe-basket-root (start-basket-scribe basket)))
      (and (setting :basket-section-open) t)))

(defmethod basket-toggled ((basket start-basket) open)
  (when (scribe-basket-root (start-basket-scribe basket))
    (setf (setting :basket-section-open) open)))

(defclass scribe-basket (basket)
  ((root :initform nil :reader scribe-basket-root)
   (pending :initform nil :accessor scribe-basket-pending)
   (start :reader scribe-basket-start))
  (:default-initargs :title "Scribe")
  (:documentation "Scribe: the files under its root, as a tree whose
directories open and shut. With no root it has nothing, and the ways to
begin, a section under it, are all there is."))

(defmethod initialize-instance :after ((basket scribe-basket) &key)
  (setf (slot-value basket 'start)
        (make-instance 'start-basket :scribe basket))
  (watch-basket (scribe-basket-start basket)
                (lambda () (notify-basket basket)))
  (restore-project-root basket))

(defmethod basket-title ((basket scribe-basket))
  (let ((root (scribe-basket-root basket)))
    (if root
        (string-upcase (project-name root))
        "SCRIBE")))

(defmethod basket-shape ((basket scribe-basket))
  :tree)

(defmethod basket-footers ((basket scribe-basket))
  (list (scribe-basket-start basket)))

(defmethod basket-pending ((basket scribe-basket))
  (scribe-basket-pending basket))

(defmethod basket-items ((basket scribe-basket))
  (let ((root (scribe-basket-root basket)))
    (when root
      (item-children (make-file-item root :directory-p t)))))

(defmethod basket-actions ((basket scribe-basket))
  (when (scribe-basket-root basket)
    '(("yogi-new-file-symbolic" "New File..." (:basket :new-file))
      ("yogi-new-folder-symbolic" "New Folder..." (:basket :new-folder))
      ("yogi-refresh-symbolic" "Refresh Explorer" (:basket :refresh))
      ("yogi-collapse-symbolic" "Collapse Folders in Explorer"
       (:basket :collapse)))))

(defun scribe-watched-directories (basket)
  "Return the directories whose changes the tree of BASKET shows: its
root, and the directories of the tree that are open. It is none when there
is no root."
  (let ((root (scribe-basket-root basket)))
    (when root
      (cons root
            (loop :for key :being :the :hash-keys :of (basket-opened basket)
                    :using (:hash-value state)
                  :when (and (eq state :open) (stringp key)
                             (string/= key root) (directory-p key))
                    :collect key)))))

(defun set-project-root (basket root)
  "Make ROOT, a path, or NIL for none, the root of the project of BASKET,
with every directory shut, and keep it for the next run."
  (setf (slot-value basket 'root) (and root (normalize-path root))
        (scribe-basket-pending basket) nil
        (setting :project-root) (slot-value basket 'root))
  (when root
    (note-recent-project (slot-value basket 'root)))
  (basket-close-all basket)
  root)

(defparameter *recent-project-limit* 8
  "How many projects are kept as the recent ones.")

(defun note-recent-project (root)
  "Put ROOT first among the recent projects, once, and keep only the
last *RECENT-PROJECT-LIMIT*."
  (let ((all (cons root (remove root (setting :recent-projects)
                                :test #'equal))))
    (setf (setting :recent-projects)
          (subseq all 0 (min (length all) *recent-project-limit*)))))

(defun recent-projects (&optional (count 4))
  "Return the directories of the last COUNT projects that are open, the
last one first, leaving out those that are not there any more."
  (let ((found '()))
    (dolist (root (setting :recent-projects))
      (when (and (< (length found) count) (directory-p root))
        (push root found)))
    (nreverse found)))

(defun restore-project-root (basket)
  "Open the project that was open when yogi was left, as the setting
:PROJECT-ROOT has it, if the setting :RESTORE-PROJECT is true and its
directory is still there. Return the root, or NIL."
  (let ((root (and (setting :restore-project) (setting :project-root))))
    (when (and root (directory-p root))
      (setf (slot-value basket 'root) (normalize-path root))
      (scribe-basket-root basket))))

(defun target-directory (basket item)
  "Return the directory a new entry goes in: ITEM, the chosen row, when
it is a directory, the directory of ITEM when it is a file, or the root
when none is chosen."
  (cond ((null item) (scribe-basket-root basket))
        ((item-directory-p item) (item-path item))
        (t (parent-directory (item-path item)))))

(defun start-entry (basket kind item)
  "Begin the name of a new file or directory, as KIND, :FILE or
:DIRECTORY, says, in the directory that ITEM, the chosen row, tells. That
directory is opened to show the row for the name."
  (when (scribe-basket-root basket)
    (let ((directory (target-directory basket item)))
      (unless (string= directory (scribe-basket-root basket))
        (basket-set-open basket directory t))
      (setf (scribe-basket-pending basket) (list kind directory))
      (notify-basket basket))))

(defun start-rename (basket item)
  "Begin the new name of ITEM, a file or directory of the tree of BASKET,
which is shown in its row."
  (when (and item (scribe-basket-root basket))
    (setf (scribe-basket-pending basket)
          (list :rename (item-path item)))
    (notify-basket basket)))

(defmethod basket-act ((basket scribe-basket) key &rest arguments)
  (case key
    (:rename (start-rename basket (first arguments)))
    (:new-file (start-entry basket :file (first arguments)))
    (:new-folder (start-entry basket :directory (first arguments)))
    (:refresh (notify-basket basket))
    (:collapse (basket-close-all basket))
    (:give-up (when (scribe-basket-pending basket)
                (setf (scribe-basket-pending basket) nil)
                (notify-basket basket)))))

(defun rename-project-entry (basket path name)
  "Rename PATH, a file or directory of the tree of BASKET, to NAME, which
is in the directory it is in. Show the tree as it is then, and return the
new path. Signal an error that says why not, as when the name is taken."
  (let ((new (normalize-path (join-path (parent-directory path) name))))
    (unless (string= new path)
      (let ((failed (nth-value 1 (perform :rename (list path) new))))
        (when failed
          (error "~A" (cdr (first failed))))
        (rename-buffer-paths path new)))
    (setf (scribe-basket-pending basket) nil)
    (notify-basket basket)
    new))

(defun create-project-entry (basket kind directory name)
  "Make the file or directory called NAME, as KIND, :FILE or :DIRECTORY,
says, in DIRECTORY of BASKET, with the directories above it that are
missing, and show it in the tree. Return the path, or signal an error
that says why not, as when it exists already."
  (let ((path (join-path directory name)))
    (when (or (directory-p path)
              (probe-file (sb-ext:parse-native-namestring path)))
      (error "~A exists already" path))
    (if (eq kind :directory)
        (ensure-directories-exist
         (sb-ext:parse-native-namestring (concatenate 'string path "/")))
        (progn
          (ensure-directories-exist
           (sb-ext:parse-native-namestring
            (concatenate 'string (parent-directory path) "/")))
          (close (open (sb-ext:parse-native-namestring path)
                       :direction :output :if-does-not-exist :create))))
    (setf (scribe-basket-pending basket) nil)
    (basket-set-open basket directory t)
    path))


;;; Buffers

(defclass buffer-item (item)
  ((buffer :initarg :buffer :reader buffer-item-buffer))
  (:documentation "An open buffer. Choosing it shows it, and passing over
it looks at it."))

(defmethod item-key ((item buffer-item))
  (buffer-name (buffer-item-buffer item)))

(defmethod item-detail ((item buffer-item))
  (let* ((buffer (buffer-item-buffer item))
         (origin (buffer-origin buffer)))
    (if origin
        (format nil "~A (~A)" (buffer-label buffer) origin)
        (buffer-label buffer))))

(defmethod item-action ((item buffer-item))
  (list :buffer (buffer-item-buffer item)))

(defmethod item-peek ((item buffer-item))
  (list :peek (buffer-item-buffer item)))

(defun listed-buffers ()
  "Return the open buffers that the list of buffers shows: all but the
special ones, which no pane shows."
  (remove :special *buffers* :key #'buffer-kind))

;;; The buffers are grouped: the general ones, those of the projects, a
;;; subsection for each project that has something open, and those of the
;;; contexts, a subsection for each context. A buffer is in a project when
;;; its file or directory is under the root of one, and in a context when it
;;; is under the roots of one; so it may be in a project and in contexts,
;;; and is general when it is in no project.

(defclass buffer-group (basket)
  ((kind :initarg :kind :reader buffer-group-kind
         :documentation ":GENERAL, :PROJECTS or :CONTEXTS.")
   (owner :initarg :owner :reader buffer-group-owner
          :documentation "The basket of the buffers that has this group."))
  (:documentation "A section of the list of buffers: the buffers that
belong to no project, or the projects, or the contexts."))

(defclass buffer-subsection (subsection-item)
  ((owner :initarg :owner :reader buffer-subsection-owner)
   (kind :initarg :kind :reader buffer-subsection-kind
         :documentation ":PROJECT or :CONTEXT.")
   (key :initarg :key :reader buffer-subsection-key
        :documentation "The root of the project, or the name of the
context.")
   (buffers :initarg :buffers :reader buffer-subsection-buffers))
  (:documentation "A project, or a context, as a heading over its buffers,
with how many there are. The project that is open and the context that is
active are marked and open."))

(defclass scoped-buffer-item (buffer-item)
  ((scope :initarg :scope :reader scoped-buffer-item-scope))
  (:documentation "A buffer under a project or a context, which may be
under others too, so that its key says which."))

(defclass buffers-basket (nested-basket)
  ((root-function :initarg :root-function :initform (constantly nil)
                  :reader buffers-basket-root-function
                  :documentation "A function with no arguments that returns
the root of the project that is open, or NIL.")
   (general :initform '() :accessor buffers-basket-general
            :documentation "The general buffers, as of the last time they
changed.")
   (projects :initform '() :accessor buffers-basket-projects
             :documentation "The buffers of each project, as (ROOT .
BUFFERS), the one that is open first.")
   (context-buffers :initform '() :accessor buffers-basket-context-buffers
                    :documentation "The buffers of each context, as (NAME .
BUFFERS), in the order of the contexts.")
   (roots :initform (make-hash-table :test 'equal)
          :reader buffers-basket-roots
          :documentation "The root found for each directory that a file is
in, or :NONE, so that the disk is looked at once for each.")
   (contexts :initarg :contexts :initform nil
             :reader buffers-basket-contexts
             :documentation "The basket of the contexts, or NIL.")
   (member-watchers :initform '() :accessor buffers-basket-member-watchers
                    :documentation "The functions to call when the groups
are others, which they never are, since there are three."))
  (:default-initargs :title "Buffer List")
  (:documentation "The open buffers, in a section for the general ones, one
for the projects that have something open, and one for the contexts. It is
made again whenever the buffers change."))

(defun watch-members (basket function)
  "Have FUNCTION, with no arguments, called whenever the groups of the
buffers basket BASKET are others than they were, and not when only their
buffers change."
  (push function (buffers-basket-member-watchers basket))
  basket)

(defun buffer-place (buffer)
  "Return the file or the directory that BUFFER is of, or NIL when it is
of none."
  (typecase buffer
    (directory-buffer (directory-location buffer))
    (t (and (eq (buffer-kind buffer) :text) (text-buffer-path buffer)))))

(defun buffer-project-root (basket buffer)
  "Return the root of the project that BUFFER belongs to, a directory, or
NIL when it belongs to none. Only a text that is a file, or a directory,
does: to the open project when it is under it, else to the pinned project
that holds it, else to the project that holds it."
  (let ((path (buffer-place buffer)))
    (when path
      (let* ((current (funcall (buffers-basket-root-function basket)))
             (pinned (find-if (lambda (root) (path-under-p path root))
                              (sort (copy-list (pinned-projects)) #'>
                                    :key #'length))))
        (cond
          ((and current (path-under-p path current))
           current)
          (pinned pinned)
          (t
           (let* ((cache (buffers-basket-roots basket))
                  (directory (if (typep buffer 'directory-buffer)
                                 path
                                 (directory-namestring path)))
                  (found (gethash directory cache)))
             (unless found
               (setf found (or (ignore-errors (project-root path)) :none)
                     (gethash directory cache) found))
             (and (not (eq found :none)) found))))))))

(defun sync-groups (basket)
  "Work out what the groups of BASKET hold again from the buffers: the
general ones, those of each project, the open one first, then the pinned
ones, which are there with no buffers too, and the others in the order they
were, and those of each context."
  (let ((general '())
        (projects '())
        (current (funcall (buffers-basket-root-function basket)))
        (known (mapcar #'car (buffers-basket-projects basket)))
        (pinned (pinned-projects))
        (contexts (and (buffers-basket-contexts basket)
                       (contexts-list (buffers-basket-contexts basket))))
        (listed (recent-buffers (listed-buffers))))
    (dolist (buffer listed)
      (let ((root (buffer-project-root basket buffer)))
        (if root
            (let ((entry (assoc root projects :test #'equal)))
              (if entry
                  (push buffer (cdr entry))
                  (push (list root buffer) projects)))
            (push buffer general))))
    ;; The pinned projects are all there, with or without buffers.
    (dolist (root pinned)
      (unless (assoc root projects :test #'equal)
        (push (list root) projects)))
    (flet ((position-of (entry)
             (let ((pin (position (car entry) pinned :test #'equal)))
               (if pin
                   pin
                   (+ (length pinned)
                      (or (position (car entry) known :test #'equal)
                          (length known)))))))
      (setf projects (stable-sort
                      (mapcar (lambda (entry)
                                (cons (car entry) (reverse (cdr entry))))
                              (nreverse projects))
                      #'<
                      :key (lambda (entry)
                             (if (equal (car entry) current)
                                 -1
                                 (position-of entry))))))
    (setf (buffers-basket-general basket) (nreverse general)
          (buffers-basket-projects basket) projects
          (buffers-basket-context-buffers basket)
          (mapcar (lambda (context)
                    (cons (context-name context)
                          (remove-if-not
                           (lambda (buffer)
                             (let ((place (buffer-place buffer)))
                               (and place (context-owns-p context place))))
                           listed)))
                  contexts))
    (basket-members basket)))

(defun make-buffer-groups (basket)
  "Return the three sections of BASKET: general, projects and contexts."
  (mapcar (lambda (kind title)
            (make-instance 'buffer-group :kind kind :owner basket
                                         :title title))
          '(:general :projects :contexts)
          '("General" "Projects" "Contexts")))

(defmethod initialize-instance :after ((basket buffers-basket) &key)
  (setf (basket-members basket) (make-buffer-groups basket))
  (sync-groups basket)
  (when (buffers-basket-contexts basket)
    (watch-basket (buffers-basket-contexts basket)
                  (lambda ()
                    (sync-groups basket)
                    (notify-basket basket))))
  (watch-pins (lambda ()
                (sync-groups basket)
                (notify-basket basket)))
  (watch-buffers (lambda ()
                   (sync-groups basket)
                   (notify-basket basket))))

(defmethod basket-refresh ((basket buffers-basket))
  (clrhash (buffers-basket-roots basket))
  (sync-groups basket)
  (notify-basket basket))

(defgeneric buffer-group-buffers (group)
  (:documentation "Return the buffers that GROUP, a section of the list of
buffers or a project or a context in it, shows, the one viewed last first.")
  (:method ((group buffer-group))
    (let ((owner (buffer-group-owner group)))
      (ecase (buffer-group-kind group)
        (:general (buffers-basket-general owner))
        (:projects (remove-duplicates
                    (loop :for (nil . buffers)
                            :in (buffers-basket-projects owner)
                          :append buffers)
                    :from-end t))
        (:contexts (remove-duplicates
                    (loop :for (nil . buffers)
                            :in (buffers-basket-context-buffers owner)
                          :append buffers)
                    :from-end t)))))
  (:method ((group buffer-subsection))
    (buffer-subsection-buffers group)))

(defmethod item-key ((item scoped-buffer-item))
  (format nil "~A:~A" (scoped-buffer-item-scope item)
          (buffer-name (buffer-item-buffer item))))

(defun make-buffer-item (buffer &optional scope)
  "Return the item for BUFFER, under the project or context SCOPE when it
is given."
  (apply #'make-instance (if scope 'scoped-buffer-item 'buffer-item)
         :buffer buffer
         :name (buffer-display-name buffer)
         :path (buffer-name buffer)
         :icon "yogi-file-symbolic"
         (and scope (list :scope scope))))

(defun buffer-subsections (group)
  "Return the subsections of GROUP, a section of projects or of contexts,
one for each project that has a buffer, and for each context."
  (let* ((owner (buffer-group-owner group))
         (projects (eq (buffer-group-kind group) :projects)))
    (mapcar (lambda (entry)
              (let ((scope (format nil "~A:~A" (if projects "project"
                                                   "context")
                                   (car entry))))
                (make-instance
                 'buffer-subsection
                 :name (if projects
                           (project-name (car entry))
                           (car entry))
                 :path (car entry)
                 :owner owner
                 :kind (if projects :project :context)
                 :key (car entry)
                 :buffers (cdr entry)
                 :members (mapcar (lambda (buffer)
                                    (make-buffer-item buffer scope))
                                  (cdr entry)))))
            (if projects
                (buffers-basket-projects owner)
                (buffers-basket-context-buffers owner)))))

(defmethod basket-items ((group buffer-group))
  (if (eq (buffer-group-kind group) :general)
      (mapcar #'make-buffer-item (buffer-group-buffers group))
      (buffer-subsections group)))

(defmethod basket-note ((group buffer-group))
  (case (buffer-group-kind group)
    (:general nil)
    (t (basket-title group))))

(defmethod item-key ((item buffer-subsection))
  (format nil "~(~A~):~A" (buffer-subsection-kind item)
          (buffer-subsection-key item)))

(defmethod item-active-p ((item buffer-subsection))
  (let ((owner (buffer-subsection-owner item)))
    (ecase (buffer-subsection-kind item)
      (:project (equal (buffer-subsection-key item)
                       (funcall (buffers-basket-root-function owner))))
      (:context (let ((contexts (buffers-basket-contexts owner)))
                  (and contexts
                       (let ((active (active-context contexts)))
                         (and active
                              (equal (context-name active)
                                     (buffer-subsection-key item))))))))))

(defmethod item-open-p ((item buffer-subsection))
  (or (eq (buffer-subsection-kind item) :project)
      (item-active-p item)))

(defmethod item-buttons ((item buffer-subsection))
  `(("window-close-symbolic" "Close Buffers" (:close-buffers ,item))))

(defun default-buffer-p (buffer)
  "True when BUFFER is one that is there from the start and is not one the
user opened: the directory, the messages, the splash, the scribe and the
scratch."
  (or (member (buffer-kind buffer) '(:directory :messages :splash :scribe))
      (and (eq (buffer-kind buffer) :text)
           (null (text-buffer-path buffer))
           (string= (buffer-name buffer) "*scratch*"))))

(defmethod basket-badge ((group buffer-group))
  "The number of the general buffers, drawn blue when some of them are not
the ones that are there from the start, and the number of the projects,
always drawn blue; the contexts count in their subsections."
  (case (buffer-group-kind group)
    (:general
     (let ((buffers (buffer-group-buffers group)))
       (values (length buffers)
               (and (notevery #'default-buffer-p buffers) t))))
    (:projects
     (values (length (buffers-basket-projects (buffer-group-owner group)))
             t))))

(defmethod basket-actions ((group buffer-group))
  `(("yogi-refresh-symbolic" "Refresh" (:basket :refresh))
    ("yogi-more-symbolic" "More Actions..."
     (:menu (("Close Buffers" (:close-buffers ,group)))))))

(defmethod basket-act ((group buffer-group) key &rest arguments)
  (case key
    (:refresh (basket-refresh (buffer-group-owner group)))
    (:unpin (let ((item (first arguments)))
              (when (and (typep item 'buffer-subsection)
                         (eq (buffer-subsection-kind item) :project))
                (unpin-project (buffer-subsection-key item)))))))

(defmethod item-operation ((item buffer-subsection) operation)
  "The keys of the sidebar on a project: to open it, and to take it off the
pinned ones when it is pinned."
  (when (eq (buffer-subsection-kind item) :project)
    (case operation
      (:current (list :pinned-project (buffer-subsection-key item)))
      (:discard (and (project-pinned-p (buffer-subsection-key item))
                     (list :basket :unpin))))))


;;; Extensions

(defclass extension-item (item)
  ((extension :initarg :extension :reader extension-item-extension))
  (:documentation "An extension, in a list of them: its title, a line
under it that says what it is or why it is not on, and the buttons that
switch it on or off, fetch it or remove it."))

(defun make-extension-item (extension)
  "Return the item that stands for EXTENSION."
  (make-instance 'extension-item
                 :extension extension
                 :name (or (extension-title extension)
                           (string-capitalize
                            (string-downcase
                             (symbol-name (extension-name extension)))))
                 :path (string-downcase
                        (symbol-name (extension-name extension)))
                 :icon "yogi-extensions-symbolic"))

(defmethod item-action ((item extension-item))
  "Show the readme of the extension, as a page, for it shows what the
extension is and does, or select it when it has none."
  (let ((file (ignore-errors
               (extension-readme-file (extension-item-extension item)))))
    (if file
        (list :read file)
        (list :basket :select))))

(defmethod item-detail ((item extension-item))
  (let* ((extension (extension-item-extension item))
         (version (extension-version extension))
         (text (case (extension-status extension)
                 (:enabled (if (extension-core-p extension)
                               "Comes with yogi"
                               "Installed"))
                 (:disabled "Disabled")
                 (:available "Not switched on yet")
                 (:missing "Not installed")
                 (:failed (or (extension-problem extension) "Failed")))))
    (format nil "~@[~A, ~]~A" version text)))

(defmethod item-buttons ((item extension-item))
  (let* ((extension (extension-item-extension item))
         (status (extension-status extension)))
    (append
     (case status
       (:enabled
        (list (list "media-playback-pause-symbolic" "Disable"
                    (list :basket :disable))))
       (:missing
        (list (list "folder-download-symbolic" "Install"
                    (list :basket :install))))
       (t
        (list (list "media-playback-start-symbolic" "Enable"
                    (list :basket :enable)))))
     (unless (extension-core-p extension)
       (list (list "user-trash-symbolic" "Uninstall"
                   (list :basket :uninstall)))))))

(defclass extension-section (basket)
  ((enabled :initarg :enabled :reader extension-section-enabled-p))
  (:documentation "The extensions that are on, or all of the others, as
one section of the extensions basket."))

(defmethod basket-items ((section extension-section))
  (loop :for name :in (extension-names)
        :for extension := (find-extension name)
        :when (eq (and (eq (extension-status extension) :enabled) t)
                  (and (extension-section-enabled-p section) t))
          :collect (make-extension-item extension)))

(defclass extensions-basket (nested-basket)
  ()
  (:default-initargs
   :title "Extensions"
   :members (list (make-instance 'extension-section :title "Extensions"
                                                    :enabled t)
                  (make-instance 'extension-section :title "Disabled"
                                                    :enabled nil)))
  (:documentation "The extensions of yogi, in two sections: the ones that
are on, and the others, with a button on each to switch it on or off, and
to fetch or remove it unless it comes with yogi. With no extension at
all there is one section, which says so."))

(defmethod initialize-instance :after ((basket extensions-basket) &key)
  (watch-extensions (lambda ()
                      (dolist (section (basket-members basket))
                        (notify-basket section))
                      (notify-basket basket))))

(defmethod basket-badge ((section extension-section))
  "The number of extensions in the section, which is of the active kind,
and so is drawn blue, for the ones that are on, and gray for the others."
  (values (length (basket-items section))
          (and (extension-section-enabled-p section) t)))

(defmethod basket-open-p ((section extension-section))
  "The extensions that are on are shown; the others are shut until the
user opens them."
  (extension-section-enabled-p section))

(defun act-on-extension (key item)
  "Do what the action KEY, one of :ENABLE, :DISABLE, :INSTALL and
:UNINSTALL, says to the extension that ITEM stands for."
  (when (typep item 'extension-item)
    (let ((name (extension-name (extension-item-extension item))))
      (case key
        (:enable (enable-extension name))
        (:disable (disable-extension name))
        (:install (install-extension name))
        (:uninstall (uninstall-extension name))))))

(defmethod basket-act ((basket extensions-basket) key &rest arguments)
  (act-on-extension key (first arguments)))

(defmethod basket-act ((section extension-section) key &rest arguments)
  (act-on-extension key (first arguments)))


;;; The rail

(defstruct (rail-entry (:copier nil))
  "A view of the rail: its NAME, which the sidebar calls it by, its ICON,
its TITLE, for the tooltip, and the BASKET that it shows."
  (name "" :type string :read-only t)
  (icon "" :type string :read-only t)
  (title "" :type string :read-only t)
  (basket nil :read-only t))

(defun insert-before (member members new)
  "Return the list MEMBERS with NEW put in before MEMBER, or at the end
when MEMBER is not in it."
  (let ((place (position member members)))
    (if place
        (append (subseq members 0 place) (list new) (nthcdr place members))
        (append members (list new)))))

(defun make-rail-entries (places &key directory-function)
  "Return the views of the rail of one window, from the top down, as
RAIL-ENTRYs: the places, which are the baskets PLACES, nested, a search,
the buffers, Scribe, Yogit and the extensions. DIRECTORY-FUNCTION, a
function with no arguments, tells the search and Yogit what directory the
active pane is in when Scribe has no root."
  (let* ((scribe (make-instance 'scribe-basket))
         (contexts (find-if (lambda (basket) (typep basket 'contexts))
                            places))
         (buffers (make-instance 'buffers-basket
                                 :root-function
                                 (lambda () (scribe-basket-root scribe))
                                 :contexts contexts)))
   (watch-basket scribe (lambda ()
                          (sync-groups buffers)
                          (notify-basket buffers)))
   (flet ((entry (name icon title basket)
           (make-rail-entry :name name :icon icon :title title
                            :basket basket)))
    (list (entry "places" "yogi-folder-symbolic" "Dired"
                 (make-instance
                  'places-basket :title "Dired"
                                 :members
                                 (insert-before
                                  contexts places
                                  (make-instance
                                   'entry-files-basket
                                   :entry "places"
                                   :root-function
                                   (lambda ()
                                     (scribe-basket-root scribe))))))
          (entry "search" "yogi-search-symbolic" "Search"
                 (make-instance 'search-basket
                                :root-function
                                (lambda () (scribe-basket-root scribe))
                                :directory-function directory-function))
          (entry "buffers" "yogi-buffers-symbolic" "Buffers"
                 buffers)
          (entry "scribe" "yogi-lambda-symbolic" "Scribe" scribe)
          (entry "yogit" "yogi-branch-symbolic" "Yogit (Source Control)"
                 (make-instance
                  'yogit-basket
                  :directory-function
                  (lambda ()
                    (or (scribe-basket-root scribe)
                        (and directory-function
                             (funcall directory-function))))))
          (entry "extensions" "yogi-extensions-symbolic" "Extensions"
                 (make-instance 'extensions-basket))))))

(defun find-rail-basket (entries name)
  "Return the basket of the view called NAME in ENTRIES, or NIL."
  (let ((entry (find name entries :key #'rail-entry-name :test #'string=)))
    (and entry (rail-entry-basket entry))))
