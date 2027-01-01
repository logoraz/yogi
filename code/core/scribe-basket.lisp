(defpackage :yogi/core/scribe-basket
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
                #:basket-open-p
                #:basket-opened
                #:basket-pending
                #:basket-shape
                #:basket-title
                #:basket-toggled
                #:directory-p
                #:basket-set-open
                #:item
                #:item-children
                #:item-name
                #:item-directory-p
                #:item-detail
                #:item-path
                #:item-peek
                #:make-command-item
                #:make-file-item
                #:make-subsection
                #:notify-basket
                #:project-name
                #:watch-basket)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-entries
                #:buffer-kind
                #:buffer-name
                #:rename-buffer-paths
                #:text-buffer-path
                #:watch-buffers)
  (:import-from :yogi/core/custom
                #:setting)
  (:import-from :yogi/core/projects
                #:watch-pins
                #:pinned-projects
                #:unpin-project
                #:project-pin-item
                #:pin-items)
  (:import-from :yogi/core/buffers-basket
                #:buffer-item)
  (:export #:scribe-basket-root
           #:scribe-basket-show-hidden-p
           #:toggle-scribe-hidden
           #:scribe-basket-start
           #:file-buffer-item
           #:file-folder
           #:entry-files
           #:entry-files-basket
           #:scribe-scope
           #:sink-shut-subsections
           #:start-files
           #:start-basket
           #:start-basket-scribe
           #:scribe-basket
           #:scribe-watched-directories
           #:set-project-root
           #:recent-projects
           #:restore-project-root
           #:rename-project-entry
           #:create-project-entry)
  (:documentation "Scribe, the tree of the files under the root of a
project, with the ways to begin and the files that are open, which is found
from the first file that is opened, as the nearest directory above it with a
marker of a project."))

(in-package :yogi/core/scribe-basket)


;;; Code:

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

(defun scribe-scope (root)
  "Return the name that the buffers opened while the project at ROOT was
open in Scribe are noted under, or the name of the view when there is no
project."
  (if root
      (format nil "scribe/~A" root)
      "scribe"))

(defun start-files (basket)
  "Return the open buffers of files that the project of the Scribe of
BASKET, the basket of the ways to begin, showed: those opened while it was
the project, and all of them when there is none."
  (let ((scribe (start-basket-scribe basket)))
    (entry-files (scribe-scope (and scribe (scribe-basket-root scribe))))))

(defun refresh-start-files (basket)
  "Tell those who watch BASKET, the basket of the ways to begin, when the
files it lists are others than they were, which is not so when a file is
only viewed."
  (let ((files (start-files basket)))
    (unless (equal files (start-basket-seen basket))
      (setf (start-basket-seen basket) files)
      (notify-basket basket))))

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

(defun sink-shut-subsections (basket subsections shut-names)
  "Return SUBSECTIONS, the subsections of BASKET, in the order they are
drawn, and the names of those that are shut as the second value, for the
next time. A subsection that is shut goes under those that are open, and
the one that was shut last goes at the very bottom. SHUT-NAMES are the
names of the ones that were shut, in the order they were shut in."
  (let* ((shut (remove-if (lambda (item) (basket-item-open-p basket item))
                          subsections))
         (names (append
                 (remove-if-not (lambda (name)
                                  (find name shut :key #'item-name
                                                  :test #'string=))
                                shut-names)
                 (mapcar #'item-name
                         (remove-if (lambda (item)
                                      (member (item-name item) shut-names
                                              :test #'string=))
                                    shut)))))
    (values (append (remove-if-not
                     (lambda (item) (basket-item-open-p basket item))
                     subsections)
                    (mapcar (lambda (name)
                              (find name shut :key #'item-name
                                              :test #'string=))
                            names))
            names)))

(defmethod basket-items ((basket start-basket))
  (let* ((files (start-files basket))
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
    (multiple-value-bind (ordered shut)
        (sink-shut-subsections basket subsections (start-basket-shut basket))
      (setf (start-basket-shut basket) shut)
      ordered)))

(defmethod basket-shape ((basket start-basket))
  :tree)

(defmethod initialize-instance :after ((basket start-basket) &key)
  (setf (start-basket-seen basket) (start-files basket))
  (watch-pins (lambda () (notify-basket basket)))
  (watch-buffers (lambda () (refresh-start-files basket))))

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
   (show-hidden :initform t :accessor scribe-basket-show-hidden-p
                :documentation "True when the entries whose names start
with a dot are in the tree, as they are by default.")
   (start :reader scribe-basket-start))
  (:default-initargs :title "Scribe")
  (:documentation "Scribe: the files under its root, as a tree whose
directories open and shut, with the files whose names start with a dot,
except .git, unless they are turned off. With no root it has nothing, and
the ways to begin, a section under it, are all there is."))

(defun toggle-scribe-hidden (basket)
  "List the entries that start with a dot in the tree of BASKET if they
were left out, and leave them out if they were listed. Tell those who
watch it. Return BASKET."
  (setf (scribe-basket-show-hidden-p basket)
        (not (scribe-basket-show-hidden-p basket)))
  (notify-basket basket)
  basket)

(defmethod initialize-instance :after ((basket scribe-basket) &key)
  (setf (slot-value basket 'start)
        (make-instance 'start-basket :scribe basket))
  (watch-basket (scribe-basket-start basket)
                (lambda () (notify-basket basket)))
  ;; Another project lists other files.
  (watch-basket basket
                (lambda () (refresh-start-files (scribe-basket-start basket))))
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
      (item-children
       (make-file-item root :directory-p t
                            :show-hidden
                            (scribe-basket-show-hidden-p basket)
                            :omit '(".git"))))))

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
