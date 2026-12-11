(defpackage :yogi/base/basket
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/paths
                #:config-directory
                #:data-directory
                #:home-directory
                #:join-path
                #:normalize-path
                #:parent-directory)
  (:import-from :yogi/base/operations
                #:trash-directory)
  (:export #:item
           #:make-item
           #:item-name
           #:item-path
           #:item-icon
           #:basket
           #:favorites
           #:shelf
           #:drives
           #:basket-title
           #:basket-items
           #:basket-editable-p
           #:basket-ejectable-p
           #:shelf-file
           #:shelf-add
           #:shelf-remove
           #:shelf-member-p
           #:shelf-file-name
           #:save-shelf
           #:load-shelf
           #:default-baskets
           #:parse-user-dirs
           #:parse-mountinfo)
  (:documentation "Places to go to that the user does not have to type:
the ones that are always there, the ones the user keeps and the drives
that are plugged in.

Each sort of place is a basket. A basket knows its title and lists its
items, a name and a path each, and what it lists is up to the generic
BASKET-ITEMS. Define a class and a method to add a sort of basket.

FAVORITES lists the home directory and the folders of the desktop, and
DRIVES what is mounted where a desktop puts drives. Both are asked
again each time, so they are never out of date. A SHELF holds what the
user put there. It is saved in the data directory at each change."))

(in-package :yogi/base/basket)


;;; Code:

(defstruct (item (:copier nil))
  "One place in a basket: the NAME to show, the PATH of the directory and
the ICON, the name of an icon in the icon theme."
  (name "" :type string :read-only t)
  (path "/" :type string :read-only t)
  (icon "folder-symbolic" :type string :read-only t))

(defclass basket ()
  ((title :initarg :title :reader basket-title
          :documentation "The heading to show over the items."))
  (:documentation "A list of places to go to."))

(defgeneric basket-items (basket)
  (:documentation "Return the items of BASKET, as a list, in the order to
show them. A basket that works its items out does it each time."))

(defgeneric basket-editable-p (basket)
  (:documentation "True when the user may add items to BASKET and remove
them. Most baskets list what is there, and say no.")
  (:method ((basket basket))
    nil))

(defgeneric basket-ejectable-p (basket)
  (:documentation "True when the places in BASKET are drives that the
user may unmount. Most baskets say no.")
  (:method ((basket basket))
    nil))

(defun directory-exists-p (path)
  "True when PATH names a directory, or a link to one."
  (let ((stat (ignore-errors (psx:stat path))))
    (and stat (psx:s-isdir (psx:stat-mode stat)))))

(defun base-name (path)
  "Return the last part of PATH, or / for the root."
  (let ((slash (position #\/ path :from-end t)))
    (if (and slash (< (1+ slash) (length path)))
        (subseq path (1+ slash))
        path)))

(defun read-text (file)
  "Return the text of FILE, or NIL when it cannot be read."
  (ignore-errors
   (with-open-file (in (sb-ext:parse-native-namestring file)
                       :external-format :utf-8)
     (with-output-to-string (out)
       (loop :for line := (read-line in nil)
             :while line
             :do (write-line line out))))))


;;; Favorites

(defclass favorites (basket) ()
  (:default-initargs :title "Favorites")
  (:documentation "The home directory, the folders of the desktop and the
trash, once there is one."))

(defparameter *user-folders*
  '(("XDG_DOCUMENTS_DIR" "Documents" "folder-documents-symbolic")
    ("XDG_DOWNLOAD_DIR" "Downloads" "folder-download-symbolic")
    ("XDG_MUSIC_DIR" "Music" "folder-music-symbolic")
    ("XDG_PICTURES_DIR" "Pictures" "folder-pictures-symbolic")
    ("XDG_VIDEOS_DIR" "Videos" "folder-videos-symbolic"))
  "The folders of the desktop that are listed, as the name the desktop
gives each in user-dirs.dirs, the name it has unless set otherwise, and
its icon.")

(defun parse-user-dirs (text home)
  "Return what TEXT, the content of a user-dirs.dirs file, sets, as a list
of (NAME . PATH) pairs. A $HOME at the start of a value stands for HOME."
  (let ((pairs '()))
    (with-input-from-string (in text)
      (loop :for line := (read-line in nil)
            :while line
            :do (let* ((line (string-trim '(#\space #\tab) line))
                       (equals (position #\= line)))
                  (when (and equals (char/= (char line 0) #\#))
                    (let ((value (string-trim "\"" (subseq line (1+ equals))))
                          (prefix "$HOME"))
                      (push (cons (subseq line 0 equals)
                                  (if (eql 0 (search prefix value))
                                      (concatenate 'string home
                                                   (subseq value
                                                           (length prefix)))
                                      value))
                            pairs))))))
    (nreverse pairs)))

(defun user-dirs ()
  "Return the folders of the desktop that the user has set, as (NAME .
PATH) pairs, or NIL when there is no user-dirs.dirs file."
  (let ((text (read-text (join-path (parent-directory (config-directory))
                                    "user-dirs.dirs"))))
    (and text (parse-user-dirs text (home-directory)))))

(defmethod basket-items ((basket favorites))
  (let* ((home (home-directory))
         (set (user-dirs))
         (items (list (make-item :name "Home" :path home
                                 :icon "user-home-symbolic"))))
    (loop :for (key name icon) :in *user-folders*
          :for set-path := (cdr (assoc key set :test #'string=))
          :for path := (normalize-path (or set-path (join-path home name)))
          :when (and (string/= path home) (directory-exists-p path))
            :do (push (make-item :name (base-name path) :path path :icon icon)
                      items))
    (let ((trash (join-path (trash-directory) "files")))
      (when (directory-exists-p trash)
        (push (make-item :name "Trash" :path trash
                         :icon "user-trash-symbolic")
              items)))
    (nreverse items)))


;;; Drives

(defclass drives (basket)
  ((source :initarg :source :reader drives-source
           :documentation "The file that lists what is mounted."))
  (:default-initargs :title "Drives"
                     :source "/proc/self/mountinfo")
  (:documentation "What is mounted where a desktop puts drives."))

(defparameter *drive-places* '("/run/media/" "/media/" "/mnt/")
  "The directories that drives are mounted under, which is where udiskie
and the desktops put them.")

(defun unescape-mount (text)
  "Return TEXT with the octal escapes the kernel writes, such as \\040 for
a space, turned back into characters."
  (with-output-to-string (out)
    (loop :with i := 0
          :while (< i (length text))
          :do (let ((c (char text i)))
                (if (and (char= c #\\)
                         (<= (+ i 4) (length text))
                         (every (lambda (d) (digit-char-p d 8))
                                (subseq text (1+ i) (+ i 4))))
                    (progn (write-char
                            (code-char (parse-integer text :start (1+ i)
                                                           :end (+ i 4)
                                                           :radix 8))
                            out)
                           (incf i 4))
                    (progn (write-char c out)
                           (incf i)))))))

(defun parse-mountinfo (text)
  "Return the places that TEXT, in the form of /proc/self/mountinfo, says
are mounted and are under a place for drives, in the order listed."
  (let ((places '()))
    (with-input-from-string (in text)
      (loop :for line := (read-line in nil)
            :while line
            :do (let* ((fields (loop :with start := 0
                                     :for end := (position #\space line
                                                           :start start)
                                     :collect (subseq line start end)
                                     :while end
                                     :do (setf start (1+ end))))
                       (place (and (> (length fields) 4)
                                   (unescape-mount (nth 4 fields)))))
                  (when (and place
                             (some (lambda (prefix)
                                     (and (> (length place) (length prefix))
                                          (string= prefix place
                                                   :end2 (length prefix))))
                                   *drive-places*))
                    (pushnew place places :test #'string=)))))
    (nreverse places)))

(defmethod basket-ejectable-p ((basket drives))
  t)

(defmethod basket-items ((basket drives))
  (mapcar (lambda (place)
            (make-item :name (base-name place) :path place
                       :icon "drive-removable-media-symbolic"))
          (parse-mountinfo (or (read-text (drives-source basket)) ""))))


;;; Shelf

(defclass shelf (basket)
  ((file :initarg :file :initform nil :reader shelf-file
         :documentation "Where the items are saved, or NIL to keep them
in memory only.")
   (items :initform '() :accessor shelf-items))
  (:default-initargs :title "Bookmarks")
  (:documentation "The places the user keeps. The items are saved each
time one is added or removed."))

(defmethod basket-items ((basket shelf))
  (copy-list (shelf-items basket)))

(defmethod basket-editable-p ((basket shelf))
  t)

(defun shelf-file-name ()
  "Return the name of the file that holds the bookmarks."
  (concatenate 'string (data-directory) "/shelf.sexp"))

(defun shelf-member-p (shelf path)
  "True when the directory PATH is on SHELF."
  (let ((path (normalize-path path)))
    (and (find path (shelf-items shelf) :key #'item-path :test #'string=)
         t)))

(defun save-shelf (shelf)
  "Write the items of SHELF to its file, making the directory if need be.
The old file stays whole until the new one is complete. Nothing is done
for a shelf with no file. Return SHELF."
  (let ((file (shelf-file shelf)))
    (when file
      (let ((part (concatenate 'string file ".part")))
        (ensure-directories-exist (sb-ext:parse-native-namestring file))
        (with-open-file (out (sb-ext:parse-native-namestring part)
                             :direction :output :if-exists :supersede
                             :external-format :utf-8)
          (with-standard-io-syntax
            (setf *print-readably* nil)
            (format out "(:yogi-shelf~% :version 1~% :items~% (")
            (loop :for first := t :then nil
                  :for item :in (shelf-items shelf)
                  :do (unless first
                        (format out "~%  "))
                      (format out "(:name ~S :path ~S)"
                              (item-name item) (item-path item)))
            (format out "))~%")))
        (psx:rename part file))))
  shelf)

(defun make-shelf-item (name path)
  "Return the item for a bookmark of the directory PATH called NAME."
  (make-item :name name :path path :icon "folder-symbolic"))

(defun shelf-add (shelf path &optional name)
  "Put the directory PATH on SHELF, unless it is there, and save the
shelf. The item is called NAME, or by the last part of PATH. Return the
item."
  (let ((path (normalize-path path)))
    (or (find path (shelf-items shelf) :key #'item-path :test #'string=)
        (let ((item (make-shelf-item (or name (base-name path)) path)))
          (setf (shelf-items shelf) (append (shelf-items shelf) (list item)))
          (save-shelf shelf)
          item))))

(defun shelf-remove (shelf path)
  "Take the directory PATH off SHELF, if it is there, and save the shelf.
Return SHELF."
  (let ((path (normalize-path path)))
    (when (shelf-member-p shelf path)
      (setf (shelf-items shelf)
            (remove path (shelf-items shelf)
                    :key #'item-path :test #'string=))
      (save-shelf shelf)))
  shelf)

(defun read-shelf-items (data)
  "Return the items that DATA, as read from a file, describes. Signal an
error if it describes none."
  (unless (and (consp data)
               (eq (first data) :yogi-shelf)
               (eql (getf (rest data) :version) 1))
    (error "Not a shelf."))
  (mapcar (lambda (plist)
            (let ((name (getf plist :name))
                  (path (getf plist :path)))
              (check-type name string)
              (check-type path string)
              (make-shelf-item name path)))
          (getf (rest data) :items)))

(defun load-shelf (file)
  "Return a shelf that keeps its items in FILE and holds what FILE holds.
A file that is missing, or holds no shelf, gives a shelf with no items,
so a bad file never keeps yogi from starting."
  (let ((shelf (make-instance 'shelf :file file)))
    (setf (shelf-items shelf)
          (or (ignore-errors
               (with-open-file (in (sb-ext:parse-native-namestring file)
                                   :external-format :utf-8
                                   :if-does-not-exist nil)
                 (when in
                   (read-shelf-items
                    (with-standard-io-syntax
                      (let ((*read-eval* nil))
                        (read in)))))))
              '()))
    shelf))

(defun default-baskets ()
  "Return the baskets a window starts with, in the order to show them."
  (list (make-instance 'favorites)
        (load-shelf (shelf-file-name))
        (make-instance 'drives)))
