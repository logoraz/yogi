(defpackage :yogi/base/files
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/paths
                #:hidden-name-p
                #:join-path
                #:resolve-path)
  (:export #:entry
           #:make-entry
           #:entry-name
           #:entry-path
           #:entry-kind
           #:entry-size
           #:entry-mtime
           #:entry-link-p
           #:entry-directory-p
           #:entry-hidden-p
           #:unreadable-directory
           #:unreadable-directory-path
           #:unreadable-directory-reason
           #:complete-path
           #:free-space
           #:list-directory
           #:sort-entries)
  (:documentation "What a directory holds, as plain data with no GTK in
sight, in the order a file manager shows it."))

(in-package :yogi/base/files)


;;; Code:

(defconstant +unix-epoch+ 2208988800
  "The universal time of 1970-01-01 00:00:00 UTC, when Unix time starts.")

(defstruct (entry (:copier nil))
  "One thing in a directory. PATH is its absolute name and NAME the last
part of PATH. KIND is :DIRECTORY, :FILE or :OTHER, the last for sockets,
devices and broken links. A link to a directory is a :DIRECTORY whose
LINK-P is true. SIZE is in bytes and MTIME is a universal time."
  (name "" :type string :read-only t)
  (path "" :type string :read-only t)
  (kind :file :type (member :directory :file :other) :read-only t)
  (size 0 :type (integer 0) :read-only t)
  (mtime 0 :type (integer 0) :read-only t)
  (link-p nil :read-only t))

(define-condition unreadable-directory (error)
  ((path :initarg :path :reader unreadable-directory-path
         :documentation "The directory that could not be read.")
   (reason :initarg :reason :reader unreadable-directory-reason
           :documentation "Why, as the system words it."))
  (:report (lambda (condition stream)
             (format stream "Cannot read ~A: ~A"
                     (unreadable-directory-path condition)
                     (unreadable-directory-reason condition))))
  (:documentation "A directory could not be listed: it is missing, it is
not a directory, or the user may not look into it."))

(defun entry-directory-p (entry)
  "True when ENTRY is a directory, or a link to one."
  (eq (entry-kind entry) :directory))

(defun entry-hidden-p (entry)
  "True when ENTRY is a hidden one, which is to say its name starts with
a dot."
  (hidden-name-p (entry-name entry)))


;;; Completion

(defun directory-matches (directory prefix)
  "Return the names of the directories in DIRECTORY that start with
PREFIX, sorted. Hidden ones count only when PREFIX starts with a dot.
Nothing matches in a directory that cannot be read."
  (let ((show-hidden (hidden-name-p prefix)))
    (sort (loop :for name :in (ignore-errors (directory-names directory))
                :for entry := (and (or show-hidden (not (hidden-name-p name)))
                                   (>= (length name) (length prefix))
                                   (string= prefix name
                                            :end2 (length prefix))
                                   (stat-entry directory name))
                :when (and entry (entry-directory-p entry))
                  :collect name)
          #'string<)))

(defun common-prefix (names)
  "Return the longest string that every one of NAMES starts with."
  (reduce (lambda (a b) (subseq a 0 (or (mismatch a b) (length a))))
          names))

(defun complete-path (text base)
  "Complete the location TEXT, as a Tab does in a location bar, and
return the new text and the names of the directories that matched.
A relative TEXT is taken from the directory BASE. The text grows to what
all the matches share, and when there is one match it ends in a slash.
TEXT is returned as it is when nothing matches."
  (let* ((slash (position #\/ text :from-end t))
         (head (if slash (subseq text 0 (1+ slash)) ""))
         (prefix (if slash (subseq text (1+ slash)) text))
         (directory (resolve-path head base))
         (matches (directory-matches directory prefix)))
    (cond ((null matches) (values text '()))
          ((rest matches)
           (values (concatenate 'string head (common-prefix matches))
                   matches))
          (t (values (concatenate 'string head (first matches) "/")
                     matches)))))


;;; Listing

(defun stat-entry (directory name)
  "Return the ENTRY for NAME in DIRECTORY, or NIL when it cannot be
looked at, for instance because it was removed since the listing began.
A link counts as what it points to; a link that points nowhere is :OTHER."
  (let ((path (join-path directory name)))
    (handler-case
        (let* ((own (psx:lstat path))
               (link-p (psx:s-islnk (psx:stat-mode own)))
               (target (if link-p (ignore-errors (psx:stat path)) own))
               (info (or target own))
               (mode (psx:stat-mode info)))
          (make-entry :name name
                      :path path
                      :kind (cond ((null target) :other)
                                  ((psx:s-isdir mode) :directory)
                                  ((psx:s-isreg mode) :file)
                                  (t :other))
                      :size (max 0 (psx:stat-size info))
                      :mtime (max 0 (+ +unix-epoch+ (psx:stat-mtime info)))
                      :link-p link-p))
      (psx:syscall-error () nil))))

(defun directory-names (path)
  "Return the names held by the directory PATH, in no set order and
without . and .. in them. A name that cannot be decoded is left out.
Signal UNREADABLE-DIRECTORY when PATH cannot be read."
  (let ((dir (handler-case (psx:opendir path)
               (psx:syscall-error (condition)
                 (error 'unreadable-directory
                        :path path
                        :reason (sb-int:strerror
                                 (psx:syscall-errno condition)))))))
    (unwind-protect
         (loop :with names := '()
               :for dirent := (psx:readdir dir)
               :until (sb-alien:null-alien dirent)
               :do (let ((name (ignore-errors (psx:dirent-name dirent))))
                     (when (and name (not (member name '("." "..")
                                                  :test #'string=)))
                       (push name names)))
               :finally (return (nreverse names)))
      (psx:closedir dir))))

(defun entry< (a b)
  "True when the entry A shows before the entry B: directories first,
then by name without regard to case, then by name as written."
  (let ((a-dir (entry-directory-p a))
        (b-dir (entry-directory-p b))
        (a-name (entry-name a))
        (b-name (entry-name b)))
    (cond ((not (eq a-dir b-dir)) a-dir)
          ((string-lessp a-name b-name) t)
          ((string-lessp b-name a-name) nil)
          (t (and (string< a-name b-name) t)))))

(defun sort-entries (entries)
  "Return a sorted copy of the list ENTRIES, in the order a file manager
shows them: directories first, then names without regard to case."
  (stable-sort (copy-list entries) #'entry<))

(defun list-directory (path &key show-hidden)
  "Return the entries of the directory PATH, sorted as SORT-ENTRIES does.
Entries whose names start with a dot are left out unless SHOW-HIDDEN is
true. Signal UNREADABLE-DIRECTORY when PATH cannot be read."
  (sort-entries
   (loop :for name :in (directory-names path)
         :for entry := (and (or show-hidden (not (hidden-name-p name)))
                            (stat-entry path name))
         :when entry
           :collect entry)))

(defun free-space (path)
  "Return the number of bytes that are free for the user on the file
system that holds PATH, or NIL when that cannot be told, as when PATH is
not there or the program df is not."
  (ignore-errors
   (let* ((text (uiop:run-program
                 (list "df" "-B1" "--output=avail" "--" path)
                 :output :string :error-output nil))
          (line (second (uiop:split-string
                         text :separator '(#\Newline)))))
     (parse-integer (string-trim " " line)))))
