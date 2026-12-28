(defpackage :yogi/core/files
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/core/process
                #:doas-active-p
                #:doas-output
                #:run-doas)
  (:import-from :yogi/core/completion
                #:fuzzy-filter
                #:fuzzy-match)
  (:export #:not-text-file
           #:not-text-file-path
           #:read-text-file
           #:write-text-file
           #:call-with-replacement-file
           #:hidden-name-p
           #:home-directory
           #:abbreviate-home
           #:shorten-path
           #:normalize-path
           #:parent-directory
           #:join-path
           #:resolve-path
           #:path-segments
           #:config-directory
           #:data-directory
           #:state-directory
           #:cache-directory
           #:entry
           #:make-entry
           #:entry-name
           #:entry-path
           #:entry-kind
           #:entry-size
           #:entry-mtime
           #:entry-link-p
           #:entry-directory-p
           #:dot-entry-p
           #:stat-entry
           #:entry-hidden-p
           #:unreadable-directory
           #:unreadable-directory-path
           #:unreadable-directory-reason
           #:complete-path
           #:complete-entry
           #:path-query-p
           #:path-entries
           #:directory-matches
           #:free-space
           #:writable-p
           #:list-directory
           #:sort-entries
           #:entry<
           #:perform
           #:*on-conflict*
           #:transfer-conflicts
           #:base-name
           #:transfer-command
           #:trash-directory
           #:in-trash-p
           #:inside-p
           #:eject-command
           #:eject
           #:hit
           #:hit-path
           #:hit-name
           #:hit-directory-p
           #:hit-score
           #:hit-places
           #:search-files
           #:merge-hits)
  (:documentation "Paths, directory listings, file operations and the search
for files by name.

Paths as text, with no disk access to speak of.

Paths are native name strings, absolute and without a trailing slash.
They are never turned into Lisp pathnames, so a name such as a*b or
x[1] is as good as any other.

What a directory holds, as plain data with no GTK in
sight, in the order a file manager shows it.

What can be done to files: copy them, move them and put
them in the trash or delete them for good.

When doas is on, the programs are run as root, and so these can be done
to what the user may not touch.

PERFORM does one of these to a list of paths, one after the other. It
never writes over anything, and a path that cannot be dealt with is
reported with the reason while the rest go on, so a failure on one file
does not spoil the others.

Copying and moving are done by cp and mv, which know about links,
modes and other disks. Define a method on TRANSFER-COMMAND to add an
operation that is done by a program. The trash is the one the desktop
uses, so what is put there can be taken out by any file manager. What is
deleted from the trash takes its note with it.

Search for files by name, with no GTK in sight.

SEARCH-FILES looks through a directory and everything under it, the
near directories before the far ones, and hands over the files whose
path from the directory matches the query as it goes, so a long search
shows its first finds at once. A match is made as the fuzzy matcher makes
it (see YOGI/CORE/COMPLETION). Links to directories are not followed, so a
search cannot go round in a circle."))

(in-package :yogi/core/files)

;;; Paths

(defun hidden-name-p (name)
  "True when NAME starts with a dot."
  (and (plusp (length name)) (char= (char name 0) #\.)))


;;; Paths

(defun split-path (path)
  "Return the parts of PATH between slashes as a list of strings, leaving
out the empty ones."
  (loop :with start := 0
        :for slash := (position #\/ path :start start)
        :for part := (subseq path start slash)
        :unless (string= part "")
          :collect part
        :while slash
        :do (setf start (1+ slash))))

(defun raw-home ()
  "Return the HOME variable, or / when it is not set."
  (let ((home (psx:getenv "HOME")))
    (if (and home (plusp (length home))) home "/")))

(defun absolute-text (path)
  "Return PATH written from the root, still with any . and .. in it.
A leading ~ stands for the home directory, and a path that does not
start with a slash is taken from the current directory."
  (cond ((and (plusp (length path)) (char= (char path 0) #\/))
         path)
        ((string= path "~")
         (raw-home))
        ((and (> (length path) 1) (string= path "~/" :end1 2))
         (concatenate 'string (raw-home) "/" (subseq path 2)))
        (t
         (concatenate 'string (psx:getcwd) "/" path))))

(defun normalize-path (path)
  "Return PATH as an absolute name with no trailing slash and with no .
or .. parts. The text is resolved as written; no link is followed."
  (let ((parts '()))
    (dolist (part (split-path (absolute-text path)))
      (cond ((string= part "."))
            ((string= part "..") (pop parts))
            (t (push part parts))))
    (if parts
        (format nil "/~{~A~^/~}" (reverse parts))
        "/")))

(defun home-directory ()
  "Return the home directory of the user."
  (normalize-path (raw-home)))

(defun abbreviate-home (path)
  "Return PATH with the home directory written as ~, as in ~/Documents,
and PATH as it is when it is not in the home directory."
  (let* ((home (home-directory))
         (end (length home)))
    (cond ((string= path home) "~")
          ((and (string/= home "/")
                (> (length path) end)
                (string= home path :end2 end)
                (char= (char path end) #\/))
           (concatenate 'string "~" (subseq path end)))
          (t path))))

(defun shorten-path (path limit)
  "Return PATH with the segments that come first cut to their first
character, a dot and its next one for a hidden one, one after the other,
until it is no longer than LIMIT, as ~/D/s/nested-dir is for
~/Documents/some-directory/nested-dir. The last segment, and a leading ~,
are never cut."
  (let* ((root (if (and (plusp (length path)) (char= (char path 0) #\/))
                   "/"
                   ""))
         (segments (loop :with start := (length root)
                         :for end := (position #\/ path :start start)
                         :collect (subseq path start end)
                         :while end
                         :do (setf start (1+ end)))))
    (flet ((joined ()
             (format nil "~A~{~A~^/~}" root segments)))
      (loop :for cell :on segments
            :while (and (cdr cell) (> (length (joined)) limit))
            :do (let ((segment (car cell)))
                  (when (and (> (length segment) 1)
                             (string/= segment "~"))
                    (setf (car cell)
                          (subseq segment
                                  0 (if (char= (char segment 0) #\.)
                                        2
                                        1))))))
      (joined))))

(defun parent-directory (path)
  "Return the directory that holds PATH. The root is its own parent."
  (normalize-path (concatenate 'string path "/..")))

(defun join-path (directory name)
  "Return the name of NAME inside DIRECTORY."
  (if (string= directory "/")
      (concatenate 'string "/" name)
      (concatenate 'string directory "/" name)))

(defun resolve-path (text base)
  "Return the absolute, normalized name that the location TEXT stands
for. A TEXT that starts with a slash or a ~ is taken from there, any
other from the directory BASE."
  (if (and (plusp (length text)) (find (char text 0) "/~"))
      (normalize-path text)
      (normalize-path (join-path base text))))

(defun path-segments (path)
  "Return the way to PATH from the root as a list of (NAME . PATH) pairs,
the root first. For /a/b that is (/ . /), (a . /a) and (b . /a/b)."
  (let ((current "/"))
    (cons (cons "/" "/")
          (loop :for part :in (split-path (normalize-path path))
                :do (setf current (join-path current part))
                :collect (cons part current)))))


;;; Where yogi Keeps Its Files

(defun xdg-directory (variable fallback)
  "Return the directory of yogi under the one that the environment
variable VARIABLE names, or under FALLBACK in the home directory when
the variable is not set."
  (let ((base (psx:getenv variable)))
    (format nil "~A/yogi"
            (if (and base (plusp (length base)))
                (string-right-trim "/" base)
                (join-path (home-directory) fallback)))))

(defun config-directory ()
  "Return the directory for settings that are written by hand, which is
under $XDG_CONFIG_HOME, or under ~/.config when that is not set."
  (xdg-directory "XDG_CONFIG_HOME" ".config"))

(defun data-directory ()
  "Return the directory for what yogi saves and cannot make again, which
is under $XDG_DATA_HOME, or under ~/.local/share when that is not set."
  (xdg-directory "XDG_DATA_HOME" ".local/share"))

(defun state-directory ()
  "Return the directory for what yogi remembers about how it was left,
such as the layout of its window, which is under $XDG_STATE_HOME, or
under ~/.local/state when that is not set."
  (xdg-directory "XDG_STATE_HOME" ".local/state"))

(defun cache-directory ()
  "Return the directory for what yogi can make again, which is under
$XDG_CACHE_HOME, or under ~/.cache when that is not set."
  (xdg-directory "XDG_CACHE_HOME" ".cache"))

;;; Files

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

(defun dot-entry-p (entry)
  "True when ENTRY is one of the two that a listing shows for the
directory itself and for the one that holds it, named . and .., which no
file can be named."
  (and (member (entry-name entry) '("." "..") :test #'string=) t))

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


(defun path-query-p (query)
  "True when QUERY, what is typed to open a file, is a path: it starts with
a slash, a ~, ./ or ../, and not with the part of the name of a file in a
project."
  (let ((text (string-left-trim " " query)))
    (and (plusp (length text))
         (or (find (char text 0) "/~")
             (eql 0 (search "./" text))
             (eql 0 (search "../" text)))
         t)))

(defun split-path-text (text)
  "Return the text of the path TEXT up to and with its last slash, and the
rest, which is the part of a name that is being typed. A ~ alone is the
home directory, as ~/ is."
  (let* ((text (if (string= text "~") "~/" text))
         (slash (position #\/ text :from-end t)))
    (if slash
        (values (subseq text 0 (1+ slash)) (subseq text (1+ slash)))
        (values "" text))))

(defun entry-names (directory fragment)
  "Return the names in DIRECTORY, files and directories, sorted. Hidden
ones are there only when FRAGMENT starts with a dot. Nothing is there for
a directory that cannot be read."
  (let ((show-hidden (hidden-name-p fragment)))
    (sort (loop :for name :in (ignore-errors (directory-names directory))
                :when (or show-hidden (not (hidden-name-p name)))
                  :collect name)
          #'string<)))

(defun path-entries (text base &optional (limit 200))
  "Return the entries that the path TEXT, which is being typed to open a
file, can be completed to, with BASE for a path that is not absolute: the
text up to and with its last slash, and a list of (NAME DIRECTORY-P
POSITIONS) for the entries of that directory, at most LIMIT of them. The
ones that the rest of TEXT fuzzy matches are there, the best first, with
POSITIONS, the places of the letters of NAME that matched; when nothing
follows the slash they are all of them, the directories first."
  (multiple-value-bind (head fragment) (split-path-text text)
    (let* ((directory (resolve-path head base))
           (names (entry-names directory fragment))
           (found (if (string= fragment "")
                      (mapcar (lambda (name) (list name '())) names)
                      (mapcar (lambda (match)
                                (list (first match) (third match)))
                              (fuzzy-filter fragment names))))
           (entries
             (loop :for (name positions) :in found
                   :for entry := (stat-entry directory name)
                   :when entry
                     :collect (list name (entry-directory-p entry)
                                    positions))))
      (when (string= fragment "")
        (setf entries (stable-sort entries #'> :key
                                   (lambda (entry) (if (second entry) 1 0)))))
      (values head
              (if (> (length entries) limit)
                  (subseq entries 0 limit)
                  entries)))))

(defun complete-entry (text base)
  "Complete the path TEXT, as a Tab does when a file is opened, and return
the new text and the names that matched. A relative TEXT is taken from the
directory BASE. The text grows to what all the matches share, and when
there is one match it ends in a slash if it is a directory. TEXT is
returned as it is when nothing matches."
  (multiple-value-bind (head fragment) (split-path-text text)
    (let* ((directory (resolve-path head base))
           (matches (remove-if-not
                     (lambda (name)
                       (and (>= (length name) (length fragment))
                            (string= fragment name
                                     :end2 (length fragment))))
                     (entry-names directory fragment))))
      (cond ((null matches) (values text '()))
            ((rest matches)
             (values (concatenate 'string head (common-prefix matches))
                     matches))
            (t
             (let ((entry (stat-entry directory (first matches))))
               (values (concatenate 'string head (first matches)
                                    (if (and entry
                                             (entry-directory-p entry))
                                        "/"
                                        ""))
                       matches)))))))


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

(defun writable-p (path)
  "True when the user can write to the file or folder at PATH. A path
that is not there is not writable."
  (and (ignore-errors
        (sb-posix:access path sb-posix:w-ok)
        t)
       t))

;;; Operations

(defun base-name (path)
  "Return the last part of PATH, or / for the root."
  (car (first (last (path-segments path)))))

(defun doas-mode (path)
  "Return the mode of PATH as root sees it, or NIL when there is nothing
at PATH. It is asked of stat, as the user may not look inside the
directory that PATH is in."
  (multiple-value-bind (status text)
      (doas-output (list "stat" "-c" "%f" "--" path))
    (and (eql status 0)
         (parse-integer text :radix 16 :junk-allowed t))))

(defun lstat-mode (path)
  "Return the mode of PATH, without following a link, or NIL when there
is nothing at PATH. When doas is on and the user is not allowed to look,
root is asked."
  (handler-case (psx:stat-mode (psx:lstat path))
    (psx:syscall-error (condition)
      (and (doas-active-p)
           (= (psx:syscall-errno condition) psx:eacces)
           (doas-mode path)))
    (error ()
      nil)))

(defun make-directories (path)
  "Make the directory PATH and the ones above it that are missing."
  (ensure-directories-exist
   (sb-ext:parse-native-namestring (concatenate 'string path "/"))))

(defun run (command)
  "Run COMMAND, a list of a program and its arguments, with no shell, as
root when doas is on. Return NIL when it worked, else the message that
says why it did not."
  (if (doas-active-p)
      (run-doas command)
      (run-as-user command)))

(defun run-as-user (command)
  "Run COMMAND, a list of a program and its arguments, with no shell, as
the user. Return NIL when it worked, else the message that says why it
did not."
  (handler-case
      (multiple-value-bind (output errors status)
          (uiop:run-program command :ignore-error-status t
                                    :output nil :error-output :string)
        (declare (ignore output))
        (and (/= status 0)
             (let ((message (string-trim '(#\space #\newline) errors)))
               (if (string= message "")
                   (format nil "~A failed" (first command))
                   message))))
    (error (condition)
      (princ-to-string condition))))


;;; Copy and Move

(defgeneric transfer-command (operation source target)
  (:documentation "Return the command, a list of a program and its
arguments, that does OPERATION to SOURCE so that it ends up as TARGET.")
  (:method ((operation (eql :copy)) source target)
    (list "cp" "-a" "--" source target))
  (:method ((operation (eql :move)) source target)
    (list "mv" "--" source target)))

(defun inside-p (path directory)
  "True when PATH is DIRECTORY or somewhere below it."
  (or (string= path directory)
      (and (> (length path) (length directory))
           (string= directory path :end2 (length directory))
           (char= (char path (length directory)) #\/))))

(defun transfer-problem (source destination target)
  "Return the reason that SOURCE cannot be taken to TARGET in DESTINATION,
or NIL when it can."
  (let ((mode (lstat-mode source)))
    (cond ((null mode)
           "No such file or directory")
          ((lstat-mode target)
           "Already exists in the destination")
          ((and (psx:s-isdir mode) (inside-p destination source))
           "Cannot be put inside itself"))))


;;; The Trash

(defun trash-directory ()
  "Return the trash of the user, which is under $XDG_DATA_HOME, or under
~/.local/share when that is not set."
  (join-path (parent-directory (data-directory)) "Trash"))

(defun percent-encode (path)
  "Return PATH written as the trash wants it: the bytes of its UTF-8 form,
with all but the letters, digits and a few signs written as %XX."
  (with-output-to-string (out)
    (loop :for byte :across (sb-ext:string-to-octets
                             path :external-format :utf-8)
          :for char := (code-char byte)
          :do (if (and (< byte 128)
                       (or (alphanumericp char) (find char "/-_.~")))
                  (write-char char out)
                  (format out "%~2,'0X" byte)))))

(defun deletion-date ()
  "Return the time now, in the form of the trash, such as
2026-12-06T22:50:00."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D"
            year month day hour minute second)))

(defun free-trash-name (name files info)
  "Return NAME, or NAME with a number after it, whichever is not used yet
in the directories FILES and INFO of the trash."
  (loop :for n :from 1
        :for candidate := (if (= n 1) name (format nil "~A ~D" name n))
        :unless (or (lstat-mode (join-path files candidate))
                    (lstat-mode (join-path
                                 info (concatenate 'string candidate
                                                   ".trashinfo"))))
          :return candidate))

(defun trash-problem (source)
  "Put SOURCE in the trash. Return NIL when it worked, else the reason it
did not."
  (let* ((trash (trash-directory))
         (files (join-path trash "files"))
         (info (join-path trash "info")))
    (cond ((null (lstat-mode source))
           "No such file or directory")
          (t
           (make-directories files)
           (make-directories info)
           (let* ((name (free-trash-name (base-name source) files info))
                  (note (join-path info (concatenate 'string name
                                                     ".trashinfo"))))
             (with-open-file (out (sb-ext:parse-native-namestring note)
                                  :direction :output :if-exists :error
                                  :external-format :utf-8)
               (format out "[Trash Info]~%Path=~A~%DeletionDate=~A~%"
                       (percent-encode source) (deletion-date)))
             (let ((problem (run (list "mv" "--" source
                                       (join-path files name)))))
               (when problem
                 (ignore-errors (delete-file note)))
               problem))))))


;;; Delete

(defun in-trash-p (path)
  "True when PATH is the directory of the files in the trash, or is
somewhere below it."
  (inside-p path (join-path (trash-directory) "files")))

(defun delete-problem (source)
  "Delete SOURCE for good, with what is in it. A link is deleted, not what
it points to. When SOURCE is a file of the trash, so is its note. Return
NIL when it worked, else the reason it did not."
  (if (null (lstat-mode source))
      "No such file or directory"
      (let* ((files (join-path (trash-directory) "files"))
             (note (and (string= (parent-directory source) files)
                        (join-path (join-path (trash-directory) "info")
                                   (concatenate 'string (base-name source)
                                                ".trashinfo")))))
        (or (run (list "rm" "-rf" "--" source))
            (progn (when note
                     (ignore-errors (delete-file note)))
                   nil)))))


;;; Eject

(defun eject-command (mountpoint)
  "Return the command, a list of a program and its arguments, that
unmounts the drive that is mounted at MOUNTPOINT. It is udiskie that does
it, as it is for the desktop that mounted the drive."
  (list "udiskie-umount" mountpoint))

(defun eject (mountpoint)
  "Unmount the drive that is mounted at MOUNTPOINT. Return NIL when it
worked, else the reason it did not."
  (run (eject-command mountpoint)))


;;; Doing It

(defgeneric perform-one (operation path destination)
  (:documentation "Do OPERATION to the one file PATH, taking it to the
directory DESTINATION if it is to go anywhere. Return NIL when it worked,
else the reason it did not."))

(defmethod perform-one ((operation (eql :trash)) path destination)
  (declare (ignore destination))
  (trash-problem path))

(defmethod perform-one ((operation (eql :delete)) path destination)
  (declare (ignore destination))
  (delete-problem path))

(defmethod perform-one ((operation (eql :make-directory)) path destination)
  "Make the directory PATH, and the ones above it that are missing, unless
there is something by that name already."
  (declare (ignore destination))
  (if (lstat-mode path)
      "File exists"
      (run (list "mkdir" "-p" "--" path))))

(defmethod perform-one ((operation (eql :make-file)) path destination)
  "Make the empty file PATH, and the directories above it that are
missing, unless there is something by that name already."
  (declare (ignore destination))
  (if (lstat-mode path)
      "File exists"
      (or (run (list "mkdir" "-p" "--" (parent-directory path)))
          (run (list "touch" "--" path)))))

(defmethod perform-one ((operation (eql :rename)) path destination)
  "Give PATH the name DESTINATION, a full path, which may be in another
directory. Nothing that is there already is written over."
  (or (transfer-problem path (parent-directory destination) destination)
      (run (transfer-command :move path destination))))

(defvar *on-conflict* :overwrite
  "What COPY and MOVE do with a file that is in the destination already:
:OVERWRITE writes over it, and puts what is in a directory into the one
of that name, or :SKIP leaves it and reports it.")

(defun transfer-conflicts (paths destination)
  "Return those of PATHS that have something of the same name in the
directory DESTINATION."
  (remove-if-not (lambda (path)
                   (lstat-mode (join-path destination (base-name path))))
                 paths))

(defun overwrite-commands (operation source target)
  "Return the commands, each a list of a program and its arguments, that
do OPERATION, :COPY or :MOVE, to SOURCE so that it is TARGET, which is
there already, and are done in turn. Two directories are merged, and the
files of the one that are in the other as well are written over."
  (if (psx:s-isdir (lstat-mode source))
      (append (list (list "cp" "-a" "--" (concatenate 'string source "/.")
                          (concatenate 'string target "/")))
              (when (eq operation :move)
                (list (list "rm" "-rf" "--" source))))
      (ecase operation
        (:copy (list (list "cp" "-a" "--remove-destination" "--"
                           source target)))
        (:move (list (list "mv" "-f" "--" source target))))))

(defun overwrite-problem (source target)
  "Return the reason that SOURCE cannot be written over TARGET, which is
there already, or NIL when it can."
  (let ((from (lstat-mode source))
        (to (lstat-mode target)))
    (cond ((string= (string-right-trim "/" source)
                    (string-right-trim "/" target))
           "Already in the destination")
          ((not (eq (and (psx:s-isdir from) t) (and (psx:s-isdir to) t)))
           (if (psx:s-isdir from)
               "A file of that name is in the destination"
               "A directory of that name is in the destination"))
          (t nil))))

(defmethod perform-one (operation path destination)
  (let ((target (join-path destination (base-name path))))
    (cond ((or (not (eq *on-conflict* :overwrite))
               (null (lstat-mode path))
               (null (lstat-mode target)))
           (or (transfer-problem path destination target)
               (run (transfer-command operation path target))))
          ((and (psx:s-isdir (lstat-mode path))
                (inside-p destination path))
           "Cannot be put inside itself")
          (t
           (or (overwrite-problem path target)
               (some #'run (overwrite-commands operation path target)))))))

(defun perform (operation paths &optional destination)
  "Do OPERATION, :COPY, :MOVE, :RENAME, :TRASH or :DELETE, to each of
PATHS in turn. RENAME takes one path, and DESTINATION is its new name.
COPY and MOVE put each in the directory DESTINATION under its own name,
and write over what is there unless *ON-CONFLICT* is :SKIP. Return two
values: the paths that it worked for, and a list of (PATH . REASON) for
the ones it did not."
  (let ((done '())
        (failed '()))
    (dolist (path paths)
      (let ((problem (handler-case (perform-one operation path destination)
                       (error (condition)
                         (princ-to-string condition)))))
        (if problem
            (push (cons path problem) failed)
            (push path done))))
    (values (nreverse done) (nreverse failed))))

;;; Search

(defstruct (hit (:copier nil))
  "A file that a search found. PATH is its absolute name and NAME the
path of it from where the search began, which is what the query was
matched against. SCORE says how well it matched, and PLACES are the
places in NAME of the letters of the query."
  (path "" :type string :read-only t)
  (name "" :type string :read-only t)
  (directory-p nil :read-only t)
  (score 0d0 :type double-float :read-only t)
  (places '() :type list :read-only t))

(defun relative-name (root path)
  "Return PATH as it is from the directory ROOT, with no slash before
it."
  (let ((start (length (string-right-trim "/" root))))
    (string-left-trim "/" (subseq path (min start (length path))))))

(defun entry-hit (root query entry)
  "Return the hit that ENTRY makes for QUERY, or NIL when it does not
match. ROOT is where the search began."
  (let ((name (relative-name root (entry-path entry))))
    (multiple-value-bind (score places) (fuzzy-match query name)
      (when score
        (make-hit :path (entry-path entry)
                  :name name
                  :directory-p (entry-directory-p entry)
                  :score score
                  :places places)))))

(defun search-files (root query &key show-hidden cancelled-p on-batch
                                  (batch-size 200))
  "Look for the files under ROOT that QUERY matches, those near ROOT
first, and call ON-BATCH with a list of hits whenever BATCH-SIZE entries
have been looked at, and at the end, if there are some left over. Hidden
entries are left out unless SHOW-HIDDEN is true. CANCELLED-P is a
function, called now and then, that returns true to stop. An empty QUERY
finds nothing. Return the number of entries looked at."
  (let ((queue (list root))
        (tail nil)
        (found '())
        (looked 0)
        (since 0))
    (setf tail (last queue))
    (flet ((flush ()
             (when (and found on-batch)
               (funcall on-batch (nreverse found)))
             (setf found '()
                   since 0)))
      (when (plusp (length query))
        (loop :while (and queue
                          (not (and cancelled-p (funcall cancelled-p))))
              :do (let* ((directory (pop queue))
                         (entries (handler-case
                                      (list-directory
                                       directory :show-hidden show-hidden)
                                    (unreadable-directory () '()))))
                    (dolist (entry entries)
                      (incf looked)
                      (incf since)
                      (let ((hit (entry-hit root query entry)))
                        (when hit
                          (push hit found)))
                      (when (and (entry-directory-p entry)
                                 (not (entry-link-p entry)))
                        (let ((cell (list (entry-path entry))))
                          (if queue
                              (setf (cdr tail) cell
                                    tail cell)
                              (setf queue cell
                                    tail cell)))))
                    (when (>= since batch-size)
                      (flush))))
        (unless (and cancelled-p (funcall cancelled-p))
          (flush))))
    looked))

(defun merge-hits (hits more limit)
  "Return the best LIMIT of the lists of hits HITS and MORE together,
the best first. Those that match as well stay in the order they came."
  (let ((all (stable-sort (append hits more) #'> :key #'hit-score)))
    (if (> (length all) limit)
        (subseq all 0 limit)
        all)))


;;; Text files

(define-condition not-text-file (error)
  ((path :initarg :path :reader not-text-file-path))
  (:report (lambda (condition stream)
             (format stream "~A is not a text file"
                     (not-text-file-path condition))))
  (:documentation "Signaled when a file is not UTF-8 text."))

(defun read-text-file (path)
  "Return the text of the file at PATH, a native name string, as a
string. Signal NOT-TEXT-FILE when it is not UTF-8, or has a NUL."
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let ((bytes (make-array (file-length in)
                                 :element-type '(unsigned-byte 8))))
          (read-sequence bytes in)
          (when (find 0 bytes)
            (error 'not-text-file :path path))
          (sb-ext:octets-to-string
           bytes :external-format '(:utf-8 :replacement nil))))
    (sb-int:character-decoding-error ()
      (error 'not-text-file :path path))))

(defun call-with-replacement-file (path function)
  "Call FUNCTION with a binary output stream of a file beside PATH, which
takes the place of the file at PATH, with its mode, when FUNCTION
returns. A failure leaves what was there. Return what FUNCTION returned."
  (let ((temp (format nil "~A.yogi-~D" path (psx:getpid))))
    (unwind-protect
         (let ((value (with-open-file (out temp :direction :output
                                                :if-exists :supersede
                                                :element-type
                                                '(unsigned-byte 8))
                        (funcall function out))))
           (let ((mode (ignore-errors (psx:stat-mode (psx:stat path)))))
             (when mode
               (psx:chmod temp (logand mode #o7777))))
           (psx:rename temp path)
           (setf temp nil)
           value)
      (when (and temp (probe-file temp))
        (delete-file temp)))))

(defun write-text-file (path text)
  "Write TEXT, a string, to the file at PATH as UTF-8. It goes to a
file beside it first, which then takes the place of the old one, so a
failure leaves what was there."
  (call-with-replacement-file
   path
   (lambda (out)
     (write-sequence (sb-ext:string-to-octets text :external-format :utf-8)
                     out)))
  nil)
