(defpackage :yogi-tests/core/files
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:core-suite)
  (:import-from :yogi-tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/files
                #:abbreviate-home
                #:shorten-path
                #:not-text-file
                #:read-text-file
                #:write-text-file
                #:complete-entry
                #:complete-path
                #:entry-directory-p
                #:entry-hidden-p
                #:entry-kind
                #:entry-link-p
                #:entry-name
                #:entry-path
                #:entry-size
                #:list-directory
                #:unreadable-directory
                #:unreadable-directory-path
                #:eject-command
                #:in-trash-p
                #:perform
                #:*on-conflict*
                #:transfer-conflicts
                #:trash-directory
                #:cache-directory
                #:state-directory
                #:config-directory
                #:data-directory
                #:home-directory
                #:join-path
                #:normalize-path
                #:parent-directory
                #:path-entries
                #:path-query-p
                #:path-segments
                #:resolve-path
                #:hit-directory-p
                #:hit-name
                #:hit-path
                #:hit-score
                #:merge-hits
                #:search-files)
  (:import-from :yogi-tests/harness/env
                #:with-environment)
  (:documentation "Tests for paths, listings, file operations and file search.

Tests for YOGI/CORE/FILES.

Tests for YOGI/CORE/FILES.

Tests for YOGI/CORE/FILES.

Tests for YOGI/CORE/FILES."))

(in-package :yogi-tests/core/files)

;;; Files

(in-suite core-suite)


;;; Code:

(defparameter *spec*
  '("b.txt" ("A.txt" . "four") ".hidden" ("zdir" "inner.txt")
    ("Adir") "c.txt")
  "A directory with two directories, three files and a hidden file.")

(defun names (entries)
  "Return the names of ENTRIES."
  (mapcar #'entry-name entries))

(test list-directory-order
  "Directories come first, then names without regard to case."
  (with-temp-tree (root *spec*)
    (is (equal '("Adir" "zdir" "A.txt" "b.txt" "c.txt")
               (names (list-directory root))))))

(test list-directory-hidden
  "Names that start with a dot show only on request."
  (with-temp-tree (root *spec*)
    (is (not (member ".hidden" (names (list-directory root))
                     :test #'string=)))
    (let ((all (list-directory root :show-hidden t)))
      (is (member ".hidden" (names all) :test #'string=))
      (is (entry-hidden-p (find ".hidden" all :key #'entry-name
                                              :test #'string=))))))

(test entry-fields
  "An entry knows its path, kind and size."
  (with-temp-tree (root *spec*)
    (let ((file (find "A.txt" (list-directory root) :key #'entry-name
                                                    :test #'string=))
          (dir (find "zdir" (list-directory root) :key #'entry-name
                                                  :test #'string=)))
      (is (string= (tree-path root "A.txt") (entry-path file)))
      (is (eq :file (entry-kind file)))
      (is (= 4 (entry-size file)))
      (is (not (entry-link-p file)))
      (is (entry-directory-p dir)))))

(test links
  "A link to a directory is a directory; a broken link is :other."
  (with-temp-tree (root *spec*)
    (sb-posix:symlink (tree-path root "zdir") (tree-path root "to-zdir"))
    (sb-posix:symlink (tree-path root "nowhere") (tree-path root "broken"))
    (let* ((entries (list-directory root))
           (link (find "to-zdir" entries :key #'entry-name
                                         :test #'string=))
           (broken (find "broken" entries :key #'entry-name
                                          :test #'string=)))
      (is (entry-directory-p link))
      (is (entry-link-p link))
      (is (eq :other (entry-kind broken))))))

(test unreadable
  "A missing directory, or a file, signals UNREADABLE-DIRECTORY."
  (with-temp-tree (root *spec*)
    (let ((missing (tree-path root "missing")))
      (signals unreadable-directory (list-directory missing))
      (handler-case (list-directory missing)
        (unreadable-directory (condition)
          (is (string= missing (unreadable-directory-path condition))))))
    (signals unreadable-directory
      (list-directory (tree-path root "b.txt")))))

(defparameter *completion-spec*
  '("alfile" ("alpha") ("alpine") ("beta" ("gamma")) (".hid"))
  "Three directories and a file, one directory in one of them, and a
hidden directory.")

(test complete-path
  "Tab grows the text to what the matching directories share."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (text matches) (complete-path "al" root)
      (is (string= "alp" text))
      (is (equal '("alpha" "alpine") matches)))
    (is (string= "beta/" (complete-path "b" root)))
    (is (string= "beta/gamma/" (complete-path "beta/" root)))
    (is (string= "beta/gamma/" (complete-path "beta/g" root)))))

(test complete-path-no-change
  "Nothing is added when nothing matches, or when files only match."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (text matches) (complete-path "x" root)
      (is (string= "x" text))
      (is (null matches)))
    (is (string= "alfile" (complete-path "alfile" root)))
    (is (string= "" (complete-path "" root)))
    (is (string= "/no/such/dir/x" (complete-path "/no/such/dir/x" root)))))

(test complete-path-absolute-and-hidden
  "An absolute text ignores the base, and dot names need a dot."
  (with-temp-tree (root *completion-spec*)
    (is (string= (format nil "~A/beta/" root)
                 (complete-path (format nil "~A/be" root) "/")))
    (is (string= ".hid/" (complete-path "." root)))
    (is (not (search ".hid" (complete-path "" root))))))

(test a-path-query-starts-like-a-path
  "What is typed to open a file is a path when it starts with a slash,
a ~, ./ or ../, and else it is part of the name of a file."
  (dolist (text '("/etc" "~" "~/x" "./a" "../a" "  /a"))
    (is (path-query-p text)))
  (dolist (text '("" "a" "docs/x" ".hid" "..x" "x/./y"))
    (is (not (path-query-p text)))))

(test path-entries-are-files-and-directories
  "Nothing after the slash lists everything but the hidden ones, the
directories first."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (head entries)
        (path-entries (format nil "~A/" root) "/")
      (is (string= (format nil "~A/" root) head))
      (is (equal '(("alpha" t ()) ("alpine" t ()) ("beta" t ())
                   ("alfile" nil ()))
                 entries)))))

(test path-entries-are-those-the-end-of-the-text-matches
  "The part of a name that is typed fuzzy matches, with the places of the
letters, and dot names are there when a dot is typed."
  (with-temp-tree (root *completion-spec*)
    (let ((entries (nth-value 1 (path-entries (format nil "~A/al" root)
                                              "/"))))
      (is (equal '("alfile" "alpha" "alpine")
                 (sort (mapcar #'first entries) #'string<)))
      (is (equal '(0 1) (third (first entries)))))
    (is (equal '((".hid" t (0)))
               (nth-value 1 (path-entries (format nil "~A/." root) "/"))))
    (is (equal '(("beta" t (0 1)))
               (nth-value 1 (path-entries "./be" root))))))

(test path-entries-have-a-limit-and-no-directory-no-entries
  "At most as many entries as asked for are there, and none are in a
directory that is not."
  (with-temp-tree (root *completion-spec*)
    (is (= 2 (length (nth-value 1 (path-entries (format nil "~A/" root)
                                                "/" 2))))))
  (multiple-value-bind (head entries) (path-entries "/no/such/dir/x" "/")
    (is (string= "/no/such/dir/" head))
    (is (null entries)))
  (is (string= "~/" (path-entries "~" "/"))))

(test complete-entry-completes-files-too
  "Tab grows the text to what the matching names share, directories or
files, and a directory that is the only match is entered."
  (with-temp-tree (root *completion-spec*)
    (multiple-value-bind (text matches) (complete-entry "al" root)
      (is (string= "al" text))
      (is (equal '("alfile" "alpha" "alpine") matches)))
    (is (string= "alfile" (complete-entry "alf" root)))
    (is (string= "alp" (complete-entry "alp" root)))
    (is (string= "beta/" (complete-entry "b" root)))
    (is (string= "beta/gamma/" (complete-entry "beta/g" root)))
    (is (string= "x" (complete-entry "x" root)))
    (is (string= ".hid/" (complete-entry "." root)))
    (is (string= (format nil "~A/beta/" root)
                 (complete-entry (format nil "~A/be" root) "/")))))

;;; Operations

(in-suite core-suite)


;;; Code:

(defparameter *operations-spec*
  '(("src" ("a.txt" . "alpha") ("b.txt" . "beta")
     ("dir" ("deep.txt" . "deep")))
    ("dst" ("b.txt" . "old"))
    ("data"))
  "A directory of things to work on, one to put them in that already holds
a b.txt, and one for the trash.")

(defun text (path)
  "Return the text of the file PATH."
  (with-open-file (in path)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun exists-p (path)
  "True when something is at PATH."
  (and (probe-file path) t))

(test copy
  "Copying keeps the source, takes directories whole and, when conflicts
are skipped, writes over nothing."
  (with-temp-tree (root *operations-spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (b (tree-path root "src" "b.txt"))
          (dir (tree-path root "src" "dir"))
          (dst (tree-path root "dst"))
          (*on-conflict* :skip))
      (multiple-value-bind (done failed) (perform :copy (list a b dir) dst)
        (is (equal (list a dir) done))
        (is (equal (list (cons b "Already exists in the destination"))
                   failed)))
      (is (exists-p a))
      (is (string= "alpha" (text (tree-path dst "a.txt"))))
      (is (string= "old" (text (tree-path dst "b.txt"))))
      (is (string= "deep" (text (tree-path dst "dir" "deep.txt")))))))

(test rename
  "Renaming gives a file a new name and writes over nothing."
  (with-temp-tree (root *operations-spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (b (tree-path root "src" "b.txt"))
          (c (tree-path root "src" "c.txt")))
      (multiple-value-bind (done failed) (perform :rename (list a) c)
        (is (equal (list a) done))
        (is (null failed)))
      (is (not (exists-p a)))
      (is (string= "alpha" (text c)))
      (multiple-value-bind (done failed) (perform :rename (list c) b)
        (is (null done))
        (is (equal (list (cons c "Already exists in the destination"))
                   failed)))
      (is (string= "beta" (text b))))))

(test move
  "Moving takes the source away."
  (with-temp-tree (root *operations-spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (dir (tree-path root "src" "dir"))
          (dst (tree-path root "dst")))
      (multiple-value-bind (done failed) (perform :move (list a dir) dst)
        (is (equal (list a dir) done))
        (is (null failed)))
      (is (not (exists-p a)))
      (is (not (exists-p dir)))
      (is (string= "alpha" (text (tree-path dst "a.txt"))))
      (is (string= "deep" (text (tree-path dst "dir" "deep.txt")))))))

(test copy-and-move-write-over-what-is-there
  "A file in the destination is written over, by default, and kept when
conflicts are to be skipped. Two directories are merged."
  (with-temp-tree (root *operations-spec*)
    (let* ((src (tree-path root "src"))
           (dst (tree-path root "dst"))
           (a (tree-path src "a.txt"))
           (old (tree-path dst "a.txt")))
      (write-text-file old "locutus")
      (let ((*on-conflict* :skip))
        (is (equal (list (cons a "Already exists in the destination"))
                   (nth-value 1 (perform :copy (list a) dst))))
        (is (string= "locutus" (text old))))
      (multiple-value-bind (done failed) (perform :copy (list a) dst)
        (is (equal (list a) done))
        (is (null failed)))
      (is (string= "alpha" (text old)))
      (write-text-file old "locutus")
      (perform :move (list a) dst)
      (is (not (exists-p a)))
      (is (string= "alpha" (text old))))))

(test directories-are-merged-when-written-over
  "A directory goes into the one of its name, and the files it has are
written over, and the ones it has not are kept."
  (with-temp-tree (root *operations-spec*)
    (let* ((src (tree-path root "src"))
           (dir (tree-path src "dir"))
           (dst (tree-path root "dst"))
           (there (tree-path dst "dir")))
      (perform :copy (list dir) dst)
      (write-text-file (tree-path there "deep.txt") "locutus")
      (write-text-file (tree-path there "kept.txt") "kept")
      (perform :move (list dir) dst)
      (is (not (exists-p dir)))
      (is (string= "deep" (text (tree-path there "deep.txt"))))
      (is (string= "kept" (text (tree-path there "kept.txt"))))
      (is (not (exists-p (tree-path there "dir")))))))

(test conflicts-are-the-names-that-are-taken
  "The conflicts are the paths with something of their name in the
destination."
  (with-temp-tree (root *operations-spec*)
    (let ((a (tree-path root "src" "a.txt"))
          (dst (tree-path root "dst")))
      (is (null (transfer-conflicts (list a) dst)))
      (perform :copy (list a) dst)
      (is (equal (list a) (transfer-conflicts (list a) dst))))))

(test transfer-problems
  "A missing file and a directory into itself are reported, not done."
  (with-temp-tree (root *operations-spec*)
    (let ((src (tree-path root "src"))
          (dir (tree-path root "src" "dir"))
          (missing (tree-path root "src" "missing")))
      (multiple-value-bind (done failed)
          (perform :copy (list missing src) dir)
        (is (null done))
        (is (equal (list (cons missing "No such file or directory")
                         (cons src "Cannot be put inside itself"))
                   failed)))
      (is (not (exists-p (tree-path dir "src")))))))

(test unknown-operation
  "An operation nobody defined fails for each file and does nothing."
  (with-temp-tree (root *operations-spec*)
    (let ((a (tree-path root "src" "a.txt")))
      (multiple-value-bind (done failed)
          (perform :frobnicate (list a) (tree-path root "dst"))
        (is (null done))
        (is (equal (list a) (mapcar #'car failed)))))))

(test trash
  "A file in the trash is kept with a note of where it came from, under a
new name if that one is taken."
  (with-temp-tree (root *operations-spec*)
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((a (tree-path root "src" "a.txt"))
            (b (tree-path root "src" "b.txt"))
            (other (tree-path root "dst" "b.txt"))
            (dir (tree-path root "src" "dir"))
            (trash (trash-directory)))
        (is (string= (tree-path root "data" "Trash") trash))
        (multiple-value-bind (done failed)
            (perform :trash (list a b other dir (tree-path root "nope")))
          (is (equal (list a b other dir) done))
          (is (equal (list (tree-path root "nope")) (mapcar #'car failed))))
        (is (not (exists-p a)))
        (is (string= "alpha" (text (tree-path trash "files" "a.txt"))))
        (is (string= "beta" (text (tree-path trash "files" "b.txt"))))
        (is (string= "old" (text (tree-path trash "files" "b.txt 2"))))
        (is (string= "deep"
                     (text (tree-path trash "files" "dir" "deep.txt"))))
        (let ((note (text (tree-path trash "info" "a.txt.trashinfo"))))
          (is (eql 0 (search "[Trash Info]" note)))
          (is (search (format nil "Path=~A~%" a) note))
          (is (search "DeletionDate=20" note)))))))

(test delete
  "Delete takes files and directories for good, and from the trash the
note too."
  (with-temp-tree (root *operations-spec*)
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (let ((a (tree-path root "src" "a.txt"))
            (dir (tree-path root "src" "dir"))
            (nope (tree-path root "nope"))
            (trash (trash-directory)))
        (multiple-value-bind (done failed) (perform :delete (list dir nope))
          (is (equal (list dir) done))
          (is (equal (list nope) (mapcar #'car failed))))
        (is (not (exists-p dir)))
        (is (exists-p a))
        (perform :trash (list a))
        (is (exists-p (tree-path trash "info" "a.txt.trashinfo")))
        (is (equal (list (tree-path trash "files" "a.txt"))
                   (perform :delete
                            (list (tree-path trash "files" "a.txt")))))
        (is (not (exists-p (tree-path trash "files" "a.txt"))))
        (is (not (exists-p (tree-path trash "info" "a.txt.trashinfo"))))))))

(test make-directory
  "A directory is made with the ones above it, and not over what is there."
  (with-temp-tree (root *operations-spec*)
    (let ((new (tree-path root "dst" "x" "y"))
          (taken (tree-path root "src" "a.txt")))
      (multiple-value-bind (done failed)
          (perform :make-directory (list new taken))
        (is (equal (list new) done))
        (is (equal (list taken) (mapcar #'car failed))))
      (is (uiop:directory-exists-p
           (sb-ext:parse-native-namestring (concatenate 'string new "/")))))))

(test make-file
  "A file is made empty, with the directories above it, and not over what
is there."
  (with-temp-tree (root *operations-spec*)
    (let ((new (tree-path root "dst" "x" "n.lisp"))
          (taken (tree-path root "src" "a.txt")))
      (multiple-value-bind (done failed)
          (perform :make-file (list new taken))
        (is (equal (list new) done))
        (is (equal (list taken) (mapcar #'car failed))))
      (is (string= "" (text new)))
      (is (string= "alpha" (text taken))))))

(test eject-command
  "Ejecting a drive is udiskie unmounting its mount point."
  (is (equal '("udiskie-umount" "/run/media/locutus/My Disk")
             (eject-command "/run/media/locutus/My Disk"))))

(test in-trash
  "The trash is told from other places, and from its look-alikes."
  (with-environment ("XDG_DATA_HOME" "/x/data")
    (is (in-trash-p "/x/data/Trash/files"))
    (is (in-trash-p "/x/data/Trash/files/dir/deep"))
    (is (not (in-trash-p "/x/data/Trash/info")))
    (is (not (in-trash-p "/x/data/Trash/files2")))))

(test trash-note-encoding
  "The note writes odd characters in the path as %XX."
  (with-temp-tree (root '(("data") ("a b" . "x")))
    (with-environment ("XDG_DATA_HOME" (tree-path root "data"))
      (perform :trash (list (tree-path root "a b")))
      (let ((note (text (tree-path (trash-directory)
                                   "info" "a b.trashinfo"))))
        (is (search (format nil "Path=~A/a%20b~%" root) note))))))

;;; Paths

(in-suite core-suite)


;;; Code:

(test normalize-path
  "Resolves . and .. and trailing slashes without touching the disk."
  (is (string= "/a/c" (normalize-path "/a/b/../c/./")))
  (is (string= "/" (normalize-path "/")))
  (is (string= "/" (normalize-path "/..")))
  (is (string= "/a/b" (normalize-path "//a///b"))))

(test normalize-path-home
  "A leading ~ is the home directory."
  (let ((home (home-directory)))
    (is (string= home (normalize-path "~")))
    (is (string= (join-path home "x") (normalize-path "~/x")))))

(test parent-and-join
  "The parent of the root is the root, and joining avoids a double slash."
  (is (string= "/a" (parent-directory "/a/b")))
  (is (string= "/" (parent-directory "/a")))
  (is (string= "/" (parent-directory "/")))
  (is (string= "/a" (join-path "/" "a")))
  (is (string= "/a/b" (join-path "/a" "b"))))

(test path-segments
  "A path is split into the places on the way to it."
  (is (equal '(("/" . "/") ("a" . "/a") ("b" . "/a/b"))
             (path-segments "/a/b")))
  (is (equal '(("/" . "/")) (path-segments "/")))
  (is (equal '(("/" . "/") ("a" . "/a")) (path-segments "/a/x/.."))))

(test resolve-path
  "Absolute text stands as it is; other text is taken from the base."
  (is (string= "/a/b" (resolve-path "/a/b/" "/x")))
  (is (string= "/x/a/b" (resolve-path "a/b" "/x")))
  (is (string= "/x" (resolve-path "" "/x")))
  (is (string= "/a" (resolve-path "../a" "/x")))
  (is (string= (home-directory)
               (resolve-path "~" "/x"))))

(test xdg-directories
  "Each directory is under its XDG variable, else under the home."
  (with-environment ("XDG_DATA_HOME" "/tmp/xdg-data/")
    (is (string= "/tmp/xdg-data/yogi" (data-directory))))
  (with-environment ("XDG_CONFIG_HOME" "/tmp/xdg-config")
    (is (string= "/tmp/xdg-config/yogi" (config-directory))))
  (with-environment ("XDG_CACHE_HOME" "/tmp/xdg-cache")
    (is (string= "/tmp/xdg-cache/yogi" (cache-directory))))
  (with-environment ("XDG_STATE_HOME" "/tmp/xdg-state")
    (is (string= "/tmp/xdg-state/yogi" (state-directory))))
  (with-environment ("XDG_STATE_HOME" nil)
    (is (string= (join-path (home-directory) ".local/state/yogi")
                 (state-directory))))
  (with-environment ("XDG_DATA_HOME" nil)
    (is (string= (join-path (home-directory) ".local/share/yogi")
                 (data-directory))))
  (with-environment ("XDG_CONFIG_HOME" "")
    (is (string= (join-path (home-directory) ".config/yogi")
                 (config-directory))))
  (with-environment ("XDG_CACHE_HOME" nil)
    (is (string= (join-path (home-directory) ".cache/yogi")
                 (cache-directory)))))

;;; Search

(in-suite core-suite)


;;; Code:

(defparameter *tree*
  '("top.txt"
    (".hidden" . ("secret.txt"))
    ("docs" . ("notes.txt" ("deep" . ("notes-deep.txt"))))
    ("src" . ("main.lisp" "notes.lisp")))
  "The files the tests look through.")

(defun found (root query &rest keys)
  "Return the names of the hits for QUERY under ROOT, in the order they
were handed over, and the number looked at."
  (let ((names '()))
    (let ((looked (apply #'search-files root query
                         :on-batch (lambda (hits)
                                     (dolist (hit hits)
                                       (push (hit-name hit) names)))
                         keys)))
      (values (nreverse names) looked))))

(test search-finds-by-path
  "A query matches the path from the root, in directories too."
  (with-temp-tree (root *tree*)
    (is (equal '("docs/notes.txt" "src/notes.lisp"
                 "docs/deep/notes-deep.txt")
               (sort (found root "notes") #'<
                     :key (lambda (name) (length name)))))
    (is (member "src" (found root "src") :test #'string=))
    (is (member "src/main.lisp" (found root "srcmain")
                :test #'string=))))

(test search-goes-near-first
  "Entries near the root are handed over before the far ones."
  (with-temp-tree (root *tree*)
    (let ((names (found root "notes")))
      (is (< (position "docs/notes.txt" names :test #'string=)
             (position "docs/deep/notes-deep.txt" names
                       :test #'string=))))))

(test search-leaves-out-hidden
  "Hidden entries are looked through only when asked."
  (with-temp-tree (root *tree*)
    (is (null (found root "secret")))
    (is (equal '(".hidden/secret.txt")
               (found root "secret" :show-hidden t)))))

(test empty-query-finds-nothing
  "Nothing is looked at when nothing is asked."
  (with-temp-tree (root *tree*)
    (multiple-value-bind (names looked) (found root "")
      (is (null names))
      (is (zerop looked)))))

(test search-batches
  "Hits come in batches as the search goes, and none are lost."
  (with-temp-tree (root *tree*)
    (let ((batches '()))
      (search-files root "t" :batch-size 2
                             :on-batch (lambda (hits)
                                         (push (length hits) batches)))
      (is (< 1 (length batches)))
      (is (= (length (found root "t")) (reduce #'+ batches))))))

(test search-stops-when-cancelled
  "A search that is told to stop hands over nothing more."
  (with-temp-tree (root *tree*)
    (let ((names '()))
      (search-files root "t" :cancelled-p (constantly t)
                             :on-batch (lambda (hits)
                                         (push hits names)))
      (is (null names)))))

(test search-marks-directories
  "A hit says whether it is a directory, and has its path."
  (with-temp-tree (root *tree*)
    (let ((hits '()))
      (search-files root "docs"
                    :on-batch (lambda (batch)
                                (setf hits (append hits batch))))
      (let ((hit (find "docs" hits :key #'hit-name :test #'string=)))
        (is (hit-directory-p hit))
        (is (string= (tree-path root "docs") (hit-path hit)))))))

(test merge-keeps-the-best
  "Hits are merged best first, and only the best are kept."
  (with-temp-tree (root *tree*)
    (let ((hits '()))
      (search-files root "t"
                    :on-batch (lambda (batch)
                                (setf hits (merge-hits hits batch 3))))
      (is (= 3 (length hits)))
      (is (apply #'>= (mapcar #'hit-score hits))))))

(test text-files-round-trip
  "Text with non-ASCII letters is written and read back as it was, and
the file keeps its mode."
  (with-temp-tree (root '("a.txt"))
    (let ((path (tree-path root "a.txt"))
          (text (format nil "caf~C~%two" (code-char 233))))
      (sb-posix:chmod path #o640)
      (write-text-file path text)
      (is (string= text (read-text-file path)))
      (is (= #o640 (logand #o7777
                           (sb-posix:stat-mode (sb-posix:stat path))))))))

(test binary-files-are-not-text
  "A file with a NUL, or bytes that are not UTF-8, is not read."
  (with-temp-tree (root '("a.bin" "b.bin"))
    (let ((one (tree-path root "a.bin"))
          (two (tree-path root "b.bin")))
      (with-open-file (out one :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
        (write-sequence #(65 0 66) out))
      (with-open-file (out two :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
        (write-sequence #(255 254 253) out))
      (signals not-text-file (read-text-file one))
      (signals not-text-file (read-text-file two)))))

(test abbreviate-home-writes-the-home-directory-as-a-tilde
  "A path in the home directory starts with ~, and any other is as it is."
  (let ((home (home-directory)))
    (is (string= "~" (abbreviate-home home)))
    (is (string= "~/Documents/locutus"
                 (abbreviate-home (concatenate 'string home
                                               "/Documents/locutus"))))
    (is (string= "/tmp/locutus" (abbreviate-home "/tmp/locutus")))
    (is (string= (concatenate 'string home "x/y")
                 (abbreviate-home (concatenate 'string home "x/y"))))))

(test shorten-path-cuts-the-first-segments-until-it-fits
  "The segments from the start are cut to a character one by one until
the path fits, and the last one and a ~ are kept."
  (is (string= "~/D/s/nested-dir"
               (shorten-path "~/Documents/some-directory/nested-dir" 20)))
  (is (string= "~/D/some-directory/nested-dir"
               (shorten-path "~/Documents/some-directory/nested-dir" 32)))
  (is (string= "/u/l/bin" (shorten-path "/usr/local/bin" 8)))
  (is (string= "~/.c/locutus" (shorten-path "~/.config/locutus" 12)))
  (is (string= "~/Documents/some-directory"
               (shorten-path "~/Documents/some-directory" 40)))
  (is (string= "~/a-long-directory-name"
               (shorten-path "~/a-long-directory-name" 5))))
