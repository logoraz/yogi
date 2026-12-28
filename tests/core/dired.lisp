(defpackage :yogi-tests/core/dired
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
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
                #:entry
                #:home-directory
                #:entry-name
                #:entry-directory-p
                #:entry-path
                #:make-entry
                #:unreadable-directory)
  (:import-from :yogi/core/history
                #:history-current
                #:history-outline
                #:make-history
                #:node-value)
  (:import-from :yogi/core/buffer
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:find-buffer
                #:register-buffer
                #:unregister-buffer)
  (:import-from :yogi/core/dired
                #:directory-buffer
                #:listed-entries
                #:directory-entries
                #:directory-location
                #:can-go-back-p
                #:can-go-forward-p
                #:can-go-up-p
                #:go-back
                #:directory-history
                #:directory-marks
                #:directory-order
                #:sort-directory
                #:call-with-listing
                #:entry-flagged-p
                #:entry-marked-p
                #:flag-entry
                #:flagged-entries
                #:arrive-entries
                #:directory-arrivals
                #:entry-arrived-p
                #:directory-flags
                #:go-forward
                #:go-to-place
                #:go-up
                #:invert-marks
                #:make-directory-buffer
                #:mark-entry
                #:marked-entries
                #:navigate
                #:open-entry
                #:open-file
                #:refresh
                #:toggle-hidden
                #:toggle-mark
                #:unmark-all
                #:unmark-entry
                #:format-mtime
                #:human-size
                #:cached-thumbnail
                #:make-thumbnail
                #:request-thumbnail
                #:restore-place
                #:thumbnail-command
                #:thumbnail-directory
                #:thumbnail-kind
                #:thumbnail-path)
  (:documentation "Tests for the browser, formats and thumbnails.

Tests for YOGI/CORE/DIRED.

Tests for YOGI/CORE/DIRED.

Tests for YOGI/CORE/DIRED."))

(in-package :yogi-tests/core/dired)

;;; Browser

(in-suite core-suite)


;;; Code:

(defparameter *spec*
  '(("one" "a.txt" ".dot") ("two" ("deep")) "top.txt")
  "A directory with two directories in it, one of them in turn holding
another, and a file.")

(defun names (browser)
  "Return the names of the entries of BROWSER."
  (mapcar #'entry-name (listed-entries browser)))

(test a-directory-buffer-starts-at-its-place
  "A directory buffer starts where it is told, with nothing to go back to."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (is (string= root (directory-location browser)))
      (is (equal '("one" "two" "top.txt") (names browser)))
      (is (not (can-go-back-p browser)))
      (is (not (can-go-forward-p browser)))
      (is (can-go-up-p browser)))))

(test a-directory-buffer-is-a-buffer
  "A directory buffer is a buffer of the kind :DIRECTORY, labelled with
its place, and the label follows it as it moves."
  (with-temp-tree (root *spec*)
    (let ((buffer (make-directory-buffer :location root)))
      (is (typep buffer 'directory-buffer))
      (is (eq :directory (buffer-kind buffer)))
      (is (string= root (buffer-label buffer)))
      (navigate buffer (tree-path root "one"))
      (is (string= (tree-path root "one") (buffer-label buffer))))))

(test directory-buffers-keep-places-marks-and-history-apart
  "Two directory buffers, even at one place, move, mark and remember
each on its own, and take names that differ when they are registered."
  (with-temp-tree (root *spec*)
    (let ((one (make-directory-buffer :location root))
          (two (make-directory-buffer :location root)))
      (unwind-protect
           (progn
             (register-buffer one)
             (register-buffer two)
             (is (string/= (buffer-name one) (buffer-name two)))
             (is (eq one (find-buffer (buffer-name one))))
             (navigate one (tree-path root "one"))
             (mark-entry two (first (listed-entries two)))
             (is (string= root (directory-location two)))
             (is (not (can-go-back-p two)))
             (is (can-go-back-p one))
             (is (null (directory-marks one)))
             (is (= 1 (length (directory-marks two)))))
        (unregister-buffer one)
        (unregister-buffer two)))))

(test navigate-back-forward
  "Back and forward walk the history in both directions."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (is (equal '("a.txt") (names browser)))
      (navigate browser two)
      (is (string= two (directory-location browser)))
      (go-back browser)
      (is (string= one (directory-location browser)))
      (is (can-go-forward-p browser))
      (go-back browser)
      (is (string= root (directory-location browser)))
      (is (not (can-go-back-p browser)))
      (go-forward browser)
      (go-forward browser)
      (is (string= two (directory-location browser)))
      (is (not (can-go-forward-p browser))))))

(test navigate-forgets-forward
  "A new move drops the places that going back had left."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (navigate browser (tree-path root "one"))
      (go-back browser)
      (navigate browser (tree-path root "two"))
      (is (not (can-go-forward-p browser))))))

(test navigate-same-place
  "Going where the browser already is adds nothing to the history."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (navigate browser (format nil "~A/" root))
      (is (not (can-go-back-p browser))))))

(test go-up
  "Up goes to the parent, and stops at the root."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer
                    :location (tree-path root "two" "deep"))))
      (go-up browser)
      (is (string= (tree-path root "two") (directory-location browser)))
      (is (can-go-back-p browser))))
  (let ((browser (make-directory-buffer :location "/")))
    (is (not (can-go-up-p browser)))
    (go-up browser)
    (is (string= "/" (directory-location browser)))
    (is (not (can-go-back-p browser)))))

(test failed-move-changes-nothing
  "A directory that cannot be read leaves the browser where it was."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (signals unreadable-directory
        (navigate browser (tree-path root "missing")))
      (is (string= root (directory-location browser)))
      (is (equal '("one" "two" "top.txt") (names browser)))
      (is (not (can-go-back-p browser))))))

(test toggle-hidden
  "Toggling shows the dot files, and toggling again hides them."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location (tree-path root "one"))))
      (is (equal '("a.txt") (names browser)))
      (toggle-hidden browser)
      (is (equal '(".dot" "a.txt") (sort (names browser) #'string<)))
      (toggle-hidden browser)
      (is (equal '("a.txt") (names browser))))))

(test a-listing-starts-with-the-dot-entries
  "The entries . and .. come before all others, and .. is not in the
root."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location (tree-path root "one"))))
      (is (equal '("." ".." "a.txt")
                 (mapcar #'entry-name (directory-entries browser))))
      (is (string= (tree-path root "one")
                   (entry-path (first (directory-entries browser)))))
      (is (string= root (entry-path (second (directory-entries browser)))))
      (is (every #'entry-directory-p
                 (subseq (directory-entries browser) 0 2)))
      (is (equal '("a.txt") (names browser))))
    (let ((browser (make-directory-buffer :location "/")))
      (is (equal "." (entry-name (first (directory-entries browser)))))
      (is (notany (lambda (entry) (string= ".." (entry-name entry)))
                  (directory-entries browser))))))

(test the-dot-entries-are-never-marked
  "A mark or a flag on . or .. does nothing, and inverting the marks
leaves them out."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-directory-buffer :location (tree-path root "one")))
           (dot (first (directory-entries browser)))
           (parent (second (directory-entries browser))))
      (mark-entry browser dot)
      (flag-entry browser parent)
      (is (null (directory-marks browser)))
      (is (null (directory-flags browser)))
      (invert-marks browser)
      (is (equal '("a.txt")
                 (mapcar #'entry-name (marked-entries browser)))))))

(test opening-the-parent-entry-goes-up
  "Opening .. makes the parent directory the location, and . lists it
again."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location (tree-path root "one"))))
      (open-entry browser (second (directory-entries browser)))
      (is (string= root (directory-location browser)))
      (open-entry browser (first (directory-entries browser)))
      (is (string= root (directory-location browser))))))

(test refresh
  "Refresh sees what changed on disk."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location (tree-path root "one"))))
      (with-open-file (out (tree-path root "one" "new.txt")
                           :direction :output)
        (write-string "x" out))
      (is (equal '("a.txt") (names browser)))
      (refresh browser)
      (is (equal '("a.txt" "new.txt") (names browser))))))

(defun places (browser)
  "Return the paths of the places in the history of BROWSER, as an outline
of (DEPTH . PATH) pairs."
  (mapcar (lambda (pair) (cons (car pair) (node-value (cdr pair))))
          (history-outline (directory-history browser))))

(test navigate-keeps-branches
  "A move after going back starts a branch, and the old way stays."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (go-back browser)
      (navigate browser two)
      (is (equal (list (cons 0 root) (cons 1 one) (cons 1 two))
                 (places browser)))
      (go-to-place browser
                   (cdr (second
                         (history-outline (directory-history browser)))))
      (is (string= one (directory-location browser)))
      (is (equal '("a.txt") (names browser)))
      (go-back browser)
      (go-forward browser)
      (is (string= one (directory-location browser))))))

(test go-to-place-unreadable
  "A place that cannot be read is not gone to."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (one (tree-path root "one")))
      (navigate browser one)
      (go-back browser)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname one)
                                  :validate t)
      (signals unreadable-directory (go-forward browser))
      (is (string= root (directory-location browser)))
      (is (can-go-forward-p browser)))))

(test go-back-passes-over-unreadable
  "Back skips a place that is gone and lands on the one before it."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (one (tree-path root "one"))
          (two (tree-path root "two")))
      (navigate browser one)
      (navigate browser two)
      (uiop:delete-directory-tree (uiop:ensure-directory-pathname one)
                                  :validate t)
      (go-back browser)
      (is (string= root (directory-location browser)))
      (is (not (can-go-back-p browser))))))

(test make-browser-carries-on-history
  "A given history goes on from where it left off."
  (with-temp-tree (root *spec*)
    (let* ((one (tree-path root "one"))
           (history (make-history one))
           (browser (make-directory-buffer :location root :history history)))
      (is (eq history (directory-history browser)))
      (is (equal (list (cons 0 one) (cons 1 root)) (places browser)))
      (go-back browser)
      (is (string= one (directory-location browser))))))

(test make-browser-unreadable-keeps-history
  "A start that cannot be read leaves the given history alone."
  (with-temp-tree (root *spec*)
    (let ((history (make-history root)))
      (signals unreadable-directory
        (make-directory-buffer :location (tree-path root "missing")
                      :history history))
      (is (string= root (node-value (history-current history))))
      (is (equal (list (cons 0 root))
                 (mapcar (lambda (pair)
                           (cons (car pair) (node-value (cdr pair))))
                         (history-outline history)))))))

(defun entry-named (browser name)
  "Return the entry of BROWSER called NAME."
  (find name (listed-entries browser) :key #'entry-name :test #'string=))

(defun marked-names (browser)
  "Return the names of the marked entries of BROWSER."
  (mapcar #'entry-name (marked-entries browser)))

(test marks
  "Marks are set, taken off, toggled and inverted."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-directory-buffer :location root))
           (one (entry-named browser "one"))
           (top (entry-named browser "top.txt")))
      (is (null (marked-entries browser)))
      (mark-entry browser top)
      (mark-entry browser top)
      (mark-entry browser one)
      (is (equal '("one" "top.txt") (marked-names browser)))
      (is (entry-marked-p browser one))
      (unmark-entry browser one)
      (is (not (entry-marked-p browser one)))
      (toggle-mark browser one)
      (toggle-mark browser top)
      (is (equal '("one") (marked-names browser)))
      (invert-marks browser)
      (is (equal '("two" "top.txt") (marked-names browser)))
      (unmark-all browser)
      (is (null (directory-marks browser))))))

(test flags
  "An entry is plain, marked or flagged for deletion, never two of them,
and a flag goes with u and U, and is left alone by t."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-directory-buffer :location root))
           (one (entry-named browser "one"))
           (top (entry-named browser "top.txt")))
      (flag-entry browser one)
      (flag-entry browser one)
      (is (entry-flagged-p browser one))
      (is (equal '("one") (mapcar #'entry-name (flagged-entries browser))))
      (mark-entry browser one)
      (is (not (entry-flagged-p browser one)))
      (is (entry-marked-p browser one))
      (flag-entry browser one)
      (is (not (entry-marked-p browser one)))
      (invert-marks browser)
      (is (entry-flagged-p browser one))
      (is (not (entry-marked-p browser one)))
      (is (entry-marked-p browser top))
      (unmark-entry browser one)
      (is (null (directory-flags browser)))
      (flag-entry browser top)
      (unmark-all browser)
      (is (null (directory-flags browser)))
      (is (null (directory-marks browser))))))

(test flags-follow-the-place
  "Flags are dropped when the place changes, and kept on a reload for the
entries that are still there."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (flag-entry browser (entry-named browser "one"))
      (flag-entry browser (entry-named browser "top.txt"))
      (refresh browser)
      (is (= 2 (length (directory-flags browser))))
      (delete-file (tree-path root "top.txt"))
      (refresh browser)
      (is (= 1 (length (directory-flags browser))))
      (navigate browser (tree-path root "two"))
      (is (null (directory-flags browser))))))

(test arrivals
  "Entries that just arrived are neither marked nor flagged, and u, U, m
and d put an end to it."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-directory-buffer :location root))
           (one (entry-named browser "one"))
           (two (entry-named browser "two"))
           (top (entry-named browser "top.txt")))
      (mark-entry browser one)
      (flag-entry browser two)
      (arrive-entries browser (list (entry-path one) (entry-path two)
                                    (entry-path top)))
      (is (entry-arrived-p browser one))
      (is (not (entry-marked-p browser one)))
      (is (not (entry-flagged-p browser two)))
      (mark-entry browser top)
      (is (not (entry-arrived-p browser top)))
      (unmark-entry browser one)
      (is (not (entry-arrived-p browser one)))
      (is (entry-arrived-p browser two))
      (refresh browser)
      (is (entry-arrived-p browser two))
      (unmark-all browser)
      (is (null (directory-arrivals browser)))
      (arrive-entries browser (list (entry-path one)))
      (navigate browser (tree-path root "two"))
      (is (null (directory-arrivals browser))))))

(test marks-follow-the-place
  "Marks are dropped when the place changes, and kept on a reload for
the entries that are still there."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root)))
      (mark-entry browser (entry-named browser "one"))
      (mark-entry browser (entry-named browser "top.txt"))
      (refresh browser)
      (is (equal '("one" "top.txt") (marked-names browser)))
      (delete-file (tree-path root "top.txt"))
      (refresh browser)
      (is (equal '("one") (marked-names browser)))
      (navigate browser (tree-path root "two"))
      (is (null (directory-marks browser)))
      (go-back browser)
      (is (null (marked-entries browser))))))

(defvar *opened* '()
  "The names OPEN-FILE was asked to open, latest first.")

(defstruct (recording-entry (:include entry) (:copier nil))
  "An entry whose OPEN-FILE records the name instead of starting a
program.")

(defmethod open-file ((entry recording-entry))
  (push (entry-name entry) *opened*))

(test open-entry
  "A directory is entered; anything else goes to OPEN-FILE."
  (with-temp-tree (root *spec*)
    (let* ((browser (make-directory-buffer :location root))
           (dir (find "one" (listed-entries browser)
                      :key #'entry-name :test #'string=))
           (file (make-recording-entry :name "top.txt"
                                       :path (tree-path root "top.txt")))
           (*opened* '()))
      (open-entry browser file)
      (is (equal '("top.txt") *opened*))
      (is (string= root (directory-location browser)))
      (open-entry browser dir)
      (is (equal '("top.txt") *opened*))
      (is (string= (tree-path root "one") (directory-location browser))))))

(test listing-made-ahead-is-used
  "A listing made ahead of time is what the browser takes, once it goes
to that place, and another place is listed as always."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (fake (list (make-entry :name "made-up"
                                  :path (tree-path root "one" "made-up")))))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda () (navigate browser (tree-path root "one"))))
      (is (equal '("made-up") (names browser)))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda () (navigate browser (tree-path root "two"))))
      (is (equal '("deep") (names browser))))))

(test listing-made-ahead-must-agree-on-hidden
  "A listing made without the hidden entries is not used to show them."
  (with-temp-tree (root *spec*)
    (let ((browser (make-directory-buffer :location root))
          (fake (list (make-entry :name "made-up"
                                  :path (tree-path root "one" "made-up")))))
      (call-with-listing (tree-path root "one") nil fake
                         (lambda ()
                           (navigate browser (tree-path root "one"))
                           (toggle-hidden browser)))
      (is (equal '(".dot" "a.txt") (names browser))))))

;;; Format

(in-suite core-suite)


;;; Code:

(test human-size
  "Sizes are shown in decimal units."
  (is (string= "0 B" (human-size 0)))
  (is (string= "999 B" (human-size 999)))
  (is (string= "1.0 kB" (human-size 1000)))
  (is (string= "1.5 kB" (human-size 1500)))
  (is (string= "2.0 MB" (human-size 2000000)))
  (is (string= "1.0 GB" (human-size 999999999))))

(test format-mtime
  "Times are shown as year, month, day, hour and minute."
  (is (string= "1970-01-01 00:00"
               (format-mtime 2208988800 0)))
  (is (string= "2026-12-06 14:30"
               (format-mtime (encode-universal-time 0 30 14 6 12 2026 0)
                             0))))

;;; Thumbnails

(in-suite core-suite)


;;; Code:

(defstruct (copy-entry (:include entry) (:copier nil))
  "An entry whose thumbnail is a copy of the file, made by cp.")

(defstruct (broken-entry (:include entry) (:copier nil))
  "An entry whose thumbnail is made by a program that fails.")

(defmethod thumbnail-kind ((entry copy-entry))
  :copy)

(defmethod thumbnail-kind ((entry broken-entry))
  :broken)

(defmethod thumbnail-command ((kind (eql :copy)) source target size)
  (list "cp" source target))

(defmethod thumbnail-command ((kind (eql :broken)) source target size)
  (list "false"))

(defmacro with-cache-home ((dir) &body body)
  "Run BODY with XDG_CACHE_HOME set to DIR, and set it back after."
  `(let ((old (psx:getenv "XDG_CACHE_HOME")))
     (psx:setenv "XDG_CACHE_HOME" ,dir 1)
     (unwind-protect (progn ,@body)
       (if old
           (psx:setenv "XDG_CACHE_HOME" old 1)
           (psx:unsetenv "XDG_CACHE_HOME")))))

(defun slurp (path)
  "Return the content of the file PATH as a string."
  (with-open-file (in (sb-ext:parse-native-namestring path))
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(test thumbnail-kind
  "The extension says what sort of thumbnail a file gets."
  (flet ((kind (name &optional (kind :file))
           (thumbnail-kind (make-entry :name name :kind kind))))
    (is (eq :image (kind "a.png")))
    (is (eq :image (kind "A.JPG")))
    (is (eq :video (kind "clip.mp4")))
    (is (eq :pdf (kind "paper.pdf")))
    (is (null (kind "notes.txt")))
    (is (null (kind "README")))
    (is (null (kind ".png")))
    (is (null (kind "photos.png" :directory)))))

(test thumbnail-commands
  "Each sort of file names the program that makes its thumbnail."
  (let ((image (thumbnail-command :image "/a.png" "/t.png" 80))
        (video (thumbnail-command :video "/a.mp4" "/t.png" 80))
        (pdf (thumbnail-command :pdf "/a.pdf" "/t/x.part.png" 80)))
    (is (string= "ffmpeg" (first image)))
    (is (member "/a.png" image :test #'string=))
    (is (string= "/t.png" (car (last image))))
    (is (string= "ffmpegthumbnailer" (first video)))
    (is (string= "pdftoppm" (first pdf)))
    (is (string= "/t/x.part" (car (last pdf))))))

(test thumbnail-path
  "A thumbnail is named by the file, its size and its time of change."
  (with-cache-home ("/tmp/cache-home")
    (let ((a (make-entry :name "a" :path "/x/a" :size 5 :mtime 7))
          (same (make-entry :name "a" :path "/x/a" :size 5 :mtime 7))
          (changed (make-entry :name "a" :path "/x/a" :size 5 :mtime 8)))
      (is (string= (thumbnail-path a 80) (thumbnail-path same 80)))
      (is (string/= (thumbnail-path a 80) (thumbnail-path changed 80)))
      (is (string/= (thumbnail-path a 80) (thumbnail-path a 40)))
      (is (string= "/tmp/cache-home/yogi/thumbnails"
                   (thumbnail-directory)))
      (is (eql 0 (search (thumbnail-directory) (thumbnail-path a 80)))))))

(test make-thumbnail
  "A thumbnail is made once, kept, and found again."
  (with-temp-tree (root '(("src.txt" . "four") ("cache")))
    (with-cache-home ((tree-path root "cache"))
      (let ((entry (make-copy-entry :name "src.txt"
                                    :path (tree-path root "src.txt")
                                    :size 4 :mtime 1)))
        (is (null (cached-thumbnail entry 80)))
        (let ((path (make-thumbnail entry 80)))
          (is (string= (thumbnail-path entry 80) path))
          (is (string= "four" (slurp path)))
          (is (string= path (cached-thumbnail entry 80)))
          (is (string= path (make-thumbnail entry 80))))))))

(test make-thumbnail-failure
  "A failed thumbnail leaves nothing behind and is not tried again."
  (with-temp-tree (root '(("src.txt" . "four") ("cache")))
    (with-cache-home ((tree-path root "cache"))
      (let ((entry (make-broken-entry :name "src.txt"
                                      :path (tree-path root "src.txt")
                                      :size 4 :mtime 1)))
        (is (null (make-thumbnail entry 80)))
        (is (null (cached-thumbnail entry 80)))
        (is (null (make-thumbnail entry 80)))))))

(test make-thumbnail-no-kind
  "A file that gets no thumbnail makes no program run."
  (with-temp-tree (root '(("src.txt" . "four") ("cache")))
    (with-cache-home ((tree-path root "cache"))
      (is (null (make-thumbnail
                 (make-entry :name "src.txt"
                             :path (tree-path root "src.txt"))
                 80))))))

(test request-thumbnail
  "A requested thumbnail is made in the background and handed back."
  (with-temp-tree (root '(("src.txt" . "four") ("cache")))
    (with-cache-home ((tree-path root "cache"))
      (let ((entry (make-copy-entry :name "src.txt"
                                    :path (tree-path root "src.txt")
                                    :size 4 :mtime 1))
            (done (bt2:make-semaphore))
            (result :none))
        (request-thumbnail entry 80
                           (lambda (path)
                             (setf result path)
                             (bt2:signal-semaphore done)))
        (is (bt2:wait-on-semaphore done :timeout 20))
        (is (string= (thumbnail-path entry 80) result))))))

(test a-directory-buffer-is-labelled-with-a-tilde-for-home
  "The label of a directory in the home directory starts with ~."
  (is (string= "~" (buffer-label
                    (make-directory-buffer :location (home-directory))))))

(test the-point-stays-on-its-entry-when-a-directory-is-listed-again
  "After a new listing the point is on the entry it was on, as in Emacs, or
at its place when that entry is gone, or at the last place when there are
fewer."
  (flet ((entries (&rest names)
           (mapcar (lambda (name) (make-entry :name name :path name))
                   names)))
    (is (= 2 (restore-place (entries "a" "b" "c" "e") "c" 1)))
    (is (= 1 (restore-place (entries "a" "c") "e" 1)))
    (is (= 1 (restore-place (entries "a" "c") "e" 4)))
    (is (= 0 (restore-place (entries "a" "c") nil nil)))
    (is (null (restore-place '() "a" 0)))))

(defparameter *sorting-spec*
  '("b" "c" ("a") ("z") "d.txt" "e.txt")
  "Two directories, a and z, and the files b, c, d.txt and e.txt.")

(test a-directory-is-sorted-by-name-and-the-other-way-round
  "Directories come first in both orders, and the entries . and ..
stay on top."
  (with-temp-tree (root *sorting-spec*)
    (let ((browser (make-directory-buffer :location root)))
      (is (eq :name (directory-order browser)))
      (is (equal '("a" "z" "b" "c" "d.txt" "e.txt") (names browser)))
      (sort-directory browser :name-reverse)
      (is (equal '("z" "a" "e.txt" "d.txt" "c" "b") (names browser)))
      (is (equal '("." "..")
                 (mapcar #'entry-name
                         (subseq (directory-entries browser) 0 2))))
      (sort-directory browser :name)
      (is (equal '("a" "z" "b" "c" "d.txt" "e.txt") (names browser))))))

(test a-directory-is-sorted-by-its-marks-flags-and-arrivals
  "The entries that are marked, flagged or arrived come first in their
order, each group by name, and the order stays when the directory is
listed again or another is gone to."
  (with-temp-tree (root *sorting-spec*)
    (let ((browser (make-directory-buffer :location root)))
      (flet ((entry (name)
               (find name (listed-entries browser)
                     :key #'entry-name :test #'string=)))
        (mark-entry browser (entry "e.txt"))
        (mark-entry browser (entry "c"))
        (flag-entry browser (entry "z"))
        (arrive-entries browser (list (entry-path (entry "d.txt"))))
        (sort-directory browser :marked)
        (is (equal '("c" "e.txt" "a" "z" "b" "d.txt") (names browser)))
        (sort-directory browser :flagged)
        (is (equal '("z" "a" "b" "c" "d.txt" "e.txt") (names browser)))
        (sort-directory browser :arrived)
        (is (equal '("d.txt" "a" "z" "b" "c" "e.txt") (names browser)))
        (sort-directory browser :marked)
        (refresh browser)
        (is (eq :marked (directory-order browser)))
        (is (equal '("c" "e.txt" "a" "z" "b" "d.txt") (names browser)))
        (signals error (sort-directory browser :size))))))
