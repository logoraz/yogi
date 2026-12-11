(defpackage :yogi/tests/base/thumbnails
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/base/files
                #:entry
                #:make-entry)
  (:import-from :yogi/base/thumbnails
                #:cached-thumbnail
                #:make-thumbnail
                #:request-thumbnail
                #:thumbnail-command
                #:thumbnail-directory
                #:thumbnail-kind
                #:thumbnail-path)
  (:documentation "Tests for YOGI/BASE/THUMBNAILS."))

(in-package :yogi/tests/base/thumbnails)

(in-suite base-suite)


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
