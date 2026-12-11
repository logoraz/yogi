(defpackage :yogi/base/thumbnails
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
  (:import-from :yogi/base/files
                #:entry
                #:entry-directory-p
                #:entry-mtime
                #:entry-name
                #:entry-path
                #:entry-size)
  (:import-from :yogi/base/paths
                #:cache-directory)
  (:export #:thumbnail-kind
           #:thumbnail-command
           #:thumbnail-directory
           #:thumbnail-path
           #:cached-thumbnail
           #:make-thumbnail
           #:request-thumbnail)
  (:documentation "Small pictures of images, PDFs and videos, made by
programs the user already has and kept in a cache.

A thumbnail is made once for a file as it is, so a file that changes
gets a new one. Making one takes a while, so REQUEST-THUMBNAIL does it in
worker threads and calls back when it is done.

What is made, and how, is up to two generics: THUMBNAIL-KIND says what
sort of thumbnail a file gets, and THUMBNAIL-COMMAND says which program
makes it. Define methods to add a sort of file."))

(in-package :yogi/base/thumbnails)


;;; Code:

(defparameter *extensions*
  '((:image "png" "jpg" "jpeg" "jpe" "gif" "webp" "bmp" "tif" "tiff")
    (:video "mp4" "mkv" "webm" "avi" "mov" "m4v" "mpg" "mpeg" "wmv"
     "flv" "ogv")
    (:pdf "pdf"))
  "The sorts of file that get a thumbnail, each with the extensions that
name it, in lower case.")

(defgeneric thumbnail-kind (entry)
  (:documentation "Return the sort of thumbnail ENTRY gets, such as
:IMAGE, :VIDEO or :PDF, or NIL when it gets none. The sort tells
THUMBNAIL-COMMAND which program to run."))

(defgeneric thumbnail-command (kind source target size)
  (:documentation "Return the program and the arguments, as a list of
strings, that make a thumbnail of the file SOURCE, of sort KIND. The
thumbnail is a PNG named TARGET, with no side longer than SIZE pixels."))

(defmethod thumbnail-kind ((entry entry))
  (let* ((name (entry-name entry))
         (dot (position #\. name :from-end t)))
    (when (and dot (plusp dot) (not (entry-directory-p entry)))
      (let ((extension (string-downcase (subseq name (1+ dot)))))
        (car (find-if (lambda (sort)
                        (member extension (cdr sort) :test #'string=))
                      *extensions*))))))

(defmethod thumbnail-command ((kind (eql :image)) source target size)
  (list "ffmpeg" "-nostdin" "-loglevel" "error" "-y" "-i" source
        "-vf" (format nil "scale=~D:~D:force_original_aspect_ratio=decrease"
                      size size)
        "-frames:v" "1" "-update" "1" target))

(defmethod thumbnail-command ((kind (eql :video)) source target size)
  (list "ffmpegthumbnailer" "-i" source "-o" target
        "-s" (princ-to-string size) "-c" "png"))

(defmethod thumbnail-command ((kind (eql :pdf)) source target size)
  (list "pdftoppm" "-png" "-singlefile" "-f" "1" "-l" "1"
        "-scale-to" (princ-to-string size)
        source (subseq target 0 (- (length target) (length ".png")))))


;;; The Cache

(defun thumbnail-directory ()
  "Return the directory that holds the thumbnails, which is in the cache
directory of yogi."
  (concatenate 'string (cache-directory) "/thumbnails"))

(defun thumbnail-key (entry)
  "Return text that names ENTRY as it is now: where it is, how big and
when it was changed."
  (format nil "~A~%~D~%~D"
          (entry-path entry) (entry-size entry) (entry-mtime entry)))

(defun thumbnail-stem (entry size)
  "Return the name of the thumbnail of ENTRY at SIZE, without an
extension."
  (format nil "~A/~D/~(~{~2,'0X~}~)"
          (thumbnail-directory) size
          (coerce (sb-md5:md5sum-string (thumbnail-key entry)) 'list)))

(defun thumbnail-path (entry size)
  "Return the name of the file that holds, or will hold, the thumbnail of
ENTRY at SIZE."
  (concatenate 'string (thumbnail-stem entry size) ".png"))

(defun file-exists-p (path)
  "True when PATH names something that exists."
  (and (ignore-errors (psx:stat path)) t))

(defun cached-thumbnail (entry size)
  "Return the name of the thumbnail of ENTRY at SIZE if it has been made,
else NIL."
  (let ((path (thumbnail-path entry size)))
    (and (file-exists-p path) path)))

(defun make-directories (path)
  "Make the directory PATH and the ones above it that are missing."
  (ensure-directories-exist
   (sb-ext:parse-native-namestring (concatenate 'string path "/"))))

(defun touch (path)
  "Make the empty file PATH."
  (with-open-file (out (sb-ext:parse-native-namestring path)
                       :direction :output :if-exists :supersede)
    (declare (ignore out))))

(defun run-quietly (command)
  "Run the program and arguments COMMAND and return true when it ends
well, whatever it says. A program that is not there is the same as one
that fails."
  (handler-case
      (eql 0 (nth-value 2 (uiop:run-program command
                                            :ignore-error-status t
                                            :input nil
                                            :output nil
                                            :error-output nil)))
    (error () nil)))

(defun make-thumbnail (entry size)
  "Return the name of the thumbnail of ENTRY at SIZE, making it first if
need be, or NIL when ENTRY gets none or the program could not make it.
A failure is remembered, so the program is not run again for the same
file."
  (let ((kind (thumbnail-kind entry)))
    (when kind
      (let* ((stem (thumbnail-stem entry size))
             (final (concatenate 'string stem ".png"))
             (failed (concatenate 'string stem ".failed"))
             (part (concatenate 'string stem ".part.png")))
        (cond ((file-exists-p final) final)
              ((file-exists-p failed) nil)
              (t (make-directories (directory-namestring-of final))
                 (cond ((and (run-quietly
                              (thumbnail-command kind (entry-path entry)
                                                 part size))
                             (file-exists-p part))
                        (psx:rename part final)
                        final)
                       (t (ignore-errors (psx:unlink part))
                          (ignore-errors (touch failed))
                          nil))))))))

(defun directory-namestring-of (path)
  "Return the part of the name PATH before its last slash."
  (subseq path 0 (position #\/ path :from-end t)))


;;; Workers

(defparameter *worker-count* 3
  "How many thumbnails are made at the same time.")

(defvar *jobs* '()
  "The thumbnails waiting to be made, the one asked for last first,
since that is the one on screen.")

(defvar *lock* (bt2:make-lock :name "yogi thumbnails")
  "Guards *JOBS* and *WORKERS*.")

(defvar *wakeup* (bt2:make-condition-variable :name "yogi thumbnails")
  "Tells a worker that there is a job.")

(defvar *workers* '()
  "The threads that make thumbnails, once there are any.")

(defun next-job ()
  "Wait for a job and return it."
  (bt2:with-lock-held (*lock*)
    (loop :until *jobs*
          :do (bt2:condition-wait *wakeup* *lock*))
    (pop *jobs*)))

(defun work ()
  "Make the thumbnails that are asked for, for ever."
  (loop (funcall (next-job))))

(defun start-workers ()
  "Start the worker threads unless they are running. The caller holds
*LOCK*."
  (unless *workers*
    (setf *workers*
          (loop :repeat *worker-count*
                :collect (bt2:make-thread #'work :name "yogi thumbnail")))))

(defun request-thumbnail (entry size function)
  "Make the thumbnail of ENTRY at SIZE in a worker thread, and then call
FUNCTION in that thread with its name, or with NIL when there is none.
Return at once. Do not touch a widget in FUNCTION; hand the work to the
main thread."
  (let ((job (lambda ()
               (funcall function
                        (handler-case (make-thumbnail entry size)
                          (error () nil))))))
    (bt2:with-lock-held (*lock*)
      (start-workers)
      (push job *jobs*)
      (bt2:condition-notify *wakeup*))))
