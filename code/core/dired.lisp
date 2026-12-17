(defpackage :yogi/core/dired
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
  (:import-from :yogi/core/files
                #:home-directory
                #:normalize-path
                #:parent-directory
                #:entry
                #:entry-directory-p
                #:entry-path
                #:list-directory
                #:unreadable-directory
                #:entry-mtime
                #:entry-name
                #:entry-size
                #:cache-directory)
  (:import-from :yogi/core/history
                #:can-step-back-p
                #:can-step-forward-p
                #:history-current
                #:jump-to
                #:make-history
                #:node-active
                #:node-parent
                #:node-path
                #:step-forward
                #:visit)
  (:export #:browser
           #:make-browser
           #:browser-location
           #:browser-entries
           #:browser-history
           #:browser-marks
           #:browser-show-hidden-p
           #:navigate
           #:go-up
           #:go-back
           #:go-forward
           #:go-to-place
           #:refresh
           #:call-with-listing
           #:toggle-hidden
           #:can-go-up-p
           #:can-go-back-p
           #:can-go-forward-p
           #:entry-marked-p
           #:marked-entries
           #:mark-entry
           #:unmark-entry
           #:toggle-mark
           #:unmark-all
           #:invert-marks
           #:open-entry
           #:open-file
           #:human-size
           #:format-mtime
           #:thumbnail-kind
           #:thumbnail-command
           #:thumbnail-directory
           #:thumbnail-path
           #:cached-thumbnail
           #:make-thumbnail
           #:request-thumbnail)
  (:documentation "What a directory browser shows: the browser, sizes and
times as text, and thumbnails.

Where a user is in the file system, and the places
visited on the way, kept as a tree (see YOGI/CORE/HISTORY): everything a
file manager window needs to know that is not about drawing.

A move that fails, because the directory cannot be read, signals
YOGI/CORE/FILES:UNREADABLE-DIRECTORY and leaves the browser as it was.

Sizes and times as the short text a listing shows.

Small pictures of images, PDFs and videos, made by
programs the user already has and kept in a cache.

A thumbnail is made once for a file as it is, so a file that changes
gets a new one. Making one takes a while, so REQUEST-THUMBNAIL does it in
worker threads and calls back when it is done.

What is made, and how, is up to two generics: THUMBNAIL-KIND says what
sort of thumbnail a file gets, and THUMBNAIL-COMMAND says which program
makes it. Define methods to add a sort of file."))

(in-package :yogi/core/dired)

;;; Browser

(defstruct (browser (:constructor %make-browser) (:copier nil))
  "The state of one file manager window. LOCATION is the directory shown
and ENTRIES what it holds. HISTORY is the tree of places visited, and
its current place is always LOCATION. MARKS are the paths of the entries
the user has marked. SHOW-HIDDEN-P says whether entries that start with
a dot are listed."
  (location "/" :type string)
  (entries '() :type list)
  (history nil :read-only t)
  (marks '() :type list)
  (show-hidden-p nil))

(defun make-browser (&key (location (home-directory)) show-hidden-p
                       history)
  "Return a browser at LOCATION, which defaults to the home directory.
HISTORY is a history to carry on, say one loaded from a file; LOCATION is
visited from where it left off. Without one, the history starts at
LOCATION. Signal UNREADABLE-DIRECTORY when LOCATION cannot be read, and
leave HISTORY as it was."
  (let* ((location (normalize-path location))
         (entries (list-directory location :show-hidden show-hidden-p)))
    (%make-browser :location location
                   :entries entries
                   :history (visit (or history (make-history location))
                                   location)
                   :show-hidden-p show-hidden-p)))

(defvar *listing* nil
  "A listing made ahead of time, as a list of the directory, whether it
shows hidden entries, and the entries, or NIL. See CALL-WITH-LISTING.")

(defun call-with-listing (location show-hidden entries function)
  "Call FUNCTION, with the listing ENTRIES of the directory LOCATION,
made with SHOW-HIDDEN, at hand for the first browser that goes there.
Listing a directory can take long, so a window lists it on a thread and
then lets the browser move, which does not have to wait for the disk. A
move to some other place lists it as it always did. Return what FUNCTION
returns."
  (let ((*listing* (list location (and show-hidden t) entries)))
    (funcall function)))

(defun listing-of (location show-hidden)
  "Return the entries of the directory LOCATION: those that were listed
ahead of time for it with the same SHOW-HIDDEN, or else a listing made
now. Signal UNREADABLE-DIRECTORY when it cannot be read."
  (if (and *listing*
           (string= location (first *listing*))
           (eq (and show-hidden t) (second *listing*)))
      (third *listing*)
      (list-directory location :show-hidden show-hidden)))

(defun load-location (browser location
                      &key (show-hidden (browser-show-hidden-p browser)))
  "Make LOCATION the place of BROWSER, listed with SHOW-HIDDEN. The marks
are dropped when LOCATION is another place than before, and when it is
the same, kept for the entries still listed. Nothing changes when
LOCATION cannot be read."
  (let ((entries (listing-of location show-hidden))
        (same (string= location (browser-location browser))))
    (setf (browser-marks browser)
          (and same
               (remove-if-not (lambda (path)
                                (find path entries :key #'entry-path
                                                   :test #'string=))
                              (browser-marks browser)))
          (browser-location browser) location
          (browser-entries browser) entries
          (browser-show-hidden-p browser) show-hidden)
    browser))

(defun can-go-up-p (browser)
  "True when the location of BROWSER has a parent directory."
  (string/= (browser-location browser) "/"))

(defun can-go-back-p (browser)
  "True when there is a place to go back to."
  (can-step-back-p (browser-history browser)))

(defun can-go-forward-p (browser)
  "True when going back has left a place to go forward to."
  (can-step-forward-p (browser-history browser)))

(defun refresh (browser)
  "List the location of BROWSER again, to see what changed on disk.
Return BROWSER."
  (load-location browser (browser-location browser)))

(defun navigate (browser path)
  "Go to the directory PATH, a new branch of the history unless it has
been gone to from here before. Going to where BROWSER already is only
lists it again. Return BROWSER."
  (let ((location (normalize-path path)))
    (if (string= location (browser-location browser))
        (refresh browser)
        (progn (load-location browser location)
               (visit (browser-history browser) location)))
    browser))

(defun go-up (browser)
  "Go to the directory that holds the location of BROWSER, unless that is
the root. Return BROWSER."
  (if (can-go-up-p browser)
      (navigate browser (parent-directory (browser-location browser)))
      browser))

(defun go-to-place (browser place)
  "Go to PLACE, a place in the history of BROWSER, from any branch.
Nothing changes when it cannot be read. Return BROWSER."
  (load-location browser (node-path place))
  (jump-to (browser-history browser) place)
  browser)

(defun go-back (browser)
  "Go to the place that this one was reached from, if any. A place that
cannot be read any more, such as a drive that was taken out, is passed
over for the one before it. Return BROWSER."
  (loop :for place := (node-parent (history-current
                                    (browser-history browser)))
          :then (node-parent place)
        :while place
        :do (handler-case (progn (go-to-place browser place)
                                 (return))
              (unreadable-directory ())))
  browser)

(defun go-forward (browser)
  "Undo a GO-BACK, if there is one to undo. Nothing changes when that
place cannot be read. Return BROWSER."
  (when (can-go-forward-p browser)
    (go-to-place browser (node-active (history-current
                                       (browser-history browser)))))
  browser)

(defun toggle-hidden (browser)
  "List entries that start with a dot if they were left out, and leave
them out if they were listed. Return BROWSER."
  (load-location browser (browser-location browser)
                 :show-hidden (not (browser-show-hidden-p browser))))


;;; Marks

(defun entry-marked-p (browser entry)
  "True when ENTRY is marked in BROWSER."
  (and (member (entry-path entry) (browser-marks browser)
               :test #'string=)
       t))

(defun mark-entry (browser entry)
  "Mark ENTRY, if it is not marked. Return BROWSER."
  (pushnew (entry-path entry) (browser-marks browser) :test #'string=)
  browser)

(defun unmark-entry (browser entry)
  "Take the mark off ENTRY, if it has one. Return BROWSER."
  (setf (browser-marks browser)
        (remove (entry-path entry) (browser-marks browser)
                :test #'string=))
  browser)

(defun toggle-mark (browser entry)
  "Mark ENTRY if it is not marked, else take its mark off. Return
BROWSER."
  (if (entry-marked-p browser entry)
      (unmark-entry browser entry)
      (mark-entry browser entry)))

(defun unmark-all (browser)
  "Take every mark off. Return BROWSER."
  (setf (browser-marks browser) '())
  browser)

(defun invert-marks (browser)
  "Mark the entries that are not marked and take the marks off the ones
that are. Return BROWSER."
  (setf (browser-marks browser)
        (loop :for entry :in (browser-entries browser)
              :unless (entry-marked-p browser entry)
                :collect (entry-path entry)))
  browser)

(defun marked-entries (browser)
  "Return the marked entries of BROWSER, in the order they are listed."
  (remove-if-not (lambda (entry) (entry-marked-p browser entry))
                 (browser-entries browser)))


;;; Extension Points

(defgeneric open-entry (browser entry)
  (:documentation "Do what a double click on ENTRY does in BROWSER.
A directory becomes the location; anything else goes to OPEN-FILE.
Define a method to change what some kind of entry does."))

(defgeneric open-file (entry)
  (:documentation "Open the file ENTRY with the program the desktop has
chosen for it. The value is of no use. Define a method to open some
kind of entry another way."))

(defmethod open-entry (browser (entry entry))
  (if (entry-directory-p entry)
      (navigate browser (entry-path entry))
      (open-file entry))
  browser)

(defmethod open-file ((entry entry))
  (uiop:launch-program (list "xdg-open" (entry-path entry))
                       :input nil :output nil :error-output nil)
  nil)

;;; Format

(defparameter *size-units* '("B" "kB" "MB" "GB" "TB" "PB")
  "The names of the units of HUMAN-SIZE, each a thousand times the last.")

(defun human-size (bytes)
  "Return BYTES as short text in decimal units, such as 532 B, 1.5 kB or
2.0 MB, with one decimal place from a kilobyte up."
  (if (< bytes 1000)
      (format nil "~D B" bytes)
      (loop :for (unit . more) :on (rest *size-units*)
            :for scale := 1000 :then (* scale 1000)
            :for tenths := (floor (+ (* bytes 10) (floor scale 2)) scale)
            :when (or (< tenths 10000) (null more))
              :return (format nil "~D.~D ~A"
                              (floor tenths 10) (mod tenths 10) unit))))

(defun format-mtime (universal-time &optional time-zone)
  "Return UNIVERSAL-TIME as text like 2026-12-06 14:30. TIME-ZONE is the
number of hours west of Greenwich, and defaults to the local one."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal-time time-zone)
    (declare (ignore second))
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
            year month day hour minute)))

;;; Thumbnails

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
