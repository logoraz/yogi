(defpackage :yogi/core/dired
  (:use :cl)
  (:local-nicknames (:bt2 :bordeaux-threads-2)
                    (:psx :sb-posix))
  (:import-from :yogi/core/files
                #:abbreviate-home
                #:home-directory
                #:shorten-path
                #:normalize-path
                #:parent-directory
                #:entry
                #:entry-directory-p
                #:entry<
                #:dot-entry-p
                #:make-entry
                #:stat-entry
                #:entry-path
                #:list-directory
                #:unreadable-directory
                #:entry-mtime
                #:entry-name
                #:entry-size
                #:cache-directory)
  (:import-from :yogi/core/buffer
                #:buffer
                #:buffer-kind
                #:buffer-label
                #:notify-buffers)
  (:import-from :yogi/core/history
                #:can-step-back-p
                #:can-step-forward-p
                #:history-current
                #:jump-to
                #:make-history
                #:node-active
                #:node-parent
                #:node-value
                #:step-forward
                #:visit)
  (:export #:directory-buffer
           #:make-directory-buffer
           #:directory-location
           #:directory-entries
           #:listed-entries
           #:directory-history
           #:directory-marks
           #:directory-flags
           #:directory-arrivals
           #:directory-show-hidden-p
           #:directory-order
           #:*sort-orders*
           #:sort-directory
           #:navigate
           #:go-up
           #:go-back
           #:go-forward
           #:go-to-place
           #:refresh
           #:restore-place
           #:call-with-listing
           #:toggle-hidden
           #:can-go-up-p
           #:can-go-back-p
           #:can-go-forward-p
           #:entry-marked-p
           #:entry-flagged-p
           #:entry-arrived-p
           #:arrive-entries
           #:flag-entry
           #:flagged-entries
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
  (:documentation "What a directory shows: the directory buffer, sizes and
times as text, and thumbnails.

A DIRECTORY-BUFFER holds where a user is in the file system, and the
places visited on the way, kept as a tree (see YOGI/CORE/HISTORY):
everything a file manager window needs to know that is not about
drawing.

A move that fails, because the directory cannot be read, signals
YOGI/CORE/FILES:UNREADABLE-DIRECTORY and leaves the buffer as it was.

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

(defclass directory-buffer (buffer)
  ((location :initarg :location :accessor directory-location
             :initform "/" :type string
             :documentation "The directory shown.")
   (entries :initarg :entries :accessor directory-entries :initform '()
            :type list
            :documentation "What the directory holds.")
   (history :initarg :history :reader directory-history
            :documentation "The tree of places visited, whose current
place is always the location.")
   (marks :initform '() :accessor directory-marks :type list
          :documentation "The paths of the entries the user has marked.")
   (flags :initform '() :accessor directory-flags :type list
          :documentation "The paths of the entries the user has flagged
for deletion, which are not marked.")
   (arrivals :initform '() :accessor directory-arrivals :type list
             :documentation "The paths of the entries that were just
moved or copied here, which are neither marked nor flagged.")
   (order :initform :name :accessor directory-order
          :documentation "How the entries are listed: one of
*SORT-ORDERS*. It stays when the directory shown is another.")
   (show-hidden-p :initarg :show-hidden-p :initform nil
                  :accessor directory-show-hidden-p
                  :documentation "True when entries that start with a dot
are listed."))
  (:documentation "A listing of a directory, as it is moved about: the
real store of what a pane shows when it browses. Every directory buffer
has its own place, history and marks, so many may be open at once."))

(defmethod buffer-kind ((buffer directory-buffer))
  :directory)

(defparameter *label-limit* 32
  "The length from which the label of a directory has its first segments
cut to a character.")

(defmethod buffer-label ((buffer directory-buffer))
  (shorten-path (abbreviate-home (directory-location buffer))
                *label-limit*))

(defun make-directory-buffer (&key (location (home-directory))
                                show-hidden-p history (name "dired"))
  "Return a directory buffer called NAME at LOCATION, which defaults to
the home directory. HISTORY is a history to carry on, say one loaded from
a file; LOCATION is visited from where it left off. Without one, the
history starts at LOCATION. Signal UNREADABLE-DIRECTORY when LOCATION
cannot be read, and leave HISTORY as it was. The buffer is not
registered."
  (let* ((location (normalize-path location))
         (entries (with-dot-entries
                   location
                   (list-directory location :show-hidden show-hidden-p))))
    (make-instance 'directory-buffer
                   :name name
                   :location location
                   :entries entries
                   :history (visit (or history (make-history location))
                                   location)
                   :show-hidden-p show-hidden-p)))

(defvar *listing* nil
  "A listing made ahead of time, as a list of the directory, whether it
shows hidden entries, and the entries, or NIL. See CALL-WITH-LISTING.")

(defun call-with-listing (location show-hidden entries function)
  "Call FUNCTION, with the listing ENTRIES of the directory LOCATION,
made with SHOW-HIDDEN, at hand for the first dir that goes there.
Listing a directory can take long, so a window lists it on a thread and
then lets the dir move, which does not have to wait for the disk. A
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

(defun with-dot-entries (location entries)
  "Return ENTRIES with the entries . and .. in front of them, for the
directory LOCATION and the one that holds it, as a listing of Emacs has, so
that the point can go to them and open them. There is no .. in the root.
They have the size and the time of the directories they stand for."
  (flet ((dot (name path)
           (let* ((cut (position #\/ path :from-end t))
                  (own (and cut
                            (ignore-errors
                             (stat-entry (if (zerop cut)
                                             "/"
                                             (subseq path 0 cut))
                                         (subseq path (1+ cut)))))))
             (make-entry :name name :path path :kind :directory
                         :size (if own (entry-size own) 0)
                         :mtime (if own (entry-mtime own) 0)))))
    (append (list (dot "." location))
            (and (string/= location "/")
                 (list (dot ".." (parent-directory location))))
            entries)))

(defparameter *sort-orders*
  '(:name :name-reverse :marked :flagged :arrived)
  "The orders a directory can be listed in. Directories come first in
all of them, and the entries . and .. before. :NAME is by name without
regard to case, :NAME-REVERSE the other way round, and the others put
first the entries that are marked, flagged for deletion, or have just
arrived by a move or a copy, each group by name.")

(defun sort-listing (dir entries)
  "Return ENTRIES, the listing of DIR, in the order DIR has, with the
entries . and .. kept in front. The marks, flags and arrivals that DIR
has now decide the order that goes by them."
  (let ((dots (remove-if-not #'dot-entry-p entries))
        (others (remove-if #'dot-entry-p entries)))
    (flet ((by-name (list)
             (stable-sort (copy-list list) #'entry<))
           (grouped (predicate)
             (let ((named (stable-sort (copy-list others) #'entry<)))
               (append (remove-if-not predicate named)
                       (remove-if predicate named)))))
      (append dots
              (ecase (directory-order dir)
                (:name (by-name others))
                (:name-reverse
                 (stable-sort (copy-list others)
                              (lambda (a b)
                                (if (eq (entry-directory-p a)
                                        (entry-directory-p b))
                                    (entry< b a)
                                    (entry-directory-p a)))))
                (:marked (grouped (lambda (entry)
                                    (entry-marked-p dir entry))))
                (:flagged (grouped (lambda (entry)
                                     (entry-flagged-p dir entry))))
                (:arrived (grouped (lambda (entry)
                                     (entry-arrived-p dir entry)))))))))

(defun sort-directory (dir order)
  "List DIR in ORDER, one of *SORT-ORDERS*, from now on and for the
entries it has. The order by marks is worked out now, and again when the
directory is listed again, not each time an entry is marked, so the rows
do not move under the cursor. Return DIR."
  (unless (member order *sort-orders*)
    (error "Unknown order ~S" order))
  (setf (directory-order dir) order
        (directory-entries dir) (sort-listing dir (directory-entries dir)))
  dir)

(defun listed-entries (dir)
  "Return the entries of DIR that are files and directories, which are
not the entries . and .. that the listing starts with."
  (remove-if #'dot-entry-p (directory-entries dir)))

(defun load-location (dir location
                      &key (show-hidden (directory-show-hidden-p dir)))
  "Make LOCATION the place of DIR, listed with SHOW-HIDDEN. The marks,
the flags and the arrivals are dropped when LOCATION is another place than
before, and when it is the same, the marks and the flags are kept for the
entries still listed, and the arrivals for all, as the entries that just
arrived may not be listed yet. Nothing changes when LOCATION cannot be
read."
  (let ((entries (with-dot-entries location
                         (listing-of location show-hidden)))
        (same (string= location (directory-location dir))))
    (flet ((still-listed (paths)
             (and same
                  (remove-if-not (lambda (path)
                                   (find path entries :key #'entry-path
                                                      :test #'string=))
                                 paths))))
      (setf (directory-flags dir) (still-listed (directory-flags dir))))
    (setf (directory-arrivals dir)
          (and same (directory-arrivals dir)))
    (setf (directory-marks dir)
          (and same
               (remove-if-not (lambda (path)
                                (find path entries :key #'entry-path
                                                   :test #'string=))
                              (directory-marks dir)))
          (directory-location dir) location
          (directory-show-hidden-p dir) show-hidden)
    (setf (directory-entries dir) (sort-listing dir entries))
    ;; The list of buffers names each directory by where it is.
    (unless same
      (notify-buffers))
    dir))

(defun can-go-up-p (dir)
  "True when the location of DIR has a parent directory."
  (string/= (directory-location dir) "/"))

(defun can-go-back-p (dir)
  "True when there is a place to go back to."
  (can-step-back-p (directory-history dir)))

(defun can-go-forward-p (dir)
  "True when going back has left a place to go forward to."
  (can-step-forward-p (directory-history dir)))

(defun refresh (dir)
  "List the location of DIR again, to see what changed on disk.
Return DIR."
  (load-location dir (directory-location dir)))

(defun restore-place (entries name place)
  "Return where the point goes when ENTRIES are listed again and it was at
PLACE, on the entry called NAME: on that entry if it is still there, as in
Emacs, and at PLACE otherwise, or at the last place when there are fewer.
Return NIL when there are no entries."
  (when (plusp (length entries))
    (or (and name (position name entries :key #'entry-name
                                         :test #'string=))
        (min (or place 0) (1- (length entries))))))

(defun navigate (dir path)
  "Go to the directory PATH, a new branch of the history unless it has
been gone to from here before. Going to where DIR already is only
lists it again. Return DIR."
  (let ((location (normalize-path path)))
    (if (string= location (directory-location dir))
        (refresh dir)
        (progn (load-location dir location)
               (visit (directory-history dir) location)))
    dir))

(defun go-up (dir)
  "Go to the directory that holds the location of DIR, unless that is
the root. Return DIR."
  (if (can-go-up-p dir)
      (navigate dir (parent-directory (directory-location dir)))
      dir))

(defun go-to-place (dir place)
  "Go to PLACE, a place in the history of DIR, from any branch.
Nothing changes when it cannot be read. Return DIR."
  (load-location dir (node-value place))
  (jump-to (directory-history dir) place)
  dir)

(defun go-back (dir)
  "Go to the place that this one was reached from, if any. A place that
cannot be read any more, such as a drive that was taken out, is passed
over for the one before it. Return DIR."
  (loop :for place := (node-parent (history-current
                                    (directory-history dir)))
          :then (node-parent place)
        :while place
        :do (handler-case (progn (go-to-place dir place)
                                 (return))
              (unreadable-directory ())))
  dir)

(defun go-forward (dir)
  "Undo a GO-BACK, if there is one to undo. Nothing changes when that
place cannot be read. Return DIR."
  (when (can-go-forward-p dir)
    (go-to-place dir (node-active (history-current
                                       (directory-history dir)))))
  dir)

(defun toggle-hidden (dir)
  "List entries that start with a dot if they were left out, and leave
them out if they were listed. Return DIR."
  (load-location dir (directory-location dir)
                 :show-hidden (not (directory-show-hidden-p dir))))


;;; Marks

(defun entry-marked-p (dir entry)
  "True when ENTRY is marked in DIR."
  (and (member (entry-path entry) (directory-marks dir)
               :test #'string=)
       t))

;; An entry is plain, marked, flagged for deletion or just arrived, never
;; two of them.

(defun mark-entry (dir entry)
  "Mark ENTRY, if it is not marked, and take its flag and its arrival
off. An entry . or .. is never marked. Return DIR."
  (unless (dot-entry-p entry)
    (setf (directory-flags dir)
          (remove (entry-path entry) (directory-flags dir)
                  :test #'string=)
          (directory-arrivals dir)
          (remove (entry-path entry) (directory-arrivals dir)
                  :test #'string=))
    (pushnew (entry-path entry) (directory-marks dir) :test #'string=))
  dir)

(defun unmark-entry (dir entry)
  "Take the mark, the flag or the arrival off ENTRY, if it has one.
Return DIR."
  (setf (directory-marks dir)
        (remove (entry-path entry) (directory-marks dir)
                :test #'string=)
        (directory-flags dir)
        (remove (entry-path entry) (directory-flags dir)
                :test #'string=)
        (directory-arrivals dir)
        (remove (entry-path entry) (directory-arrivals dir)
                :test #'string=))
  dir)

(defun toggle-mark (dir entry)
  "Mark ENTRY if it is not marked, else take its mark off. Return
DIR."
  (if (entry-marked-p dir entry)
      (unmark-entry dir entry)
      (mark-entry dir entry)))

(defun unmark-all (dir)
  "Take every mark, every flag and every arrival off. Return DIR."
  (setf (directory-marks dir) '()
        (directory-flags dir) '()
        (directory-arrivals dir) '())
  dir)

(defun invert-marks (dir)
  "Mark the entries that are not marked and take the marks off the ones
that are. The entries that are flagged are left as they are, and the
ones that become marked are no longer arrivals. Return DIR."
  (setf (directory-marks dir)
        (loop :for entry :in (listed-entries dir)
              :unless (or (entry-marked-p dir entry)
                          (entry-flagged-p dir entry))
                :collect (entry-path entry)))
  (setf (directory-arrivals dir)
        (set-difference (directory-arrivals dir) (directory-marks dir)
                        :test #'string=))
  dir)

(defun marked-entries (dir)
  "Return the marked entries of DIR, in the order they are listed."
  (remove-if-not (lambda (entry) (entry-marked-p dir entry))
                 (directory-entries dir)))

(defun entry-flagged-p (dir entry)
  "True when ENTRY is flagged for deletion in DIR."
  (and (member (entry-path entry) (directory-flags dir)
               :test #'string=)
       t))

(defun flag-entry (dir entry)
  "Flag ENTRY for deletion, if it is not flagged, and take its mark off.
An entry . or .. is never flagged. Return DIR."
  (unless (dot-entry-p entry)
    (setf (directory-marks dir)
          (remove (entry-path entry) (directory-marks dir)
                  :test #'string=))
    (setf (directory-arrivals dir)
          (remove (entry-path entry) (directory-arrivals dir)
                  :test #'string=))
    (pushnew (entry-path entry) (directory-flags dir) :test #'string=))
  dir)

(defun entry-arrived-p (dir entry)
  "True when ENTRY was just moved or copied into DIR."
  (and (member (entry-path entry) (directory-arrivals dir)
               :test #'string=)
       t))

(defun arrive-entries (dir paths)
  "Show the entries at PATHS, which were just moved or copied into DIR, as
arrived, and take their marks and flags off. Return DIR."
  (dolist (path paths)
    (setf (directory-marks dir)
          (remove path (directory-marks dir) :test #'string=)
          (directory-flags dir)
          (remove path (directory-flags dir) :test #'string=))
    (pushnew path (directory-arrivals dir) :test #'string=))
  dir)

(defun flagged-entries (dir)
  "Return the entries of DIR that are flagged for deletion, in the order
they are listed."
  (remove-if-not (lambda (entry) (entry-flagged-p dir entry))
                 (directory-entries dir)))


;;; Extension Points

(defgeneric open-entry (dir entry)
  (:documentation "Do what a double click on ENTRY does in DIR.
A directory becomes the location; anything else goes to OPEN-FILE.
Define a method to change what some kind of entry does."))

(defgeneric open-file (entry)
  (:documentation "Open the file ENTRY with the program the desktop has
chosen for it. The value is of no use. Define a method to open some
kind of entry another way."))

(defmethod open-entry (dir (entry entry))
  (if (entry-directory-p entry)
      (navigate dir (entry-path entry))
      (open-file entry))
  dir)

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
