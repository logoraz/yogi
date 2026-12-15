(defpackage :yogi/base/operations
  (:use :cl)
  (:local-nicknames (:psx :sb-posix))
  (:import-from :yogi/base/doas
                #:doas-active-p
                #:doas-output
                #:run-doas)
  (:import-from :yogi/base/paths
                #:data-directory
                #:join-path
                #:parent-directory
                #:path-segments)
  (:export #:perform
           #:transfer-command
           #:trash-directory
           #:in-trash-p
           #:inside-p
           #:eject-command
           #:eject)
  (:documentation "What can be done to files: copy them, move them and put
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
deleted from the trash takes its note with it."))

(in-package :yogi/base/operations)


;;; Code:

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

(defmethod perform-one ((operation (eql :rename)) path destination)
  "Give PATH the name DESTINATION, a full path, which may be in another
directory. Nothing that is there already is written over."
  (or (transfer-problem path (parent-directory destination) destination)
      (run (transfer-command :move path destination))))

(defmethod perform-one (operation path destination)
  (let ((target (join-path destination (base-name path))))
    (or (transfer-problem path destination target)
        (run (transfer-command operation path target)))))

(defun perform (operation paths &optional destination)
  "Do OPERATION, :COPY, :MOVE, :RENAME, :TRASH or :DELETE, to each of
PATHS in turn. RENAME takes one path, and DESTINATION is its new name. COPY and MOVE put each in the directory DESTINATION under its own
name, and never write over a file there. Return two values: the paths
that it worked for, and a list of (PATH . REASON) for the ones it did
not."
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
