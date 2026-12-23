(defpackage :yogi/core/viewer
  (:use :cl)
  (:import-from :yogi/core/buffer
                #:buffer
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:*buffers*
                #:notify-buffers
                #:register-buffer)
  (:import-from :yogi/core/custom
                #:define-setting
                #:setting)
  (:import-from :yogi/core/files
                #:entry-directory-p
                #:entry-name
                #:entry-path
                #:list-directory)
  (:export #:define-viewer
           #:remove-viewer
           #:viewer-for
           #:viewer-name
           #:viewer-types
           #:viewer-file-p
           #:viewer-buffer
           #:viewer-buffer-path
           #:viewer-buffer-viewer
           #:viewer-buffer-zoom
           #:viewer-buffer-turns
           #:viewer-buffer-version
           #:find-viewer-buffer
           #:open-viewer-buffer
           #:viewer-siblings
           #:viewer-neighbor
           #:retarget-viewer-buffer
           #:turn-viewer-buffer
           #:*viewers*)
  (:documentation "The files that yogi shows as they look, and not as text:
an image, and later a PDF.

A viewer says which files it is for: DEFINE-VIEWER gives it a name and the
types, the endings of the names, of its files. A VIEWER-BUFFER is what a
pane shows for one such file. It holds the file, how far it is zoomed in,
where NIL is as far as it fits the pane, and how many quarter turns it is
turned. The buffer is in the list of the open buffers, so it is cycled
with the others, and the file that it shows can be changed to the next or
the one before in its folder, which keeps the pane and the buffer.

What draws the file is the toolkit's. Whether files are opened by a viewer
at all is the setting :OPEN-VIEWERS."))

(in-package :yogi/core/viewer)

;;; Code:

(define-setting :open-viewers t
  :type 'boolean :kind :config
  :documentation "True to open the files that have a viewer, as images
have, in yogi, as they look. False to open them with the program of the
desktop, as other files are.")

(defstruct (viewer (:constructor make-viewer (name types class))
                   (:copier nil))
  "What shows some files as they look: its NAME, a keyword, the TYPES
of the files it is for, as strings, without the dot, and the CLASS of the
buffers that hold them, a symbol."
  (name :none :type keyword)
  (types '() :type list)
  (class 'viewer-buffer :type symbol))

(defvar *viewers* '()
  "The viewers, the last defined first.")

(defun define-viewer (name &key types (class 'viewer-buffer))
  "Add the viewer NAME, a keyword, for the files whose names end in one of
TYPES, strings without the dot, or put it in the place of the one that has
the name. Its buffers are of CLASS, a subclass of VIEWER-BUFFER. Return
NAME."
  (check-type name keyword)
  (let ((new (make-viewer name (copy-list types) class))
        (old (find name *viewers* :key #'viewer-name)))
    (setf *viewers* (if old
                        (substitute new old *viewers*)
                        (cons new *viewers*)))
    name))

(defun remove-viewer (name)
  "Take the viewer NAME out. Return true when there was one."
  (when (find name *viewers* :key #'viewer-name)
    (setf *viewers* (remove name *viewers* :key #'viewer-name))
    t))

(defun file-name-of (path)
  "Return the name of the file at PATH, without its folder."
  (let ((slash (position #\/ path :from-end t)))
    (if slash (subseq path (1+ slash)) path)))

(defun type-of-name (name)
  "Return the type of the file called NAME, the text after its last dot,
or NIL when it has none, or only a dot at the start."
  (let ((dot (position #\. name :from-end t)))
    (and dot (plusp dot) (< (1+ dot) (length name))
         (subseq name (1+ dot)))))

(defun viewer-for (path)
  "Return the name of the viewer that the file at PATH is for, going by
the type of its name without regard to case, or NIL."
  (let ((type (type-of-name (file-name-of path))))
    (and type
         (let ((viewer (find-if (lambda (viewer)
                                  (member type (viewer-types viewer)
                                          :test #'string-equal))
                                *viewers*)))
           (and viewer (viewer-name viewer))))))

(defun viewer-file-p (path)
  "True when the file at PATH has a viewer and the setting :OPEN-VIEWERS
lets yogi open it."
  (and (setting :open-viewers) (viewer-for path) t))

;;; Buffer

(defclass viewer-buffer (buffer)
  ((path :initarg :path :accessor viewer-buffer-path
         :documentation "The file that is shown.")
   (viewer :initarg :viewer :accessor viewer-buffer-viewer
           :documentation "The name of the viewer that shows it.")
   (zoom :initform nil :accessor viewer-buffer-zoom
         :documentation "How far the file is zoomed in, 1 being as big as
it is, or NIL for as far as it fits the pane.")
   (turns :initform 0 :accessor viewer-buffer-turns
          :documentation "How many quarter turns to the right the file is
turned, 0 to 3.")
   (version :initform 0 :accessor viewer-buffer-version
            :documentation "A number that goes up when the file that is
shown changes, which the page tells it by."))
  (:documentation "A file that a pane shows as it looks."))

(defmethod buffer-kind ((buffer viewer-buffer))
  :viewer)

(defmethod buffer-label ((buffer viewer-buffer))
  (viewer-buffer-path buffer))

(defun find-viewer-buffer (path)
  "Return the open viewer buffer for the file at PATH, or NIL."
  (find-if (lambda (buffer)
             (and (eq (buffer-kind buffer) :viewer)
                  (string= (viewer-buffer-path buffer) path)))
           *buffers*))

(defun buffer-class-for (name)
  "Return the class of the buffers of the viewer NAME."
  (let ((viewer (find name *viewers* :key #'viewer-name)))
    (if viewer (viewer-class viewer) 'viewer-buffer)))

(defun open-viewer-buffer (path)
  "Return the viewer buffer for the file at PATH, making it, in the list
of the buffers, when there is none. NIL when the file has no viewer."
  (let ((viewer (viewer-for path)))
    (and viewer
         (or (find-viewer-buffer path)
             (register-buffer
              (make-instance (buffer-class-for viewer)
                             :name (file-name-of path)
                             :path path
                             :viewer viewer))))))

;;; Neighbors

(defun viewer-siblings (path)
  "Return the paths of the files in the folder of the file at PATH that
the same viewer is for, in the order of a listing, which includes PATH."
  (let ((viewer (viewer-for path))
        (slash (position #\/ path :from-end t)))
    (when (and viewer slash)
      (loop :for entry :in (ignore-errors
                            (list-directory (subseq path 0 (max 1 slash))))
            :unless (entry-directory-p entry)
              :when (eq viewer (viewer-for (entry-name entry)))
                :collect (entry-path entry)))))

(defun viewer-neighbor (path step)
  "Return the path of the file STEP places on from the file at PATH among
its VIEWER-SIBLINGS, going round at the ends, or NIL when there is no
other. A step of -1 is the one before."
  (let* ((siblings (viewer-siblings path))
         (place (position path siblings :test #'string=)))
    (when (and place (rest siblings))
      (nth (mod (+ place step) (length siblings)) siblings))))

(defun retarget-viewer-buffer (buffer path)
  "Make BUFFER show the file at PATH, in the place of its own, with the
file fit to the pane and not turned, and say so to the pages that show it.
Its name is that of the file."
  (setf (viewer-buffer-path buffer) path
        (buffer-name buffer) (file-name-of path)
        (viewer-buffer-viewer buffer) (or (viewer-for path)
                                          (viewer-buffer-viewer buffer))
        (viewer-buffer-zoom buffer) nil
        (viewer-buffer-turns buffer) 0)
  (incf (viewer-buffer-version buffer))
  (notify-buffers)
  buffer)

(defun turn-viewer-buffer (buffer quarters)
  "Turn BUFFER by QUARTERS quarter turns to the right, a negative number
being to the left. Return the number it is turned by now."
  (setf (viewer-buffer-turns buffer)
        (mod (+ (viewer-buffer-turns buffer) quarters) 4)))
