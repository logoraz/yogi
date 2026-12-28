(defpackage :yogi/extensions/thumbnailer/extension
  (:use :cl)
  (:import-from :yogi/core/dired
                #:arrive-entries
                #:directory-location
                #:marked-entries
                #:refresh)
  (:import-from :yogi/core/extension
                #:define-extension)
  (:import-from :yogi/core/files
                #:dot-entry-p
                #:entry-directory-p
                #:entry-name
                #:entry-path
                #:resolve-path)
  (:import-from :yogi/core/keymap
                #:bind-key
                #:define-command)
  (:import-from :yogi/core/process
                #:start-job)
  (:import-from :yogi/workbench/echelon
                #:ask-path)
  (:import-from :yogi/workbench/window
                #:act
                #:alert-pane
                #:entry-at-point
                #:pane-directory
                #:pane-peer
                #:say-pane)
  (:import-from :yogi/extensions/thumbnailer/cover
                #:attach-cover
                #:container-of
                #:picture-type-p)
  (:export #:thumbnail-operands
           #:picture-hint)
  (:documentation "The thumbnailer: an extension of dired that puts a
picture in a copy of a video as its cover.

T, in a listing, works on a video that is at the point or marked. When
a video and a picture are marked, they are the two. Otherwise it asks
for the picture, with the directory of the other pane written for it to
start from. The copy is written beside the video, called NAME-thumb.TYPE,
in the background, and is shown as arrived when it is done. See
YOGI-THUMBNAILER/COVER for how a cover is kept."))

(in-package :yogi/extensions/thumbnailer/extension)

;;; Code:

(defun file-entry-p (entry)
  "True when ENTRY is a file, not a directory or . or .."
  (and entry (not (dot-entry-p entry)) (not (entry-directory-p entry))))

(defun video-entry-p (entry)
  "True when ENTRY is a video that a cover can be put in."
  (and (file-entry-p entry) (container-of (entry-path entry)) t))

(defun picture-entry-p (entry)
  "True when ENTRY is a picture that can be a cover."
  (and (file-entry-p entry) (picture-type-p (entry-path entry))))

(defun thumbnail-operands (entries)
  "Return the video and the picture that the ENTRIES stand for, the
picture being NIL when it is still to be asked for, or NIL when they stand
for no video and, after it, the reason. One video is the one, and a video
with a picture is the two, in whatever order they were marked."
  (let ((videos (remove-if-not #'video-entry-p entries))
        (pictures (remove-if-not #'picture-entry-p entries)))
    (cond ((null entries)
           (values nil "Put the point on a video, or mark one"))
          ((and (= (length entries) 1) (= (length videos) 1))
           (values (first videos) nil))
          ((and (= (length entries) 2)
                (= (length videos) 1) (= (length pictures) 1))
           (values (first videos) (first pictures)))
          ((rest videos)
           (values nil "Mark one video at a time"))
          ((null videos)
           (values nil "That is not a video that can hold a cover"))
          (t
           (values nil "Mark a video, or a video and a picture")))))

(defun entries-of (view)
  "Return the entries that a command in VIEW is for: the marked ones, or
else the one at the point."
  (or (marked-entries (pane-directory view))
      (let ((entry (entry-at-point view)))
        (and entry (list entry)))))

(defun picture-hint (view)
  "Return the text to start the question for a picture with: the
directory of the other pane, or the one shown when there is none, with
a slash after it."
  (let* ((peer (pane-peer view))
         (location (directory-location
                    (pane-directory (or peer view)))))
    (if (string= location "/")
        location
        (concatenate 'string location "/"))))

(defun show-copy (view path)
  "Show the copy at PATH as arrived, in the pane VIEW and the one beside
it, which list their directory again."
  (dolist (pane (remove nil (list view (pane-peer view))))
    (let ((browser (pane-directory pane)))
      (arrive-entries browser (list path))
      (act pane (lambda () (refresh browser))))))

(defun make-thumbnail (view video picture)
  "Put the picture at the path PICTURE in a copy of the video at the path
VIDEO, in the background, and say in VIEW how it went."
  (say-pane view (format nil "Putting a cover in ~A..."
                         (subseq video (1+ (or (position #\/ video
                                                         :from-end t)
                                               -1)))))
  (start-job (lambda (job)
               (declare (ignore job))
               (multiple-value-list (attach-cover video picture)))
             :name "thumbnailer"
             :on-done (lambda (result)
                        (destructuring-bind (path line) result
                          (cond (path
                                 (show-copy view path)
                                 (say-pane view line))
                                (t
                                 (alert-pane view line)))))
             :on-error (lambda (condition)
                         (alert-pane view
                                     (format nil "thumbnailer: ~A"
                                             condition)))))

(defun set-thumbnail (view)
  "Do the command that puts a cover in a copy of a video, in VIEW."
  (multiple-value-bind (video picture) (thumbnail-operands
                                        (entries-of view))
    (cond ((null video)
           (alert-pane view picture))
          (picture
           (make-thumbnail view (entry-path video) (entry-path picture)))
          (t
           (ask-path view (format nil "Picture for ~A:" (entry-name video))
                     (picture-hint view)
                     (lambda (text)
                       (let ((path (resolve-path
                                    text
                                    (directory-location
                                     (pane-directory view)))))
                         (make-thumbnail view (entry-path video) path))))))))

(define-extension :thumbnailer
  :title "Thumbnailer"
  :version "0.1.0"
  :author "logoraz"
  :readme #.(uiop:read-file-string
             (merge-pathnames "README.md"
                              (or *compile-file-truename* *load-truename*)))
  :description "Put a picture in a copy of a video as its cover."
  :enable (lambda ()
            (define-command :set-thumbnail (view)
              "Put a picture in a copy of the video at the point, or
marked, as its cover. Ask for the picture when it is not marked too."
              (set-thumbnail view))
            (bind-key :dired "T" :set-thumbnail)))
