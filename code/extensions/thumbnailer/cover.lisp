(defpackage :yogi/extensions/thumbnailer/cover
  (:use :cl)
  (:local-nicknames (:jzon :com.inuoe.jzon))
  (:export #:container-of
           #:picture-type-p
           #:native-picture-type-p
           #:output-path
           #:parse-streams
           #:stream-plan
           #:stream-plan-total
           #:stream-plan-covers
           #:stream-plan-attachments
           #:ffmpeg-arguments
           #:attach-cover)
  (:documentation "Put a picture in a copy of a video as its cover.

How a cover is kept depends on the container. MP4, M4V and MOV hold it
as a picture stream marked attached_pic, which players and file managers
read. Matroska holds it as an attachment named cover.jpg or cover.png,
which is where Kodi, Plex and the file managers look. WebM, MPEG and the
other containers cannot hold one, so the copy of those is Matroska, made
without touching the streams.

The original is never touched: the cover goes in a copy beside it, called
NAME-thumb.TYPE. A cover the video has already is left out of the copy.
The streams are copied, not encoded again, so it takes as long as
reading the file."))

(in-package :yogi/extensions/thumbnailer/cover)

;;; Code:

(defparameter *mp4-types* '("mp4" "m4v" "mov")
  "The types of the files that keep a cover as a picture stream.")

(defparameter *matroska-types* '("mkv" "mka" "mk3d")
  "The types of the files that keep a cover as an attachment.")

(defparameter *other-types*
  '("webm" "mpg" "mpeg" "mpe" "m2v" "vob" "avi" "ts" "m2ts" "mts" "ogv"
    "flv" "wmv" "asf" "3gp")
  "The types of videos that cannot hold a cover, and are copied to
Matroska.")

(defparameter *native-picture-types* '("jpg" "jpeg" "png")
  "The types of the pictures that go in as they are.")

(defparameter *picture-types*
  (append *native-picture-types*
          '("webp" "bmp" "gif" "tif" "tiff" "avif" "heic"))
  "The types of the pictures that are taken, the ones that are not
native being made a JPEG first.")

(defun type-of-path (path)
  "Return the type of PATH, in lower case and without the dot, or NIL."
  (let* ((slash (position #\/ path :from-end t))
         (name (subseq path (if slash (1+ slash) 0)))
         (dot (position #\. name :from-end t)))
    (and dot (plusp dot) (< (1+ dot) (length name))
         (string-downcase (subseq name (1+ dot))))))

(defun container-of (path)
  "Return how a cover goes in the video at PATH: :MP4 or :MATROSKA, then
the type of the copy, then true when the copy is of another kind than
the video is. Return NIL when PATH is not a video that this knows."
  (let ((type (type-of-path path)))
    (cond ((null type) nil)
          ((member type *mp4-types* :test #'string=)
           (values :mp4 type nil))
          ((member type *matroska-types* :test #'string=)
           (values :matroska type nil))
          ((member type *other-types* :test #'string=)
           (values :matroska "mkv" t)))))

(defun picture-type-p (path)
  "True when PATH has the type of a picture that can be taken."
  (and (member (type-of-path path) *picture-types* :test #'equal) t))

(defun native-picture-type-p (path)
  "True when the picture at PATH goes in as it is, a JPEG or a PNG."
  (and (member (type-of-path path) *native-picture-types* :test #'equal)
       t))

(defun exists-p (path)
  "True when a file or directory is at PATH."
  (and (probe-file (sb-ext:parse-native-namestring path)) t))

(defun output-path (video type &optional (exists #'exists-p))
  "Return the path of the copy of VIDEO, which has TYPE: its name with
-thumb after it, or -thumb-2, -thumb-3 and so on after that when EXISTS,
a function of a path, says the one before is taken."
  (let* ((slash (position #\/ video :from-end t))
         (directory (if slash (subseq video 0 (1+ slash)) ""))
         (name (subseq video (if slash (1+ slash) 0)))
         (dot (position #\. name :from-end t))
         (stem (if (and dot (plusp dot)) (subseq name 0 dot) name)))
    (loop :for number :from 1
          :for path := (format nil "~A~A-thumb~:[-~D~;~*~].~A"
                               directory stem (= number 1) number type)
          :unless (funcall exists path)
            :return path)))


;;; What the video holds

(defstruct (stream-plan (:conc-name stream-plan-))
  "What a video holds that matters to a cover: how many streams TOTAL it
has, the indexes of the COVERS among them, how many ATTACHMENTS it has,
covers or not, and how many of the covers are attachments."
  (total 0)
  (covers '())
  (attachments 0)
  (attached-covers 0))

(defun cover-name-p (name)
  "True when NAME is the name of a cover, which a player looks for."
  (and name
       (let ((stem (string-downcase
                    (subseq name 0 (or (position #\. name) (length name))))))
         (and (member stem '("cover" "small_cover" "cover_land"
                             "small_cover_land" "folder" "poster")
                      :test #'string=)
              t))))

(defun tag (tags name)
  "Return the tag NAME of TAGS, a table, whatever the case of its name."
  (and tags
       (or (gethash name tags)
           (gethash (string-upcase name) tags))))

(defun parse-streams (json)
  "Return the STREAM-PLAN of what ffprobe wrote as JSON, which lists the
streams with their index, kind, tags and dispositions."
  (let* ((plan (make-stream-plan))
         (streams (or (gethash "streams" (jzon:parse json)) #())))
    (setf (stream-plan-total plan) (length streams))
    (loop :for stream :across streams
          :for index := (gethash "index" stream)
          :for disposition := (gethash "disposition" stream)
          :for picture := (and disposition
                               (eql 1 (gethash "attached_pic" disposition)))
          :for attachment := (equal (gethash "codec_type" stream)
                                    "attachment")
          :for named := (and attachment
                             (cover-name-p
                              (tag (gethash "tags" stream) "filename")))
          :do (when attachment
                (incf (stream-plan-attachments plan)))
              (when (or picture named)
                (push index (stream-plan-covers plan))
                (when attachment
                  (incf (stream-plan-attached-covers plan)))))
    (setf (stream-plan-covers plan) (nreverse (stream-plan-covers plan)))
    plan))

(defun covers-out (plan)
  "Return the arguments of ffmpeg that leave the covers of PLAN out of
what is copied from the first input."
  (loop :for index :in (stream-plan-covers plan)
        :append (list "-map" (format nil "-0:~D" index))))

(defun ffmpeg-arguments (kind video picture output plan)
  "Return the arguments of ffmpeg that copy VIDEO to OUTPUT with PICTURE,
a JPEG or a PNG, as its cover, for the container KIND, :MP4 or
:MATROSKA, leaving out the covers of PLAN."
  (let ((head (list "-hide_banner" "-loglevel" "error" "-n" "-i" video)))
    (ecase kind
      (:mp4
       ;; The picture is the last stream of the copy, after the ones kept.
       (let ((kept (- (stream-plan-total plan)
                      (length (stream-plan-covers plan)))))
         (append head
                 (list "-i" picture "-map" "0")
                 (covers-out plan)
                 (list "-map" "1" "-map_metadata" "0" "-c" "copy"
                       (format nil "-disposition:~D" kept) "attached_pic"
                       output))))
      (:matroska
       ;; The attachment is after the attachments kept, which is the
       ;; number that the tags of its stream go by.
       (let ((place (- (stream-plan-attachments plan)
                       (stream-plan-attached-covers plan)))
             (png (equal (type-of-path picture) "png")))
         (append head
                 (list "-map" "0")
                 (covers-out plan)
                 (list "-map_metadata" "0" "-c" "copy" "-attach" picture
                       (format nil "-metadata:s:t:~D" place)
                       (format nil "mimetype=~:[image/jpeg~;image/png~]"
                               png)
                       (format nil "-metadata:s:t:~D" place)
                       (format nil "filename=cover.~:[jpg~;png~]" png)
                       output)))))))


;;; Running ffmpeg

(defun run (program arguments)
  "Run PROGRAM, found on the path, with ARGUMENTS. Return its exit code,
what it wrote to the standard output and what it wrote to the error
output, as strings."
  (let* ((output (make-string-output-stream))
         (problem (make-string-output-stream))
         (process (sb-ext:run-program program arguments
                                      :search t :input nil :wait t
                                      :output output :error problem)))
    (values (sb-ext:process-exit-code process)
            (get-output-stream-string output)
            (get-output-stream-string problem))))

(defun last-line (text)
  "Return the last line of TEXT that has something in it, or TEXT."
  (let ((lines (remove "" (mapcar (lambda (line)
                                    (string-trim '(#\Space #\Return) line))
                                  (split-lines text))
                       :test #'string=)))
    (if lines (car (last lines)) text)))

(defun split-lines (text)
  "Return the lines of TEXT."
  (loop :with start := 0
        :for end := (position #\Newline text :start start)
        :collect (subseq text start end)
        :while end
        :do (setf start (1+ end))))

(defun probe (video)
  "Return the STREAM-PLAN of the file VIDEO, or NIL and the reason that
ffprobe could not read it."
  (multiple-value-bind (code output problem)
      (run "ffprobe"
           (list "-v" "error" "-of" "json" "-show_entries"
                 (concatenate 'string
                              "stream=index,codec_type:"
                              "stream_tags=filename:"
                              "stream_disposition=attached_pic")
                 video))
    (if (eql code 0)
        (values (parse-streams output))
        (values nil (last-line problem)))))

(defun temporary-picture ()
  "Return a path for a JPEG in the temporary directory, which nothing
else has."
  (format nil "~Ayogi-thumbnailer-~D-~D.jpg"
          (namestring (uiop:temporary-directory))
          (sb-posix:getpid) (random 1000000000 (make-random-state t))))

(defun as-jpeg (picture)
  "Make a JPEG of the picture at PICTURE, which ffmpeg can read, and
return its path, or NIL and the reason that it could not."
  (let ((path (temporary-picture)))
    (multiple-value-bind (code output problem)
        (run "ffmpeg" (list "-hide_banner" "-loglevel" "error" "-y"
                            "-i" picture "-frames:v" "1" "-q:v" "2" path))
      (declare (ignore output))
      (if (eql code 0)
          path
          (values nil (last-line problem))))))

(defun delete-quietly (path)
  "Delete the file at PATH if it is there."
  (ignore-errors
   (when (exists-p path)
     (delete-file (sb-ext:parse-native-namestring path)))))

(defun attach-cover (video picture)
  "Write a copy of the file VIDEO that has the picture at PICTURE as its
cover, beside VIDEO. Return the path of the copy and a line about it, or
NIL and the reason that it could not be made. VIDEO itself is not
changed."
  (multiple-value-bind (kind type converted) (container-of video)
    (cond
      ((null kind)
       (values nil (format nil "~A is not a kind of video that can hold a ~
                                cover" (type-of-path video))))
      ((not (exists-p video))
       (values nil "The video is not there"))
      ((not (exists-p picture))
       (values nil "The picture is not there"))
      (t
       (multiple-value-bind (plan reason) (probe video)
         (if (null plan)
             (values nil (format nil "ffprobe: ~A" reason))
             (let ((jpeg (and (not (native-picture-type-p picture))
                              (as-jpeg picture))))
               (if (and (not (native-picture-type-p picture)) (null jpeg))
                   (values nil "The picture could not be read")
                   (let* ((use (or jpeg picture))
                          (output (output-path video type)))
                     (unwind-protect
                          (multiple-value-bind (code ignored problem)
                              (run "ffmpeg"
                                   (ffmpeg-arguments kind video use output
                                                     plan))
                            (declare (ignore ignored))
                            (cond ((eql code 0)
                                   (values output
                                           (format nil "Wrote ~A~:[~; as ~
                                                       Matroska, which ~
                                                       holds a cover~]"
                                                   output converted)))
                                  (t
                                   (delete-quietly output)
                                   (values nil
                                           (format nil "ffmpeg: ~A"
                                                   (last-line problem))))))
                       (when jpeg (delete-quietly jpeg))))))))))))
