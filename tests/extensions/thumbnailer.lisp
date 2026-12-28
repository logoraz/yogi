(defpackage :yogi-tests/extensions/thumbnailer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:skip
                #:test)
  (:import-from :yogi/extensions/thumbnailer/cover
                #:attach-cover
                #:stream-plan-attachments
                #:stream-plan-covers
                #:stream-plan-total
                #:container-of
                #:ffmpeg-arguments
                #:output-path
                #:parse-streams
                #:picture-type-p)
  (:import-from :yogi-tests/suite
                #:workbench-suite)
  (:documentation "Tests for YOGI/CONTRIB/THUMBNAILER/COVER."))

(in-package :yogi-tests/extensions/thumbnailer)

(in-suite workbench-suite)

;;; Code:

(test containers-are-told-by-their-type
  "MP4 and Matroska keep the cover as they are, the rest become Matroska."
  (is (equal '(:mp4 "mp4" nil) (multiple-value-list
                                (container-of "/v/locutus.MP4"))))
  (is (equal '(:matroska "mkv" nil) (multiple-value-list
                                     (container-of "/v/locutus.mkv"))))
  (is (equal '(:matroska "mkv" t) (multiple-value-list
                                   (container-of "/v/locutus.webm"))))
  (is (equal '(:matroska "mkv" t) (multiple-value-list
                                   (container-of "/v/locutus.mpeg"))))
  (is (null (container-of "/v/locutus.txt")))
  (is (null (container-of "/v/locutus"))))

(test pictures-are-told-by-their-type
  "The types of pictures are taken in any case."
  (is (picture-type-p "/p/locutus.JPG"))
  (is (picture-type-p "/p/locutus.webp"))
  (is (not (picture-type-p "/p/locutus.mp4"))))

(test the-copy-goes-beside-the-video-and-is-not-one-that-is-there
  "The copy is called -thumb, and a number after that is added until it
names no file."
  (is (equal "/v/locutus-thumb.mp4"
             (output-path "/v/locutus.mp4" "mp4" (constantly nil))))
  (is (equal "/v/locutus-thumb.mkv"
             (output-path "/v/locutus.webm" "mkv" (constantly nil))))
  (is (equal "/v/locutus-thumb-3.mp4"
             (output-path "/v/locutus.mp4" "mp4"
                          (lambda (path)
                            (member path '("/v/locutus-thumb.mp4"
                                           "/v/locutus-thumb-2.mp4")
                                    :test #'string=))))))

(defparameter *streams*
  "{\"streams\":[
 {\"index\":0,\"codec_type\":\"video\",\"disposition\":{\"attached_pic\":0}},
 {\"index\":1,\"codec_type\":\"audio\",\"disposition\":{\"attached_pic\":0}},
 {\"index\":2,\"codec_type\":\"video\",\"disposition\":{\"attached_pic\":1}},
 {\"index\":3,\"codec_type\":\"attachment\",
  \"disposition\":{\"attached_pic\":0},\"tags\":{\"filename\":\"cover.jpg\"}},
 {\"index\":4,\"codec_type\":\"attachment\",
  \"disposition\":{\"attached_pic\":0},\"tags\":{\"filename\":\"font.ttf\"}}]}"
  "What ffprobe says of a video with a cover of each kind and a font.")

(test the-covers-a-video-has-are-found
  "A picture stream and an attachment named cover are covers, a font is
not."
  (let ((plan (parse-streams *streams*)))
    (is (= 5 (stream-plan-total plan)))
    (is (equal '(2 3) (stream-plan-covers plan)))
    (is (= 2 (stream-plan-attachments plan)))))

(test the-arguments-leave-out-old-covers
  "The old covers are not mapped, the picture is the last stream of an
MP4 with its disposition, and the attachment of Matroska is the one after
the attachments that stay."
  (let ((plan (parse-streams *streams*)))
    (is (equal '("-hide_banner" "-loglevel" "error" "-n" "-i" "v.mp4"
                 "-i" "p.jpg" "-map" "0" "-map" "-0:2" "-map" "-0:3"
                 "-map" "1" "-map_metadata" "0" "-c" "copy"
                 "-disposition:3" "attached_pic" "o.mp4")
               (ffmpeg-arguments :mp4 "v.mp4" "p.jpg" "o.mp4" plan)))
    (is (equal '("-hide_banner" "-loglevel" "error" "-n" "-i" "v.mkv"
                 "-map" "0" "-map" "-0:2" "-map" "-0:3"
                 "-map_metadata" "0" "-c" "copy" "-attach" "p.png"
                 "-metadata:s:t:1" "mimetype=image/png"
                 "-metadata:s:t:1" "filename=cover.png" "o.mkv")
               (ffmpeg-arguments :matroska "v.mkv" "p.png" "o.mkv"
                                 plan)))))

;;; The ones that need ffmpeg

(defvar *directory* nil
  "The directory of the media of the tests that run ffmpeg, made by
WITH-MEDIA.")

(defun ffmpeg (&rest arguments)
  "Run ffmpeg with ARGUMENTS, and return true when it worked."
  (eql 0 (ignore-errors
          (yogi/extensions/thumbnailer/cover::run
           "ffmpeg" (append (list "-hide_banner" "-loglevel" "error" "-y")
                            arguments)))))

(defun media (name)
  "Return the path of the file NAME of the media of the test."
  (concatenate 'string (namestring *directory*) name))

(defun call-with-media (function)
  "Make a directory with a video of each kind and a picture of each, and
call FUNCTION with *DIRECTORY* set to it, then delete it. Skip when there
is no ffmpeg to make them with."
  (let ((*directory* (format nil "/tmp/locutus-thumbnailer-~D/"
                             (random 1000000000 (make-random-state t)))))
    (ensure-directories-exist *directory*)
    (unwind-protect
         (if (and (ffmpeg "-f" "lavfi" "-i"
                          "testsrc=duration=1:size=160x120:rate=10"
                          "-f" "lavfi" "-i" "sine=duration=1"
                          "-c:v" "libx264" "-c:a" "aac" "-shortest"
                          (media "v.mp4"))
                  (ffmpeg "-i" (media "v.mp4") "-c" "copy" (media "v.mkv"))
                  (ffmpeg "-f" "lavfi" "-i"
                          "testsrc=duration=1:size=160x120:rate=10"
                          "-c:v" "libvpx-vp9" (media "v.webm"))
                  (ffmpeg "-f" "lavfi" "-i" "color=c=red:size=80x40"
                          "-frames:v" "1" (media "red.png"))
                  (ffmpeg "-f" "lavfi" "-i" "color=c=blue:size=80x40"
                          "-frames:v" "1" (media "blue.jpg"))
                  (ffmpeg "-f" "lavfi" "-i" "color=c=green:size=80x40"
                          "-frames:v" "1" (media "green.bmp")))
             (funcall function)
             (skip "No ffmpeg, or it cannot make the media"))
      (dolist (file (directory (concatenate 'string *directory* "*.*")))
        (ignore-errors (delete-file file)))
      (ignore-errors
       (sb-ext:delete-directory (sb-ext:parse-native-namestring
                                 *directory*))))))

(defun cover-streams (path)
  "Return the indexes of the covers that the file at PATH has."
  (stream-plan-covers
   (yogi/extensions/thumbnailer/cover::probe path)))

(defun made (video picture)
  "Make the copy of VIDEO with PICTURE, check that it has one cover, and
return its path."
  (multiple-value-bind (path line) (attach-cover (media video)
                                                 (media picture))
    (is (stringp path) "~A" line)
    (when path
      (is (= 1 (length (cover-streams path))))
      path)))

(test covers-go-in-the-containers
  "A cover goes in MP4 and Matroska as they are, in WebM as Matroska, a
picture that is not a JPEG or PNG is made one, and in a second go the
first is taken out."
  (call-with-media
   (lambda ()
     (let ((mp4 (made "v.mp4" "red.png"))
           (mkv (made "v.mkv" "blue.jpg"))
           (webm (made "v.webm" "green.bmp")))
       (is (equal "mp4" (pathname-type mp4)))
       (is (equal "mkv" (pathname-type mkv)))
       (is (equal "mkv" (pathname-type webm)))
       (let ((again (attach-cover webm (media "blue.jpg"))))
         (is (= 1 (length (cover-streams again)))))))))

(test the-original-is-left-alone
  "The video is as long and as old as it was."
  (call-with-media
   (lambda ()
     (flet ((state ()
              (list (file-write-date (media "v.mp4"))
                    (with-open-file (in (media "v.mp4")
                                        :element-type '(unsigned-byte 8))
                      (file-length in)))))
       (let ((before (state)))
         (is (stringp (attach-cover (media "v.mp4") (media "red.png"))))
         (is (equal before (state))))))))

(test what-cannot-be-done-is-said
  "No copy is made of what is not a video, or of a picture that is not
there, and the reason comes back."
  (call-with-media
   (lambda ()
     (multiple-value-bind (path line)
         (attach-cover (media "red.png") (media "red.png"))
       (is (null path))
       (is (search "not a kind of video" line)))
     (multiple-value-bind (path line)
         (attach-cover (media "v.mp4") (media "none.png"))
       (is (null path))
       (is (search "picture is not there" line))))))
