(defpackage :yogi/tests/core/viewer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:core-suite)
  (:import-from :yogi/tests/harness/tree
                #:tree-path
                #:with-temp-tree)
  (:import-from :yogi/core/buffer
                #:*buffers*
                #:buffer-kind
                #:buffer-label
                #:buffer-name
                #:unregister-buffer)
  (:import-from :yogi/core/custom
                #:reset-setting
                #:setting)
  (:import-from :yogi/core/viewer
                #:*viewers*
                #:define-viewer
                #:find-viewer-buffer
                #:open-viewer-buffer
                #:remove-viewer
                #:retarget-viewer-buffer
                #:turn-viewer-buffer
                #:viewer-buffer-path
                #:viewer-buffer-turns
                #:viewer-buffer-version
                #:viewer-buffer-zoom
                #:viewer-file-p
                #:viewer-for
                #:viewer-neighbor
                #:viewer-siblings)
  (:documentation "Tests for YOGI/CORE/VIEWER."))

(in-package :yogi/tests/core/viewer)

;;; Code:

(in-suite core-suite)

(defparameter *spec*
  '("b.png" "a.PNG" "c.txt" ("sub" "d.png") "e.jpeg" ".hidden.png")
  "A folder with three images, a text, a folder and a hidden image.")

(defmacro with-image-viewer (&body body)
  "Run BODY with a viewer called :LOCUTUS-IMAGE for the types png and
jpeg, and take it out after."
  `(unwind-protect
        (progn (define-viewer :locutus-image :types '("png" "jpeg"))
               ,@body)
     (remove-viewer :locutus-image)))

(test a-viewer-is-for-the-types-it-has
  "VIEWER-FOR goes by the type of the name, without regard to case, and
gives nothing for a name with no type or one that no viewer has."
  (with-image-viewer
    (is (eq :locutus-image (viewer-for "/tmp/a.png")))
    (is (eq :locutus-image (viewer-for "/tmp/A.PNG")))
    (is (eq :locutus-image (viewer-for "/tmp/[x].jpeg")))
    (is (null (viewer-for "/tmp/a.txt")))
    (is (null (viewer-for "/tmp/png")))
    (is (null (viewer-for "/tmp/.png")))
    (is (null (viewer-for "/tmp/a.")))))

(test a-viewer-can-be-replaced-and-taken-out
  "Defining a viewer again puts it in the place of the first, and taking
it out says whether there was one."
  (let ((before (length *viewers*)))
    (with-image-viewer
      (define-viewer :locutus-image :types '("locx"))
      (is (= (1+ before) (length *viewers*)))
      (is (null (viewer-for "/tmp/a.locy")))
      (is (eq :locutus-image (viewer-for "/tmp/a.locx"))))
    (is (= before (length *viewers*)))
    (is (null (remove-viewer :locutus-image)))))

(test the-setting-turns-opening-by-viewers-off
  "VIEWER-FILE-P is true for a file with a viewer unless the setting
:OPEN-VIEWERS is false."
  (with-image-viewer
    (is (viewer-file-p "/tmp/a.png"))
    (is (not (viewer-file-p "/tmp/a.txt")))
    (unwind-protect
         (progn
           (setf (setting :open-viewers) nil)
           (is (not (viewer-file-p "/tmp/a.png"))))
      (reset-setting :open-viewers))
    (is (viewer-file-p "/tmp/a.png"))))

(test a-viewer-buffer-is-opened-once-for-a-file
  "OPEN-VIEWER-BUFFER makes a buffer of the kind :VIEWER that is among the
open buffers, gives the same one for the same file, and none for a file
with no viewer."
  (with-image-viewer
    (let ((before *buffers*)
          (buffer (open-viewer-buffer "/tmp/locutus-view.png")))
      (unwind-protect
           (progn
             (is (eq :viewer (buffer-kind buffer)))
             (is (equal "locutus-view.png" (buffer-name buffer)))
             (is (equal "/tmp/locutus-view.png" (buffer-label buffer)))
             (is (eq buffer (find-viewer-buffer "/tmp/locutus-view.png")))
             (is (eq buffer (open-viewer-buffer "/tmp/locutus-view.png")))
             (is (null (viewer-buffer-zoom buffer)))
             (is (= 0 (viewer-buffer-turns buffer)))
             (is (null (open-viewer-buffer "/tmp/locutus-view.txt")))
             (is (= (1+ (length before)) (length *buffers*))))
        (unregister-buffer buffer)))))

(test the-siblings-are-the-files-of-the-same-viewer
  "VIEWER-SIBLINGS lists the files of the folder that the viewer is for,
in the order of a listing, and leaves out texts, folders and what is in
them."
  (with-image-viewer
    (with-temp-tree (root *spec*)
      (let ((path (tree-path root "b.png")))
        (is (equal (mapcar (lambda (name) (tree-path root name))
                           '("a.PNG" "b.png" "e.jpeg"))
                   (viewer-siblings path)))
        (is (null (viewer-siblings (tree-path root "c.txt"))))))))

(test the-neighbor-goes-round-at-the-ends
  "VIEWER-NEIGHBOR gives the file after, or before, going round at the
ends, and none when the file is alone."
  (with-image-viewer
    (with-temp-tree (root *spec*)
      (flet ((at (name) (tree-path root name)))
        (is (equal (at "b.png") (viewer-neighbor (at "a.PNG") 1)))
        (is (equal (at "e.jpeg") (viewer-neighbor (at "b.png") 1)))
        (is (equal (at "a.PNG") (viewer-neighbor (at "e.jpeg") 1)))
        (is (equal (at "e.jpeg") (viewer-neighbor (at "a.PNG") -1))))
      (is (null (viewer-neighbor (tree-path root "sub/d.png") 1))))))

(test retargeting-keeps-the-buffer-and-resets-the-look
  "RETARGET-VIEWER-BUFFER changes the file and the name of the buffer, goes
back to fit and no turn, and raises the version."
  (with-image-viewer
    (let ((buffer (open-viewer-buffer "/tmp/locutus-one.png")))
      (unwind-protect
           (let ((version (viewer-buffer-version buffer)))
             (setf (viewer-buffer-zoom buffer) 2.0)
             (turn-viewer-buffer buffer 1)
             (is (eq buffer (retarget-viewer-buffer
                             buffer "/tmp/locutus-two.png")))
             (is (equal "/tmp/locutus-two.png"
                        (viewer-buffer-path buffer)))
             (is (equal "locutus-two.png" (buffer-name buffer)))
             (is (null (viewer-buffer-zoom buffer)))
             (is (= 0 (viewer-buffer-turns buffer)))
             (is (= (1+ version) (viewer-buffer-version buffer))))
        (unregister-buffer buffer)))))

(test turns-go-round-in-quarters
  "TURN-VIEWER-BUFFER adds quarter turns, to the right when positive, and
stays from 0 to 3."
  (with-image-viewer
    (let ((buffer (open-viewer-buffer "/tmp/locutus-turn.png")))
      (unwind-protect
           (progn
             (is (= 1 (turn-viewer-buffer buffer 1)))
             (is (= 0 (turn-viewer-buffer buffer -1)))
             (is (= 3 (turn-viewer-buffer buffer -1)))
             (is (= 1 (turn-viewer-buffer buffer 2))))
        (unregister-buffer buffer)))))
