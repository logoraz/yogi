(defpackage :yogi/tests/library/canvas
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/matrix
                #:translation-matrix)
  (:import-from :yogi/library/path
                #:make-path
                #:path-line-to
                #:path-move-to
                #:path-rectangle)
  (:import-from :yogi/library/canvas
                #:canvas-clip
                #:canvas-concat
                #:canvas-fill
                #:canvas-image
                #:canvas-operations
                #:canvas-restore
                #:canvas-save
                #:canvas-stroke
                #:color-list
                #:image-data
                #:make-color
                #:make-image
                #:make-stroke
                #:recording-canvas
                #:stroke-list
                #:with-saved-canvas)
  (:documentation "Tests for YOGI/LIBRARY/CANVAS."))

(in-package :yogi/tests/library/canvas)

;;; Code:

(in-suite library-suite)

(defun unit-square ()
  "Return a path that is the square from (0, 0) to (1, 1)."
  (let ((path (make-path)))
    (path-rectangle path 0 0 1 1)
    path))

(test colors-are-held-to-the-range
  "A color has single floats from 0 to 1, and one out of the range is held
to it."
  (is (equal '(0.25f0 0f0 1f0 1f0) (color-list (make-color 1/4 -2 5))))
  (is (equal '(0f0 0f0 0f0 0.5f0)
             (color-list (make-color 0 0 0 0.5)))))

(test strokes-have-the-defaults-of-pdf
  "A stroke with no arguments is a line of width one, butt ends, mitered
joins, a limit of ten and no dashes."
  (is (equal '(:width 1d0 :cap :butt :join :miter :miter-limit 10d0
               :dash nil :phase 0d0)
             (stroke-list (make-stroke))))
  (is (equal '(:width 2.5d0 :cap :round :join :bevel :miter-limit 10d0
               :dash (3d0 1d0) :phase 1d0)
             (stroke-list (make-stroke :width 2.5 :cap :round
                                       :join :bevel :dash '(3 1)
                                       :phase 1)))))

(test a-stroke-with-a-wrong-cap-is-refused
  "A cap or a join that is not one of the three is an error."
  (signals error (make-stroke :cap :pointy))
  (signals error (make-stroke :join :sharp)))

(test images-need-four-bytes-a-pixel
  "A picture has four bytes for each pixel, clear when none are given, and
bytes of another number are an error."
  (is (= 24 (length (image-data (make-image 3 2)))))
  (is (every #'zerop (image-data (make-image 3 2))))
  (signals error (make-image 3 2 (make-array 23 :element-type
                                                '(unsigned-byte 8)))))

(test the-recording-canvas-keeps-order
  "What a recording canvas is told is kept as lists, in order."
  (let ((canvas (make-instance 'recording-canvas))
        (red (make-color 1 0 0)))
    (canvas-save canvas)
    (canvas-concat canvas (translation-matrix 3 4))
    (canvas-fill canvas (unit-square) red :nonzero)
    (canvas-restore canvas)
    (let ((operations (canvas-operations canvas)))
      (is (equal '(:save) (first operations)))
      (is (equal '(:concat (1d0 0d0 0d0 1d0 3d0 4d0)) (second operations)))
      (is (equal '(:fill ((:move 0d0 0d0) (:line 1d0 0d0) (:line 1d0 1d0)
                          (:line 0d0 1d0) (:close))
                    (1f0 0f0 0f0 1f0) :nonzero)
                 (third operations)))
      (is (equal '(:restore) (fourth operations))))))

(test clip-stroke-and-image-are-kept
  "A clip, a stroke and a picture are kept too."
  (let ((canvas (make-instance 'recording-canvas))
        (path (make-path))
        (image (make-image 1 1)))
    (path-move-to path 0 0)
    (path-line-to path 5 5)
    (canvas-clip canvas path :even-odd)
    (canvas-stroke canvas path (make-color 0 0 1) (make-stroke :width 2))
    (canvas-image canvas image)
    (destructuring-bind (clip stroke picture) (canvas-operations canvas)
      (is (equal '(:clip ((:move 0d0 0d0) (:line 5d0 5d0)) :even-odd)
                 clip))
      (is (eq :stroke (first stroke)))
      (is (equal '(0f0 0f0 1f0 1f0) (third stroke)))
      (is (= 2d0 (getf (fourth stroke) :width)))
      (is (eq image (second picture))))))

(test paths-are-copied-when-they-are-told
  "A path that is built on after it is told is as it was when it was
told."
  (let ((canvas (make-instance 'recording-canvas))
        (path (make-path)))
    (path-move-to path 0 0)
    (canvas-clip canvas path :nonzero)
    (path-line-to path 9 9)
    (is (equal '((:move 0d0 0d0))
               (second (first (canvas-operations canvas)))))))

(test saved-canvas-is-restored-on-the-way-out
  "WITH-SAVED-CANVAS restores when the body leaves by an error too."
  (let ((canvas (make-instance 'recording-canvas)))
    (ignore-errors
     (with-saved-canvas (canvas)
       (canvas-concat canvas (translation-matrix 1 1))
       (error "Out.")))
    (is (equal '(:save :concat :restore)
               (mapcar #'first (canvas-operations canvas))))))

(test restore-with-no-save-is-an-error
  "A restore that has no save to bring back is refused, and so is one
too many."
  (let ((canvas (make-instance 'recording-canvas)))
    (signals error (canvas-restore canvas))
    (canvas-save canvas)
    (canvas-restore canvas)
    (signals error (canvas-restore canvas))))
