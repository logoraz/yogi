(defpackage :yogi/tests/library/pdf-writer
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi/tests/suite
                #:library-suite)
  (:import-from :yogi/library/path
                #:make-path
                #:path-rectangle)
  (:import-from :yogi/library/canvas
                #:canvas-begin-group
                #:canvas-blend-mode
                #:canvas-clip
                #:canvas-end-group
                #:canvas-fill
                #:canvas-image
                #:canvas-operations
                #:canvas-restore
                #:canvas-save
                #:canvas-soft-mask
                #:canvas-stroke
                #:image-data
                #:make-color
                #:make-image
                #:make-stroke
                #:recording-canvas)
  (:import-from :yogi/library/pdf-file
                #:open-pdf)
  (:import-from :yogi/library/pdf-page
                #:document-pages
                #:page-size)
  (:import-from :yogi/library/pdf-content
                #:render-page)
  (:import-from :yogi/library/pdf-writer
                #:make-pdf-writer
                #:pdf-writer-new-page
                #:pdf-writer-octets)
  (:documentation "Tests of the PDF writer: what is drawn on a page of it
is read back by the reader of yogi, which draws it on a recording canvas,
and the operations are those that were told."))

(in-package :yogi/tests/library/pdf-writer)

(in-suite library-suite)

(defun rect (x y w h)
  "Return the path of the rectangle."
  (path-rectangle (make-path) x y w h))

(defun round-trip (width height function &key (scale 1))
  "Draw on a page of WIDTH by HEIGHT points with FUNCTION, write the
file, read it, draw its page on a recording canvas, and return the
operations and the size of the page."
  (let* ((writer (make-pdf-writer))
         (canvas (pdf-writer-new-page writer width height :scale scale)))
    (funcall function canvas)
    (let* ((doc (open-pdf (pdf-writer-octets writer)))
           (page (aref (document-pages doc) 0))
           (recording (make-instance 'recording-canvas)))
      (render-page page recording :scale scale)
      (values (canvas-operations recording)
              (multiple-value-list (page-size page))))))

(defun ops (operations kind)
  "Return the operations of OPERATIONS that are of KIND."
  (remove kind operations :key #'first :test-not #'eq))

(test a-page-has-the-size-that-it-was-given
  "A page of 200 by 100 points is read back as that."
  (multiple-value-bind (operations size)
      (round-trip 200 100 (lambda (canvas) (declare (ignore canvas))))
    (declare (ignore operations))
    (is (equal '(200d0 100d0) (mapcar (lambda (x) (float x 1d0)) size)))))

(test a-fill-is-read-back-with-its-color-and-rule
  "A red fill with the even-odd rule is a fill of that color and rule."
  (let ((operations (round-trip
                     100 100
                     (lambda (canvas)
                       (canvas-fill canvas (rect 10 10 20 20)
                                    (make-color 1 0 0) :even-odd)))))
    (let ((fill (first (ops operations :fill))))
      (is (not (null fill)))
      (is (eq :even-odd (fourth fill)))
      (is (equal '(1.0 0.0 0.0) (subseq (third fill) 0 3))))))

(test the-alpha-of-a-color-is-kept
  "A fill of alpha one half is read back with it."
  (let* ((operations (round-trip
                      100 100
                      (lambda (canvas)
                        (canvas-fill canvas (rect 0 0 10 10)
                                     (make-color 0 1 0 0.5) :nonzero))))
         (fill (first (ops operations :fill))))
    (is (< (abs (- 0.5 (fourth (third fill)))) 0.01))))

(test a-stroke-is-read-back-with-its-line
  "The width, cap, join and dash of a stroke are kept."
  (let* ((operations (round-trip
                      100 100
                      (lambda (canvas)
                        (canvas-stroke canvas (rect 10 10 50 50)
                                       (make-color 0 0 0)
                                       (make-stroke :width 3 :cap :round
                                                    :join :bevel
                                                    :dash '(4 2))))))
         (stroke (first (ops operations :stroke)))
         (line (getf (fourth stroke) :width)))
    (is (= 3d0 line))
    (is (eq :round (getf (fourth stroke) :cap)))
    (is (eq :bevel (getf (fourth stroke) :join)))
    (is (equal '(4d0 2d0) (getf (fourth stroke) :dash)))))

(test a-clip-is-read-back
  "A clip with a rectangle is a clip."
  (let ((operations (round-trip
                     100 100
                     (lambda (canvas)
                       (canvas-save canvas)
                       (canvas-clip canvas (rect 0 0 50 50) :nonzero)
                       (canvas-fill canvas (rect 0 0 100 100)
                                    (make-color 0 0 1) :nonzero)
                       (canvas-restore canvas)))))
    (is (= 1 (length (ops operations :clip))))
    (is (= 1 (length (ops operations :fill))))))

(test a-picture-is-read-back-as-an-image-of-the-same-size
  "A picture of 3 by 2 points that is half clear gets an alpha, and keeps
its first point."
  (let* ((image (make-image 3 2))
         (data (image-data image)))
    (dotimes (i 6)
      (setf (aref data (* 4 i)) 200
            (aref data (+ 1 (* 4 i))) 100
            (aref data (+ 2 (* 4 i))) 50
            (aref data (+ 3 (* 4 i))) (if (< i 3) 255 128)))
    (let* ((operations (round-trip 100 100
                                   (lambda (canvas)
                                     (canvas-image canvas image))))
           (read (second (first (ops operations :image))))
           (out (image-data read)))
      (is (not (null read)))
      (is (= 3 (yogi/library/canvas:image-width read)))
      (is (equal '(200 100 50 255) (coerce (subseq out 0 4) 'list)))
      (is (= 128 (aref out (+ 3 (* 4 4))))))))

(test blend-modes-groups-and-masks-make-a-valid-file
  "A page that uses a blend mode, a group and a soft mask is read back
without an error, with its fills."
  (let* ((mask (make-image 100 100))
         (operations
           (progn
             (let ((data (image-data mask)))
               (dotimes (i (* 100 100))
                 (setf (aref data (+ 3 (* 4 i))) 255)))
             (round-trip
              100 100
              (lambda (canvas)
                (canvas-save canvas)
                (canvas-blend-mode canvas :multiply)
                (canvas-fill canvas (rect 0 0 10 10) (make-color 1 0 0)
                             :nonzero)
                (canvas-restore canvas)
                (canvas-begin-group canvas 0.5)
                (canvas-fill canvas (rect 5 5 10 10) (make-color 0 1 0)
                             :nonzero)
                (canvas-end-group canvas)
                (canvas-save canvas)
                (canvas-soft-mask canvas mask)
                (canvas-fill canvas (rect 20 20 10 10) (make-color 0 0 1)
                             :nonzero)
                (canvas-restore canvas))))))
    (is (>= (length (ops operations :fill)) 2))))

(test a-restore-with-no-save-is-an-error
  "The writer does not make a file that has an extra Q."
  (let* ((writer (make-pdf-writer))
         (canvas (pdf-writer-new-page writer 10 10)))
    (signals error (canvas-restore canvas))))

(test a-document-has-the-pages-that-were-added
  "Two pages are two pages when read back."
  (let ((writer (make-pdf-writer)))
    (pdf-writer-new-page writer 10 10)
    (pdf-writer-new-page writer 20 30)
    (let ((doc (open-pdf (pdf-writer-octets writer))))
      (is (= 2 (length (document-pages doc)))))))
