(defpackage :yogi-tests/library/pdf-content
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi-tests/library/pdf-file
                #:build-pdf)
  (:import-from :yogi/library/canvas
                #:canvas-operations
                #:image-data
                #:image-height
                #:image-width
                #:recording-canvas)
  (:import-from :yogi/library/pdf-file
                #:get-object
                #:open-pdf)
  (:import-from :yogi/library/pdf-page
                #:document-pages)
  (:import-from :yogi/library/pdf-function
                #:call-pdf-function
                #:make-pdf-function)
  (:import-from :yogi/library/pdf-color
                #:colorspace-rgb
                #:parse-colorspace)
  (:import-from :yogi/library/pdf-content
                #:render-page)
  (:export #:page-doc
           #:render
           #:stream-object
           #:kinds)
  (:documentation "Tests for the PDF functions, colors, images and the
content interpreter of the library."))

(in-package :yogi-tests/library/pdf-content)

;;; Code:

(in-suite library-suite)

(defun stream-object (dict data)
  "Return the text of a stream object with DICT, to which the length is
added, and DATA."
  (format nil "<< /Length ~D ~A >>~%stream~%~A~%endstream"
          (length data) dict data))

(defun page-doc (content &key (resources "<< >>") extra (page-extra ""))
  "Return a document of one page 100 by 200 that has CONTENT and
RESOURCES, and the objects EXTRA, which are numbered from 5."
  (open-pdf
   (build-pdf (append
               (list "<< /Type /Catalog /Pages 2 0 R >>"
                     "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"
                     (format nil "<< /Type /Page /Parent 2 0 R ~
/MediaBox [0 0 100 200] /Resources ~A /Contents 4 0 R ~A >>"
                             resources page-extra)
                     (stream-object "" content))
               extra))))

(defun render (doc)
  "Return what the first page of DOC does to a recording canvas."
  (let ((canvas (make-instance 'recording-canvas)))
    (render-page (aref (document-pages doc) 0) canvas)
    (canvas-operations canvas)))

(defun kinds (operations)
  "Return the kinds of OPERATIONS."
  (mapcar #'first operations))

(defun function-of (text &optional extra)
  "Return the function that the object TEXT makes."
  (let ((doc (page-doc "" :extra (cons text extra))))
    (make-pdf-function doc (get-object doc 5))))

(test an-exponential-function-goes-between-its-ends
  "Type 2 is C0 + x^N (C1 - C0)."
  (let ((f (function-of "<< /FunctionType 2 /Domain [0 1] /C0 [0 0]
/C1 [1 0.5] /N 1 >>")))
    (is (equal '(0.5d0 0.25d0) (mapcar (lambda (x) (float x 1d0))
                                       (call-pdf-function f 0.5))))))

(test a-calculator-function-is-run
  "Type 4 runs its program on the stack."
  (let ((f (function-of (stream-object
                         "/FunctionType 4 /Domain [0 1] /Range [0 1 0 1]"
                         "{ dup 2 mul exch 1 exch sub }"))))
    (is (equal '(1.0d0 0.5d0)
               (mapcar (lambda (x) (float x 1d0))
                       (call-pdf-function f 0.5))))))

(test a-stitching-function-picks-its-piece
  "Type 3 gives each part of the domain to a function."
  (let ((f (function-of "<< /FunctionType 3 /Domain [0 1] /Bounds [0.5]
/Encode [0 1 0 1] /Functions [6 0 R 7 0 R] >>"
                        (list "<< /FunctionType 2 /Domain [0 1] /C0 [0]
/C1 [1] /N 1 >>"
                              "<< /FunctionType 2 /Domain [0 1] /C0 [10]
/C1 [20] /N 1 >>"))))
    (is (= 0.5d0 (float (first (call-pdf-function f 0.25)) 1d0)))
    (is (= 15d0 (float (first (call-pdf-function f 0.75)) 1d0)))))

(defun rgb-of (doc object &rest components)
  "Return the red, green and blue of COMPONENTS in the space OBJECT."
  (multiple-value-list
   (colorspace-rgb (parse-colorspace doc object nil) components)))

(test colors-become-red-green-and-blue
  "Gray, CMYK and indexed spaces are changed to RGB."
  (let ((doc (page-doc "")))
    (is (equal '(0.5d0 0.5d0 0.5d0)
               (mapcar (lambda (x) (float x 1d0))
                       (rgb-of doc :|DeviceGray| 0.5))))
    (is (equal '(1d0 1d0 1d0)
               (mapcar (lambda (x) (float x 1d0))
                       (rgb-of doc :|DeviceCMYK| 0 0 0 0))))
    (is (equal '(0d0 0d0 0d0)
               (mapcar (lambda (x) (float x 1d0))
                       (rgb-of doc :|DeviceCMYK| 0 0 0 1))))))

(test a-fill-is-made-in-the-color-and-the-matrix-of-the-page
  "A rectangle that is filled is a fill of a path in that color, after the
transform that puts the page where the canvas wants it."
  (let ((ops (render (page-doc "1 0 0 rg 10 20 30 40 re f"))))
    (is (equal '(:save :concat :fill :restore) (kinds ops)))
    (let ((fill (third ops)))
      (is (equalp '(1 0 0 1) (third fill)))
      (is (eq :nonzero (fourth fill)))
      (is (equal '(:move 10d0 20d0) (first (second fill)))))))

(test the-state-is-kept-and-brought-back
  "Q brings back the color and the matrix that q kept."
  (let ((ops (render (page-doc "0 0 1 rg q 0 1 0 rg 2 0 0 2 0 0 cm Q
0 0 5 5 re f"))))
    (is (equal '(:save :concat :save :concat :restore :fill :restore)
               (kinds ops)))
    (is (equalp '(0 0 1 1) (third (sixth ops))))))

(test a-clip-is-made-after-the-path-is-painted
  "W makes the clip when the path ends."
  (let ((ops (render (page-doc "0 0 10 10 re W n 0 g 0 0 5 5 re f"))))
    (is (equal '(:save :concat :clip :fill :restore) (kinds ops)))))

(test lines-are-stroked-as-they-were-set
  "The width, cap, join and dash are kept for the stroke."
  (let* ((ops (render (page-doc "3 w 1 J 2 j [4 2] 1 d 0 0 m 5 5 l S")))
         (stroke (fourth (third ops))))
    (is (eq :stroke (first (third ops))))
    (is (= 3d0 (getf stroke :width)))
    (is (eq :round (getf stroke :cap)))
    (is (eq :bevel (getf stroke :join)))
    (is (equal '(4d0 2d0) (getf stroke :dash)))
    (is (= 1d0 (getf stroke :phase)))))

(test a-transparent-graphics-state-sets-the-alpha
  "ca of an ExtGState is the alpha of the fill."
  (let ((ops (render (page-doc "/G gs 0 0 5 5 re f"
                               :resources "<< /ExtGState
<< /G << /ca 0.5 >> >> >>"))))
    (is (= 0.5 (fourth (third (third ops)))))))

(test a-form-is-run-inside-the-page
  "A form has its matrix and its own resources and clip."
  (let ((ops (render (page-doc
                      "/F Do"
                      :resources "<< /XObject << /F 5 0 R >> >>"
                      :extra (list (stream-object
                                    "/Type /XObject /Subtype /Form
/BBox [0 0 10 10] /Matrix [2 0 0 2 0 0]"
                                    "0 1 0 rg 0 0 5 5 re f"))))))
    (is (equal '(:save :concat :save :concat :clip :fill :restore :restore)
               (kinds ops)))))

(test a-form-that-holds-itself-ends
  "A form that does itself is stopped, not run forever."
  (let ((ops (render (page-doc
                      "/F Do"
                      :resources "<< /XObject << /F 5 0 R >> >>"
                      :extra (list (stream-object
                                    "/Type /XObject /Subtype /Form
/BBox [0 0 10 10] /Resources << /XObject << /F 5 0 R >> >>"
                                    "/F Do"))))))
    (is (eq :save (first (kinds ops))))
    (is (eq :restore (car (last (kinds ops)))))))

(test an-image-is-drawn-with-its-colors
  "An RGB image of two points is drawn at its size and in its bytes."
  (let* ((ops (render (page-doc
                       "q 10 0 0 10 0 0 cm /I Do Q"
                       :resources "<< /XObject << /I 5 0 R >> >>"
                       :extra (list (stream-object
                                     "/Type /XObject /Subtype /Image
/Width 2 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8
/Filter /ASCIIHexDecode"
                                     "ff0000 0000ff>")))))
         (image (second (find :image ops :key #'first))))
    (is (= 2 (image-width image)))
    (is (= 1 (image-height image)))
    (is (equalp #(255 0 0 255 0 0 255 255)
                (subseq (image-data image) 0 8)))))

(test an-inline-image-is-drawn
  "BI, ID and EI make a picture."
  (let* ((ops (render (page-doc
                       "q 4 0 0 4 0 0 cm
BI /W 1 /H 1 /CS /G /BPC 8 /F /AHx ID 80> EI Q 0 g 0 0 1 1 re f")))
         (image (second (find :image ops :key #'first))))
    (is (not (null image)))
    (is (equalp #(128 128 128 255) (subseq (image-data image) 0 4)))
    (is (find :fill ops :key #'first))))

(test a-turned-page-turns-the-matrix
  "The first transform of a page that is turned by 90 degrees puts the
width and the height the other way round."
  (let* ((ops (render (page-doc "" :page-extra "/Rotate 90")))
         (m (second (second ops))))
    (is (eq :concat (first (second ops))))
    (is (equal '(0d0 -1d0 1d0 0d0 0d0 100d0)
               (mapcar (lambda (x) (float x 1d0)) m)))))

(test broken-content-is-skipped
  "Operators with too few operands, unknown ones and junk do no harm, and
the rest is run."
  (let ((ops (render (page-doc "re m 1 2 foo ) ] 0 0 4 4 re f"))))
    (is (find :fill ops :key #'first))))
