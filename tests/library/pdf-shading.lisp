(defpackage :yogi-tests/library/pdf-shading
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:signals
                #:test)
  (:import-from :yogi-tests/suite
                #:library-suite)
  (:import-from :yogi-tests/library/pdf-content
                #:kinds
                #:page-doc
                #:render
                #:stream-object)
  (:import-from :yogi/library/canvas
                #:image-data
                #:image-height
                #:image-width)
  (:documentation "Tests of the shadings and patterns drawn by the interpreter,
through small pages: the pictures that a shading makes, and the clip
and the cells of a pattern."))

(in-package :yogi-tests/library/pdf-shading)

(in-suite library-suite)

(defparameter *axial*
  "<< /ShadingType 2 /ColorSpace /DeviceRGB /Coords [0 0 100 0]
/Extend [true true]
/Function << /FunctionType 2 /Domain [0 1] /C0 [1 0 0] /C1 [0 0 1] /N 1 >>
>>")

(defun image-op (operations)
  "Return the first image drawn in OPERATIONS."
  (second (find :image operations :key #'first)))

(defun pixel (image column row)
  "Return the red, green and blue of the point of IMAGE."
  (let ((i (* 4 (+ column (* row (image-width image)))))
        (data (image-data image)))
    (list (aref data i) (aref data (+ i 1)) (aref data (+ i 2)))))

(test sh-draws-a-picture-of-the-axial-shading
  "The sh operator covers the page, red at the left and blue at the right."
  (let* ((doc (page-doc "/S1 sh"
                        :resources "<< /Shading << /S1 5 0 R >> >>"
                        :extra (list *axial*)))
         (image (image-op (render doc))))
    (is (not (null image)))
    (is (= 100 (image-width image)))
    (is (= 200 (image-height image)))
    (destructuring-bind (r g b) (pixel image 1 100)
      (is (and (> r 240) (< g 10) (< b 15))))
    (destructuring-bind (r g b) (pixel image 98 100)
      (is (and (< r 15) (< g 10) (> b 240))))))

(test a-shading-pattern-fills-inside-the-clip-of-the-path
  "A fill with a shading pattern clips to the path and draws a picture."
  (let* ((doc (page-doc "/Pattern cs /P1 scn 0 0 50 50 re f"
                        :resources "<< /Pattern << /P1 5 0 R >> >>"
                        :extra (list (format nil "<< /PatternType 2
/Shading ~A >>" *axial*))))
         (operations (render doc)))
    (is (member :clip (kinds operations)))
    (is (not (null (image-op operations))))))

(test a-tiling-pattern-runs-its-cell-for-each-tile
  "A cell of 10 by 10 that fills a square is drawn 25 times in 50 by 50."
  (let* ((cell (stream-object "/Type /Pattern /PatternType 1 /PaintType 1
/TilingType 1 /BBox [0 0 10 10] /XStep 10 /YStep 10 /Resources << >>"
                              "0 1 0 rg 0 0 5 5 re f"))
         (doc (page-doc "/Pattern cs /P1 scn 0 0 50 50 re f"
                        :resources "<< /Pattern << /P1 5 0 R >> >>"
                        :extra (list cell)))
         (fills (count :fill (kinds (render doc)))))
    (is (>= fills 25))
    (is (< fills 60))))

(test a-stroke-with-a-pattern-is-filled-with-the-pattern
  "A pattern stroke is the pattern filled inside the outline of the line."
  (let* ((doc (page-doc "/Pattern CS /P1 SCN 5 w 0 0 50 50 re S"
                        :resources "<< /Pattern << /P1 5 0 R >> >>"
                        :extra (list (format nil "<< /PatternType 2
/Shading ~A >>" *axial*))))
         (kinds (kinds (render doc))))
    (is (member :clip kinds))
    (is (member :image kinds))
    (is (not (member :stroke kinds)))))
