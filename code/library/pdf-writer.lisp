(defpackage :yogi/library/pdf-writer
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets)
  (:import-from :yogi/library/matrix
                #:identity-matrix
                #:make-matrix
                #:matrix-invert
                #:matrix-list
                #:matrix-multiply)
  (:import-from :yogi/library/path
                #:path-list)
  (:import-from :yogi/library/canvas
                #:canvas
                #:canvas-begin-group
                #:canvas-blend-mode
                #:canvas-clip
                #:canvas-concat
                #:canvas-end-group
                #:canvas-fill
                #:canvas-image
                #:canvas-restore
                #:canvas-save
                #:canvas-soft-mask
                #:canvas-stroke
                #:color-alpha
                #:color-blue
                #:color-green
                #:color-red
                #:image-data
                #:image-height
                #:image-width
                #:stroke-cap
                #:stroke-dash
                #:stroke-join
                #:stroke-miter-limit
                #:stroke-phase
                #:stroke-width)
  (:export #:pdf-writer
           #:make-pdf-writer
           #:pdf-writer-new-page
           #:pdf-writer-octets
           #:pdf-writer-write
           #:pdf-canvas)
  (:documentation "A canvas that writes PDF. A document is made, pages are
added to it, each a canvas that what is drawn is told to, and the document
is then taken as the bytes of a PDF file, or written to one. Anything that
draws on a canvas, such as RENDER-PAGE of the reader, can draw on a page of
it, so that a page is copied, or put through the transforms that a canvas
may have.

The space of a page canvas is that of the device, as RENDER-PAGE has it:
a point of the page is SCALE pixels, and the y axis goes up from the lower
left corner of the page; the page is as many points as it is told. What
is told to the canvas is written as the operators of PDF: paths are
filled, stroked and clipped; alpha and the blend modes are put in graphics
states; a picture is an image, with a soft mask of its own when it is not
opaque; a group is a form of the transparency group kind; and a soft mask
is a luminosity mask that is made from the alpha of its picture. Pictures
are written as they are, with no filter. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-writer)

;;; Code:


;;; Bytes

(defun bytes (&rest parts)
  "Return the octets that are the strings and the octet vectors PARTS one
after the other; a string is written as one byte for a character."
  (let ((size 0))
    (dolist (part parts)
      (incf size (length part)))
    (let ((out (make-octets size)) (at 0))
      (dolist (part parts out)
        (if (stringp part)
            (loop :for char :across part
                  :do (setf (aref out at) (logand 255 (char-code char)))
                      (incf at))
            (progn (replace out part :start1 at)
                   (incf at (length part))))))))

(defun num (x)
  "Return the number X as the text of a PDF number: no exponent, and at
most five digits after the point."
  (let* ((x (rational x))
         (sign (if (minusp x) "-" ""))
         (scaled (round (* (abs x) 100000))))
    (multiple-value-bind (whole part) (floor scaled 100000)
      (if (zerop part)
          (format nil "~A~D" (if (zerop whole) "" sign) whole)
          (format nil "~A~D.~A" sign whole
                  (string-right-trim "0" (format nil "~5,'0D" part)))))))

(defun nums (&rest numbers)
  "Return the numbers as text, with a space between."
  (format nil "~{~A~^ ~}" (mapcar #'num numbers)))

(defun stream-object (dictionary data)
  "Return the bytes of a stream object, whose DICTIONARY is the text of the
entries that go inside << >> besides the length, and whose contents are the
octets DATA."
  (bytes (format nil "<< ~A /Length ~D >>~%stream~%" dictionary
                 (length data))
         data (format nil "~%endstream")))


;;; The document

(defclass pdf-writer ()
  ((objects :initform (make-array 16 :adjustable t :fill-pointer 2
                                     :initial-element nil)
            :reader document-objects)
   (pages :initform '() :accessor document-pages))
  (:documentation "A PDF that is being written: the objects that have been
made, which are numbered from one, with the catalog and the tree of pages
the first two, and the pages."))

(defun make-pdf-writer ()
  "Return a document with no pages."
  (make-instance 'pdf-writer))

(defun reserve-object (document)
  "Return the number of a new object of DOCUMENT, that is given its bytes
by PUT-OBJECT."
  (vector-push-extend nil (document-objects document))
  (length (document-objects document)))

(defun put-object (document number bytes)
  "Give the object NUMBER of DOCUMENT its BYTES, the text of the object
without the number. Return NUMBER."
  (setf (aref (document-objects document) (1- number)) bytes)
  number)

(defun add-object (document bytes)
  "Make an object of DOCUMENT of BYTES and return its number."
  (put-object document (reserve-object document) bytes))


;;; A page

(defstruct (wstate (:copier copy-wstate))
  "What the writer knows of the graphics state at a point of a page: the
CTM from the space of the page, the alpha of fills and strokes and the
blend mode that have been put, as the last graphics state of the stream."
  (ctm (identity-matrix))
  (fill-alpha 1)
  (stroke-alpha 1)
  (blend :normal))

(defclass pdf-canvas (canvas)
  ((document :initarg :document :reader page-document)
   (width :initarg :width :reader page-width)
   (height :initarg :height :reader page-height)
   (scale :initarg :scale :reader page-scale)
   (resources :initarg :resources :reader page-resources)
   (out :initform (make-string-output-stream) :accessor page-out)
   (state :initform (make-wstate) :accessor page-state)
   (saved :initform '() :accessor page-saved)
   (groups :initform '() :accessor page-groups)
   (graphics :initform '() :accessor page-graphics)
   (xobjects :initform '() :accessor page-xobjects)
   (images :initform (make-hash-table :test 'eq) :reader page-images)
   (counter :initform 0 :accessor page-counter))
  (:documentation "A page of a PDF document, which is a canvas. WIDTH and
HEIGHT are in points, SCALE is how many pixels of the canvas there are in a
point, and RESOURCES is the number of the object that holds the resources
of the page. GRAPHICS and XOBJECTS are the entries that are put in them,
as (NAME . TEXT)."))

(defun pdf-writer-new-page (document width height &key (scale 1))
  "Add a page to DOCUMENT that is WIDTH by HEIGHT points and return its
canvas, in which a point is SCALE pixels, the y axis going up. What is
drawn on it ends up on the page."
  (let* ((scale (float scale 1d0))
         (canvas (make-instance 'pdf-canvas
                                :document document
                                :width (float width 1d0)
                                :height (float height 1d0)
                                :scale scale
                                :resources (reserve-object document))))
    (setf (document-pages document)
          (append (document-pages document) (list canvas)))
    ;; from the pixels of the canvas to the points
    (let ((base (make-matrix (/ scale) 0 0 (/ scale) 0 0)))
      (emit canvas "~A cm~%" (nums-of base))
      (setf (wstate-ctm (page-state canvas)) base))
    canvas))

(defun nums-of (matrix)
  "Return the six elements of MATRIX as the text of numbers."
  (apply #'nums (matrix-list matrix)))

(defun emit (canvas control &rest arguments)
  "Write the text that CONTROL makes of ARGUMENTS to the stream that is
being written of CANVAS."
  (apply #'format (page-out canvas) control arguments))

(defun fresh-name (canvas prefix)
  "Return a name for something in the resources of CANVAS, that starts with
PREFIX and has not been used."
  (format nil "~A~D" prefix (incf (page-counter canvas))))


;;; State: save, restore, concat

(defmethod canvas-save ((canvas pdf-canvas))
  "Write q and keep the state."
  (push (copy-wstate (page-state canvas)) (page-saved canvas))
  (emit canvas "q~%"))

(defmethod canvas-restore ((canvas pdf-canvas))
  "Write Q and bring the state back."
  (unless (page-saved canvas)
    (error "A restore with no save."))
  (setf (page-state canvas) (pop (page-saved canvas)))
  (emit canvas "Q~%"))

(defmethod canvas-concat ((canvas pdf-canvas) matrix)
  "Write cm for MATRIX and change the CTM that is kept."
  (let ((state (page-state canvas)))
    (setf (wstate-ctm state)
          (matrix-multiply matrix (wstate-ctm state)))
    (emit canvas "~A cm~%" (nums-of matrix))))


;;; Paths and painting

(defun emit-path (canvas path)
  "Write the operators of PATH."
  (dolist (item (path-list path))
    (ecase (first item)
      (:move (emit canvas "~A m~%" (apply #'nums (rest item))))
      (:line (emit canvas "~A l~%" (apply #'nums (rest item))))
      (:curve (emit canvas "~A c~%" (apply #'nums (rest item))))
      (:close (emit canvas "h~%")))))

(defun add-graphics (canvas dictionary)
  "Return the name of the graphics state of the text DICTIONARY in the
resources of CANVAS, which is made when there is none."
  (let ((entry (rassoc dictionary (page-graphics canvas) :test #'string=)))
    (if entry
        (car entry)
        (let ((name (fresh-name canvas "GS")))
          (push (cons name dictionary) (page-graphics canvas))
          name))))

(defun blend-name (mode)
  "Return the name that PDF gives the blend MODE, a keyword."
  (if (eq mode :normal)
      "Normal"
      (format nil "~{~A~}"
              (mapcar #'string-capitalize
                      (let ((text (string mode)) (parts '()) (from 0))
                        (loop :for at := (position #\- text :start from)
                              :do (push (subseq text from at) parts)
                                  (if at (setf from (1+ at)) (return)))
                        (nreverse parts))))))

(defun set-fill-alpha (canvas alpha)
  "Put the alpha of fills, ALPHA, in the graphics state, if it is not what
it was."
  (let ((state (page-state canvas)))
    (unless (= alpha (wstate-fill-alpha state))
      (setf (wstate-fill-alpha state) alpha)
      (emit canvas "/~A gs~%"
            (add-graphics canvas (format nil "<< /ca ~A >>" (num alpha)))))))

(defun set-stroke-alpha (canvas alpha)
  "Put the alpha of strokes, ALPHA, in the graphics state, if it is not what
it was."
  (let ((state (page-state canvas)))
    (unless (= alpha (wstate-stroke-alpha state))
      (setf (wstate-stroke-alpha state) alpha)
      (emit canvas "/~A gs~%"
            (add-graphics canvas (format nil "<< /CA ~A >>" (num alpha)))))))

(defmethod canvas-clip ((canvas pdf-canvas) path rule)
  "Write PATH and the clip operator."
  (emit-path canvas path)
  (emit canvas "~A n~%" (if (eq rule :even-odd) "W*" "W")))

(defmethod canvas-fill ((canvas pdf-canvas) path color rule)
  "Write the color, its alpha, PATH and the fill."
  (set-fill-alpha canvas (color-alpha color))
  (emit canvas "~A rg~%" (nums (color-red color) (color-green color)
                               (color-blue color)))
  (emit-path canvas path)
  (emit canvas "~A~%" (if (eq rule :even-odd) "f*" "f")))

(defmethod canvas-stroke ((canvas pdf-canvas) path color stroke)
  "Write the color, its alpha, how the line is drawn, PATH and the stroke."
  (set-stroke-alpha canvas (color-alpha color))
  (emit canvas "~A RG~%" (nums (color-red color) (color-green color)
                               (color-blue color)))
  (emit canvas "~A w ~D J ~D j ~A M~%"
        (num (stroke-width stroke))
        (ecase (stroke-cap stroke) (:butt 0) (:round 1) (:square 2))
        (ecase (stroke-join stroke) (:miter 0) (:round 1) (:bevel 2))
        (num (stroke-miter-limit stroke)))
  (emit canvas "[~A] ~A d~%" (apply #'nums (stroke-dash stroke))
        (num (stroke-phase stroke)))
  (emit-path canvas path)
  (emit canvas "S~%"))


;;; Pictures

(defun image-objects (canvas image)
  "Return the name of the image XObject that IMAGE is on CANVAS, made and
put in the document the first time."
  (or (gethash image (page-images canvas))
      (let* ((document (page-document canvas))
             (w (image-width image)) (h (image-height image))
             (data (image-data image))
             (rgb (make-octets (* 3 w h)))
             (alpha (make-octets (* w h)))
             (opaque t))
        (dotimes (i (* w h))
          (replace rgb data :start1 (* 3 i) :start2 (* 4 i)
                            :end2 (+ 3 (* 4 i)))
          (let ((a (aref data (+ 3 (* 4 i)))))
            (setf (aref alpha i) a)
            (when (/= a 255) (setf opaque nil))))
        (let* ((mask (unless opaque
                       (add-object
                        document
                        (stream-object
                         (format nil "/Type /XObject /Subtype /Image ~
                                      /Width ~D /Height ~D ~
                                      /ColorSpace /DeviceGray ~
                                      /BitsPerComponent 8" w h)
                         alpha))))
               (number (add-object
                        document
                        (stream-object
                         (format nil "/Type /XObject /Subtype /Image ~
                                      /Width ~D /Height ~D ~
                                      /ColorSpace /DeviceRGB ~
                                      /BitsPerComponent 8~@[ /SMask ~D 0 R~]"
                                 w h mask)
                         rgb)))
               (name (fresh-name canvas "Im")))
          (push (cons name (format nil "~D 0 R" number))
                (page-xobjects canvas))
          (setf (gethash image (page-images canvas)) name)))))

(defmethod canvas-image ((canvas pdf-canvas) image)
  "Write the image XObject of IMAGE, drawn in the unit square, which is
where PDF draws it."
  (emit canvas "/~A Do~%" (image-objects canvas image)))


;;; Blend mode, soft mask, groups

(defmethod canvas-blend-mode ((canvas pdf-canvas) mode)
  "Put the blend MODE in the graphics state."
  (let ((state (page-state canvas)))
    (unless (eq mode (wstate-blend state))
      (setf (wstate-blend state) mode)
      (emit canvas "/~A gs~%"
            (add-graphics canvas
                          (format nil "<< /BM /~A >>" (blend-name mode)))))))

(defun mask-form (canvas mask)
  "Return the number of the form that holds the picture MASK as a
luminosity of gray, in the space of the page, given the CTM that is now."
  (let* ((document (page-document canvas))
         (w (image-width mask)) (h (image-height mask))
         (data (image-data mask))
         (gray (make-octets (* w h)))
         (scale (page-scale canvas)))
    (dotimes (i (* w h))
      (setf (aref gray i) (aref data (+ 3 (* 4 i)))))
    (let* ((image (add-object
                   document
                   (stream-object
                    (format nil "/Type /XObject /Subtype /Image ~
                                 /Width ~D /Height ~D ~
                                 /ColorSpace /DeviceGray ~
                                 /BitsPerComponent 8" w h)
                    gray)))
           (base (make-matrix (/ scale) 0 0 (/ scale) 0 0))
           (inverse (matrix-invert (wstate-ctm (page-state canvas))))
           (name "M")
           (content (format nil "~A cm~%q ~A cm /~A Do Q~%" (nums-of base)
                            (nums w 0 0 h 0 0) name)))
      (add-object
       document
       (stream-object
        (format nil "/Type /XObject /Subtype /Form ~
                     /BBox [0 0 ~A] ~
                     ~@[/Matrix [~A] ~]~
                     /Group << /S /Transparency /CS /DeviceGray >> ~
                     /Resources << /XObject << /~A ~D 0 R >> >>"
                (nums (page-width canvas) (page-height canvas))
                (and inverse (nums-of inverse)) name image)
        (bytes content))))))

(defmethod canvas-soft-mask ((canvas pdf-canvas) mask)
  "Put a luminosity soft mask made from the alpha of the picture MASK in
the graphics state, or take the mask away when MASK is NIL."
  (emit canvas "/~A gs~%"
        (add-graphics
         canvas
         (if mask
             (format nil "<< /SMask << /Type /Mask /S /Luminosity /G ~D 0 R ~
                          /BC [0] >> >>"
                     (mask-form canvas mask))
             "<< /SMask /None >>"))))

(defmethod canvas-begin-group ((canvas pdf-canvas) alpha)
  "Start the stream of a form, in the space of the page, that the group is
drawn in. Keep ALPHA and the state, for the end; in the group the alpha is
one and the blend mode is the normal one."
  (let ((state (page-state canvas)))
    (push (list (page-out canvas) alpha (copy-wstate state))
          (page-groups canvas))
    (setf (page-out canvas) (make-string-output-stream))
    (setf (wstate-fill-alpha state) 1
          (wstate-stroke-alpha state) 1
          (wstate-blend state) :normal)
    (emit canvas "~A cm~%" (nums-of (wstate-ctm state)))))

(defmethod canvas-end-group ((canvas pdf-canvas))
  "Make the form of the group, and draw it with the alpha and the blend mode
that there were at the start."
  (unless (page-groups canvas)
    (error "An end of a group with no start."))
  (destructuring-bind (outer alpha before) (pop (page-groups canvas))
    (let* ((document (page-document canvas))
           (content (bytes (get-output-stream-string (page-out canvas))))
           (form (add-object
                  document
                  (stream-object
                   (format nil "/Type /XObject /Subtype /Form ~
                                /BBox [0 0 ~A] ~
                                /Group << /S /Transparency >> ~
                                /Resources ~D 0 R"
                           (nums (page-width canvas) (page-height canvas))
                           (page-resources canvas))
                   content)))
           (name (fresh-name canvas "Fm"))
           (state (page-state canvas))
           (inverse (matrix-invert (wstate-ctm state))))
      (setf (page-out canvas) outer)
      (push (cons name (format nil "~D 0 R" form)) (page-xobjects canvas))
      (setf (wstate-fill-alpha state) (wstate-fill-alpha before)
            (wstate-stroke-alpha state) (wstate-stroke-alpha before)
            (wstate-blend state) (wstate-blend before))
      (emit canvas "q~%")
      (when inverse (emit canvas "~A cm~%" (nums-of inverse)))
      (emit canvas "/~A gs~%"
            (add-graphics
             canvas
             (format nil "<< /ca ~A /CA ~A /BM /~A >>" (num alpha)
                     (num alpha) (blend-name (wstate-blend before)))))
      (emit canvas "/~A Do~%Q~%" name))))


;;; The file

(defun finish-page (document canvas catalog-pages)
  "Put the objects of the page CANVAS in DOCUMENT, with the tree of pages
CATALOG-PAGES as its parent, and return the number of the page."
  (when (page-groups canvas)
    (error "A group of a page is not ended."))
  (let* ((content (add-object
                   document
                   (stream-object
                    ""
                    (bytes (get-output-stream-string (page-out canvas))))))
         (resources
           (format nil "<< /ExtGState << ~{/~A ~A ~}>> ~
                        /XObject << ~{/~A ~A ~}>> >>"
                   (loop :for (name . text) :in (reverse
                                                 (page-graphics canvas))
                         :append (list name text))
                   (loop :for (name . text) :in (reverse
                                                 (page-xobjects canvas))
                         :append (list name text)))))
    (put-object document (page-resources canvas) (bytes resources))
    (add-object document
                (bytes (format nil "<< /Type /Page /Parent ~D 0 R ~
                                    /MediaBox [0 0 ~A] ~
                                    /Resources ~D 0 R /Contents ~D 0 R >>"
                               catalog-pages
                               (nums (page-width canvas)
                                     (page-height canvas))
                               (page-resources canvas) content)))))

(defun pdf-writer-octets (document)
  "Return the bytes of the PDF file that DOCUMENT is. The pages that have
been made are finished, so pages are not drawn on after this."
  (let* ((pages (mapcar (lambda (canvas)
                          (finish-page document canvas 2))
                        (document-pages document)))
         (objects (document-objects document)))
    (put-object document 1 (bytes "<< /Type /Catalog /Pages 2 0 R >>"))
    (put-object document 2
                (bytes (format nil "<< /Type /Pages /Count ~D ~
                                    /Kids [~{~D 0 R~^ ~}] >>"
                               (length pages) pages)))
    (let* ((parts (list (bytes (format nil "%PDF-1.7~%%~{~C~}~%"
                                      (mapcar #'code-char
                                              '(226 227 207 211))))))
           (offsets '())
           (at (length (first parts))))
      (loop :for number :from 1 :to (length objects)
            :for body := (aref objects (1- number))
            :do (let ((object (bytes (format nil "~D 0 obj~%" number)
                                     (or body "null")
                                     (format nil "~%endobj~%"))))
                  (push at offsets)
                  (incf at (length object))
                  (push object parts)))
      (let ((table (format nil "xref~%0 ~D~%0000000000 65535 f ~%~
                                ~{~10,'0D 00000 n ~%~}"
                           (1+ (length objects)) (reverse offsets))))
        (push (bytes table
                     (format nil "trailer~%<< /Size ~D /Root 1 0 R >>~%~
                                  startxref~%~D~%%%EOF~%"
                             (1+ (length objects)) at))
              parts))
      (apply #'bytes (reverse parts)))))

(defun pdf-writer-write (document path)
  "Write the PDF file that DOCUMENT is to PATH, replacing what is there,
and return PATH."
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence (pdf-writer-octets document) out))
  path)
