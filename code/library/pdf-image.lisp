(defpackage :yogi/library/pdf-image
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets
                #:octets)
  (:import-from :yogi/library/canvas
                #:make-image)
  (:import-from :yogi/library/jpeg
                #:decode-jpeg)
  (:import-from :yogi/library/ccitt
                #:decode-ccitt)
  (:import-from :yogi/library/jbig2
                #:decode-jbig2)
  (:import-from :yogi/library/jpx
                #:decode-jpx)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:pdf-dict-p
                #:pdf-stream-dict
                #:pdf-stream-p
                #:pdf-true-p)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:import-from :yogi/library/pdf-color
                #:colorspace-base
                #:colorspace-count
                #:colorspace-hival
                #:colorspace-kind
                #:colorspace-lookup
                #:colorspace-rgb
                #:device-cmyk
                #:device-gray
                #:device-rgb
                #:parse-colorspace)
  (:export #:decode-image
           #:*image-decoders*
           #:define-image-decoder
           #:unpack-samples)
  (:documentation "The pictures of PDF, made into the pictures of the
canvas: four bytes of red, green, blue and alpha for each point.

The samples are read at their depth of 1, 2, 4, 8 or 16 bits, changed by
the Decode array, and put through the color space. An image that is a mask
takes the color it is drawn in, and one that has a Mask, as a range of
colors or as another image, or an SMask, gets its alpha from there. The
pictures that are compressed as pictures, DCT, CCITT, JBIG2 and JPX, are
read by the decoders that DEFINE-IMAGE-DECODER has been given, which return
the samples; all four are here, and an image that has no decoder for
its filter is not drawn.
Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-image)

;;; Code:

(defvar *image-document* nil
  "The document of the image that is being read, so that a decoder can
fetch the streams that its parameters refer to.")

(defvar *image-alpha* nil
  "The alpha channel that a decoder found in the data of the image, as
bytes of the size of the image, or NIL. A decoder sets it, and the image
takes it for its alpha when its SMaskInData asks.")

(defvar *image-decoders* (make-hash-table :test 'eq)
  "The functions that read the pictures of a filter, by the name of it.")

(defun define-image-decoder (filter function)
  "Make FUNCTION the decoder of the picture filter FILTER, a keyword such as
:|DCTDecode|. It takes the bytes, the dictionary of the parameters or NIL,
and the dictionary of the image, and returns the bytes of the samples, a
row at a time at the depth of the image or 8 for a picture that has its
own, the number of components, and the depth, or NIL when it cannot read
the data. Return FILTER."
  (setf (gethash filter *image-decoders*) function)
  filter)

(defun unpack-samples (data width height components bits)
  "Return the samples of DATA, rows of WIDTH points of COMPONENTS values of
BITS bits, each row starting on a byte, as a vector of fixnums, one for
each value. Data that is too short gives zeros."
  (declare (type octets data) (type fixnum width height components bits)
           (optimize speed (safety 0)))
  (let* ((per-row (* width components))
         (row-bytes (ceiling (* per-row bits) 8))
         (out (make-array (* height per-row) :element-type 'fixnum
                                             :initial-element 0))
         (n (length data)))
    (declare (type fixnum per-row row-bytes))
    (dotimes (y height out)
      (let ((src (* y row-bytes))
            (dst (* y per-row)))
        (declare (type fixnum src dst))
        (case bits
          (8 (dotimes (i per-row)
               (when (< (+ src i) n)
                 (setf (aref out (+ dst i)) (aref data (+ src i))))))
          (16 (dotimes (i per-row)
                (let ((p (+ src (* 2 i))))
                  (when (< (1+ p) n)
                    (setf (aref out (+ dst i))
                          (+ (* 256 (aref data p)) (aref data (1+ p))))))))
          (t (let ((mask (1- (ash 1 bits))))
               (declare (type fixnum mask))
               (dotimes (i per-row)
                 (let* ((bit (* i bits))
                        (p (+ src (ash bit -3))))
                   (when (< p n)
                     (setf (aref out (+ dst i))
                           (logand mask
                                   (ash (aref data p)
                                        (+ (logand bit 7) bits
                                           -8))))))))))))
    out))

(defun image-keys (dict &rest keys)
  "Return the first of the entries KEYS that DICT has."
  (dolist (key keys)
    (let ((value (dict-get dict key)))
      (when value (return value)))))

(defun decode-array (doc dict default)
  "Return the Decode array of DICT as a list of doubles, or DEFAULT."
  (let ((array (let ((v (resolve doc (image-keys dict :|Decode| :|D|))))
                 (and (simple-vector-p v) v))))
    (if array
        (map 'list (lambda (x) (float (resolve doc x) 1d0)) array)
        default)))

(defun image-samples (doc stream dict width height bits components)
  "Return the samples of the image STREAM as UNPACK-SAMPLES does, and the
components and bits at which they were read, or NIL when the data cannot be
read."
  (multiple-value-bind (data filter params) (stream-data doc stream)
    (cond
      (filter
       (let ((decoder (gethash filter *image-decoders*))
             (*image-document* doc))
         (when decoder
           (multiple-value-bind (bytes n b)
               (funcall decoder data params dict)
             (when bytes
               (values (unpack-samples bytes width height (or n components)
                                       (or b bits))
                       (or n components) (or b bits)))))))
      (t (values (unpack-samples data width height components bits)
                 components bits)))))

(defun fill-bytes (red green blue)
  "Return the bytes of the color RED, GREEN, BLUE, each 0 to 1."
  (flet ((b (x) (round (* 255 (max 0 (min 1 x))))))
    (values (b red) (b green) (b blue))))

(defun stencil-image (doc stream dict width height fill)
  "Return the picture of the image mask STREAM, in the color FILL, a list of
red, green and blue."
  (let* ((decode (decode-array doc dict '(0d0 1d0)))
         (invert (> (first decode) (second decode)))
         (samples (image-samples doc stream dict width height 1 1))
         (image (make-image width height))
         (data (image-data* image)))
    (when samples
      (multiple-value-bind (r g b) (apply #'fill-bytes fill)
        (dotimes (i (* width height))
          (let ((paint (if invert
                           (= 1 (aref samples i))
                           (= 0 (aref samples i)))))
            (setf (aref data (* 4 i)) r
                  (aref data (+ 1 (* 4 i))) g
                  (aref data (+ 2 (* 4 i))) b
                  (aref data (+ 3 (* 4 i))) (if paint 255 0))))))
    (and samples image)))

(defun image-data* (image)
  "Return the bytes of IMAGE."
  (yogi/library/canvas:image-data image))

(defun gray-values (doc stream width height)
  "Return the values from 0 to 255 of the gray image STREAM, as a vector of
the points of it, with its width and height, or NIL."
  (let* ((dict (pdf-stream-dict stream))
         (w (ref-number doc dict :|Width| width))
         (h (ref-number doc dict :|Height| height))
         (bits (ref-number doc dict :|BitsPerComponent| 8))
         (mask-p (pdf-true-p (ref doc dict :|ImageMask|))))
    (multiple-value-bind (samples n b)
        (image-samples doc stream dict w h (if mask-p 1 bits) 1)
      (declare (ignore n))
      (when samples
        (let* ((b (if mask-p 1 b))
               (maxv (float (1- (ash 1 b)) 1d0))
               (decode (decode-array doc dict '(0d0 1d0)))
               (out (make-octets (* w h))))
          (dotimes (i (* w h))
            (let ((v (+ (first decode)
                        (* (/ (aref samples i) maxv)
                           (- (second decode) (first decode))))))
              (setf (aref out i)
                    (round (* 255 (max 0 (min 1 v)))))))
          (values out w h mask-p))))))

(defun color-key-p (samples base components ranges)
  "True when the point at BASE of SAMPLES has every one of its COMPONENTS in
the pair of RANGES that is for it."
  (loop :for k :below components
        :for (lo hi) :on ranges :by #'cddr
        :always (<= lo (aref samples (+ base k)) hi)))

(defun decode-image (doc stream resources &key (fill '(0d0 0d0 0d0))
                                            dict)
  "Return the picture that the image STREAM is, or NIL when it cannot be
read. RESOURCES is where the color space names are looked up. FILL is the
red, green and blue, each 0 to 1, that an image mask is drawn in. For an
inline image, STREAM is made by the reader of the page and DICT is its
dictionary, with the short keys."
  (let* ((dict (or dict (pdf-stream-dict stream)))
         (width (ref-number doc dict :|Width|
                            (ref-number doc dict :|W| 0)))
         (height (ref-number doc dict :|Height|
                             (ref-number doc dict :|H| 0)))
         (mask-p (pdf-true-p (resolve doc (image-keys dict :|ImageMask|
                                                      :|IM|)))))
    (when (or (<= width 0) (<= height 0) (> (* width height) 200000000))
      (return-from decode-image nil))
    (when mask-p
      (return-from decode-image
        (stencil-image doc stream dict width height fill)))
    (let* ((bits (let ((b (resolve doc (image-keys dict :|BitsPerComponent|
                                                   :|BPC|))))
                   (if (integerp b) b 8)))
           (cs-object (image-keys dict :|ColorSpace| :|CS|))
           (space (if cs-object
                      (parse-colorspace doc cs-object resources)
                      (device-gray)))
           (components (colorspace-count space))
           (alpha nil))
      (multiple-value-bind (samples n b)
          (let ((*image-alpha* nil))
            (multiple-value-prog1
                (image-samples doc stream dict width height bits
                               components)
              (setf alpha *image-alpha*)))
        (unless samples (return-from decode-image nil))
        (setf components n bits b)
        (when (/= n (colorspace-count space))
          (setf space (case n
                        (1 (device-gray))
                        (3 (device-rgb))
                        (4 (device-cmyk))
                        (t space))))
        (let* ((maxv (float (1- (ash 1 bits)) 1d0))
               (indexed (eq (colorspace-kind space) :indexed))
               (default (if indexed
                            (list 0d0 maxv)
                            (loop :repeat components
                                  :append (if (eq (colorspace-kind space)
                                                  :lab)
                                              '(0d0 1d0) '(0d0 1d0)))))
               (decode (decode-array doc dict default))
               (plain (equal decode default))
               (image (make-image width height))
               (out (image-data* image))
               (key (let ((m (resolve doc (dict-get dict :|Mask|))))
                      (and (simple-vector-p m)
                           (map 'list (lambda (x) (resolve doc x)) m))))
               (cache (make-hash-table :test 'equal)))
          (declare (type (simple-array fixnum (*)) samples))
          (dotimes (i (* width height))
            (let ((base (* i components)))
              (multiple-value-bind (r g bl)
                  (cond
                    ((and plain (eq (colorspace-kind space) :rgb)
                          (= bits 8))
                     (values (aref samples base) (aref samples (+ base 1))
                             (aref samples (+ base 2))))
                    ((and plain (eq (colorspace-kind space) :gray)
                          (= bits 8))
                     (let ((v (aref samples base))) (values v v v)))
                    (t
                     (let* ((comps
                              (loop :for k :below components
                                    :for (d0 d1) :on decode :by #'cddr
                                    :collect
                                    (if indexed
                                        (+ d0 (* (aref samples (+ base k))
                                                 (/ (- d1 d0) maxv)))
                                        (+ d0 (* (/ (aref samples
                                                          (+ base k))
                                                   maxv)
                                                 (- d1 d0))))))
                            (hit (gethash comps cache)))
                       (unless hit
                         (setf hit (multiple-value-list
                                    (multiple-value-bind (r g b)
                                        (colorspace-rgb space comps)
                                      (fill-bytes r g b)))
                               (gethash comps cache) hit))
                       (values (first hit) (second hit) (third hit)))))
                (setf (aref out (* 4 i)) r
                      (aref out (+ 1 (* 4 i))) g
                      (aref out (+ 2 (* 4 i))) bl
                      (aref out (+ 3 (* 4 i)))
                      (if (and key (color-key-p samples base components key))
                          0
                          255)))))
          (apply-masks doc dict image alpha))))))

(defun apply-alpha (image alpha)
  "Put the bytes ALPHA, one for each point of IMAGE, into its alpha."
  (let ((out (image-data* image)))
    (dotimes (i (min (length alpha) (floor (length out) 4)) image)
      (setf (aref out (+ 3 (* 4 i)))
            (min (aref alpha i) (aref out (+ 3 (* 4 i))))))))

(defun apply-masks (doc dict image &optional alpha)
  "Put the alpha of the SMask or the Mask that the image DICT has into
IMAGE, and return a picture, which is a bigger one when the mask is. ALPHA,
the channel that the decoder found, is used when the SMaskInData of the
image asks for it and there is no SMask."
  (let* ((smask (resolve doc (dict-get dict :|SMask|)))
         (mask (resolve doc (dict-get dict :|Mask|)))
         (source (cond ((pdf-stream-p smask) smask)
                       ((pdf-stream-p mask) mask))))
    (if (null source)
        (if (and alpha (plusp (or (dict-integer dict :|SMaskInData|) 0)))
            (apply-alpha image alpha)
            image)
        (multiple-value-bind (values mw mh stencil)
            (gray-values doc source (yogi/library/canvas:image-width image)
                         (yogi/library/canvas:image-height image))
          (if (null values)
              image
              (let* ((iw (yogi/library/canvas:image-width image))
                     (ih (yogi/library/canvas:image-height image))
                     (w (max iw mw)) (h (max ih mh))
                     (result (make-image w h))
                     (in (image-data* image))
                     (out (image-data* result)))
                (dotimes (y h)
                  (let ((iy (min (1- ih) (floor (* y ih) h)))
                        (my (min (1- mh) (floor (* y mh) h))))
                    (dotimes (x w)
                      (let* ((ix (min (1- iw) (floor (* x iw) w)))
                             (mx (min (1- mw) (floor (* x mw) w)))
                             (src (* 4 (+ (* iy iw) ix)))
                             (dst (* 4 (+ (* y w) x)))
                             (v (aref values (+ (* my mw) mx))))
                        (setf (aref out dst) (aref in src)
                              (aref out (+ dst 1)) (aref in (+ src 1))
                              (aref out (+ dst 2)) (aref in (+ src 2))
                              (aref out (+ dst 3))
                              (if stencil
                                  (if (zerop v) 255 0)
                                  (min v (aref in (+ src 3)))))))))
                result))))))

;;; The decoders that are here

(defun dict-integer (dict key &optional default)
  "Return the integer that KEY has in DICT, or DEFAULT."
  (let ((v (and (pdf-dict-p dict) (dict-get dict key))))
    (if (realp v) (round v) default)))

(defun resize-samples (data width height components new-width new-height)
  "Return the samples DATA, of WIDTH by HEIGHT with COMPONENTS, taken to
NEW-WIDTH by NEW-HEIGHT by the nearest point."
  (let ((out (make-octets (* new-width new-height components))))
    (dotimes (y new-height out)
      (let ((sy (min (1- height) (floor (* y height) new-height))))
        (dotimes (x new-width)
          (let ((sx (min (1- width) (floor (* x width) new-width))))
            (dotimes (k components)
              (setf (aref out (+ k (* components (+ x (* y new-width)))))
                    (aref data (+ k (* components
                                       (+ sx (* sy width)))))))))))))

(defun image-size-of (dict)
  "Return the Width and Height that the image DICT gives."
  (values (or (dict-integer dict :|Width|) (dict-integer dict :|W|) 0)
          (or (dict-integer dict :|Height|) (dict-integer dict :|H|) 0)))

(define-image-decoder
    :|DCTDecode|
  (lambda (data params dict)
    (handler-case
        (multiple-value-bind (out w h n)
            (decode-jpeg data :color-transform
                         (dict-integer params :|ColorTransform|))
          (multiple-value-bind (tw th) (image-size-of dict)
            (if (and (plusp tw) (plusp th) (or (/= w tw) (/= h th)))
                (values (resize-samples out w h n tw th) n 8)
                (values out n 8))))
      (error () nil))))

(defun refit-bits (data width height new-width new-height)
  "Return the one bit rows of DATA, WIDTH by HEIGHT, cut or padded with
white to NEW-WIDTH by NEW-HEIGHT."
  (let* ((stride (ceiling width 8))
         (new-stride (ceiling new-width 8))
         (out (make-octets (* new-stride new-height))))
    (fill out 255)
    (dotimes (y (min height new-height))
      (dotimes (x (min width new-width))
        (let ((bit (logand 1 (ash (aref data (+ (ash x -3) (* y stride)))
                                  (- (- 7 (logand x 7))))))
              (at (+ (ash x -3) (* y new-stride))))
          (when (= bit 0)
            (setf (aref out at)
                  (logand (aref out at)
                          (lognot (ash 128 (- (logand x 7))))))))))
    out))

(define-image-decoder
    :|JBIG2Decode|
  (lambda (data params dict)
    (handler-case
        (let* ((doc *image-document*)
               (stream (and doc (pdf-dict-p params)
                            (resolve doc (dict-get params :|JBIG2Globals|))))
               (globals (and (pdf-stream-p stream)
                             (values (stream-data doc stream)))))
          (multiple-value-bind (bytes w h) (decode-jbig2 data globals)
            (multiple-value-bind (tw th) (image-size-of dict)
              (if (and (> tw 0) (> th 0) (or (/= w tw) (/= h th)))
                  (values (refit-bits bytes w h tw th) 1 1)
                  (values bytes 1 1)))))
      (error () nil))))

(define-image-decoder
    :|CCITTFaxDecode|
  (lambda (data params dict)
    (handler-case
        (multiple-value-bind (tw th) (image-size-of dict)
          (declare (ignore tw))
          (let ((rows (or (dict-integer params :|Rows|) th 0)))
            (values
             (decode-ccitt
              data
              :k (dict-integer params :|K| 0)
              :columns (dict-integer params :|Columns| 1728)
              :rows rows
              :black-is-1 (and (pdf-dict-p params)
                               (pdf-true-p (dict-get params :|BlackIs1|)))
              :byte-align (and (pdf-dict-p params)
                               (pdf-true-p
                                (dict-get params :|EncodedByteAlign|))))
             1 1)))
      (error () nil))))

(defun indexed-space-p (doc object)
  "True when the color space OBJECT of an image is an Indexed one."
  (let ((o (resolve doc object)))
    (and (simple-vector-p o) (plusp (length o))
         (member (resolve doc (aref o 0)) '(:|Indexed| :|I|))
         t)))

(define-image-decoder
    :|JPXDecode|
  (lambda (data params dict)
    (declare (ignore params))
    (handler-case
        (let* ((doc *image-document*)
               (cs (and doc (pdf-dict-p dict)
                        (dict-get dict :|ColorSpace|)))
               (indexed (and cs (indexed-space-p doc cs))))
          (multiple-value-bind (bytes w h n space alpha)
              (decode-jpx data :expand-palette (not indexed))
            (declare (ignore space))
            (let* ((keep (cond ((member n '(1 3 4)) n)
                               ((> n 3) 3)
                               (t 1)))
                   (bytes (if (= keep n)
                              bytes
                              (let ((out (make-octets (* w h keep))))
                                (dotimes (i (* w h) out)
                                  (dotimes (k keep)
                                    (setf (aref out (+ k (* i keep)))
                                          (aref bytes (+ k (* i n))))))))))
              (multiple-value-bind (tw th) (image-size-of dict)
                (when (and (plusp tw) (plusp th) (or (/= w tw) (/= h th)))
                  (setf bytes (resize-samples bytes w h keep tw th)
                        alpha (and alpha
                                   (resize-samples alpha w h 1 tw th))))
                (setf *image-alpha* alpha)
                (values bytes keep 8)))))
      (error () nil))))
