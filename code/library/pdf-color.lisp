(defpackage :yogi/library/pdf-color
  (:use :cl)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:pdf-dict-p
                #:pdf-stream-p
                #:pdf-string-p)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:import-from :yogi/library/pdf-function
                #:make-pdf-function)
  (:export #:colorspace
           #:colorspace-kind
           #:colorspace-count
           #:colorspace-initial
           #:colorspace-base
           #:colorspace-hival
           #:colorspace-lookup
           #:colorspace-rgb
           #:parse-colorspace
           #:device-gray
           #:device-rgb
           #:device-cmyk
           #:cmyk-rgb)
  (:documentation "The color spaces of PDF, and their conversion to red,
green and blue. The device spaces are direct; the CIE based ones, CalGray,
CalRGB and ICCBased, are taken as the device space of as many components,
which is what a viewer without color management does; Lab is converted
through its white point; Indexed looks the color up in its table in the
base space; and Separation and DeviceN run their tint transform into the
alternate space. A conversion takes a list of the components, each as the
file has it, and returns red, green and blue as numbers from 0 to 1.
Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-color)

;;; Code:

(defstruct (colorspace (:copier nil))
  "A color space: its KIND, the COUNT of components, the CONVERT function of
a list of components to a list of red, green and blue, the INITIAL
components, and for Indexed the BASE space, the HIVAL and the LOOKUP table,
and for Pattern the BASE too, or NIL."
  (kind :gray :type keyword)
  (count 1 :type fixnum)
  (convert #'identity :type function)
  (initial '(0d0) :type list)
  (base nil)
  (hival 0 :type fixnum)
  (lookup nil))

(defun clamp (x)
  "Return X as a double held from 0 to 1."
  (declare (type real x))
  (float (max 0 (min 1 x)) 1d0))

(defun cmyk-rgb (c m y k)
  "Return the red, green and blue of a color of the four inks C, M, Y and
K, each from 0 to 1."
  (let ((c (clamp c)) (m (clamp m)) (y (clamp y)) (k (clamp k)))
    (let ((w (- 1d0 k)))
      (values (* (- 1d0 c) w) (* (- 1d0 m) w) (* (- 1d0 y) w)))))

(defun colorspace-rgb (space components)
  "Return the red, green and blue, from 0 to 1, of the color that the list
COMPONENTS is in SPACE."
  (let ((rgb (funcall (colorspace-convert space) components)))
    (values (clamp (first rgb)) (clamp (second rgb)) (clamp (third rgb)))))

(defun gray-space ()
  "Return a gray space."
  (make-colorspace :kind :gray :count 1 :initial '(0d0)
                   :convert (lambda (c) (let ((g (clamp (or (first c) 0))))
                                          (list g g g)))))

(defun rgb-space ()
  "Return a red green blue space."
  (make-colorspace :kind :rgb :count 3 :initial '(0d0 0d0 0d0)
                   :convert (lambda (c)
                              (list (clamp (or (first c) 0))
                                    (clamp (or (second c) 0))
                                    (clamp (or (third c) 0))))))

(defun cmyk-space ()
  "Return a cyan magenta yellow black space."
  (make-colorspace :kind :cmyk :count 4 :initial '(0d0 0d0 0d0 1d0)
                   :convert (lambda (c)
                              (multiple-value-list
                               (cmyk-rgb (or (first c) 0) (or (second c) 0)
                                         (or (third c) 0)
                                         (or (fourth c) 0))))))

(defun device-gray () "Return DeviceGray." (gray-space))
(defun device-rgb () "Return DeviceRGB." (rgb-space))
(defun device-cmyk () "Return DeviceCMYK." (cmyk-space))

(defun by-count (n)
  "Return the device space that has N components."
  (case n (1 (gray-space)) (4 (cmyk-space)) (t (rgb-space))))

(defun lab-space (doc dict)
  "Return the Lab space whose parameters are DICT."
  (let* ((white (or (let ((a (ref-array doc dict :|WhitePoint|)))
                      (and a (map 'list (lambda (x) (float x 1d0)) a)))
                    '(0.9505d0 1d0 1.089d0)))
         (range (or (let ((a (ref-array doc dict :|Range|)))
                      (and a (map 'list (lambda (x) (float x 1d0)) a)))
                    '(-100d0 100d0 -100d0 100d0))))
    (make-colorspace
     :kind :lab :count 3 :initial '(0d0 0d0 0d0)
     :convert
     (lambda (c)
       (let* ((l (float (or (first c) 0) 1d0))
              (a (max (first range) (min (second range)
                                         (float (or (second c) 0) 1d0))))
              (b (max (third range) (min (fourth range)
                                         (float (or (third c) 0) 1d0))))
              (m (/ (+ l 16) 116d0))
              (ll (+ m (/ a 500d0)))
              (nn (- m (/ b 200d0))))
         (flet ((g (x) (if (>= x (/ 6d0 29)) (* x x x)
                           (* (/ 108d0 841) (- x (/ 4d0 29))))))
           (let* ((x (* (first white) (g ll)))
                  (y (* (second white) (g m)))
                  (z (* (third white) (g nn)))
                  (r (+ (* 3.2406d0 x) (* -1.5372d0 y) (* -0.4986d0 z)))
                  (gg (+ (* -0.9689d0 x) (* 1.8758d0 y) (* 0.0415d0 z)))
                  (bb (+ (* 0.0557d0 x) (* -0.2040d0 y) (* 1.0570d0 z))))
             (flet ((gamma (v)
                      (let ((v (max 0d0 (min 1d0 v))))
                        (if (<= v 0.0031308d0)
                            (* 12.92d0 v)
                            (- (* 1.055d0 (expt v (/ 1 2.4d0))) 0.055d0)))))
               (list (gamma r) (gamma gg) (gamma bb))))))))))

(defun parse-colorspace (doc object &optional resources)
  "Return the color space that OBJECT, a name or an array, says, looking a
name that is not a device one up in the ColorSpace entry of the dictionary
RESOURCES. A space that is not understood is DeviceGray."
  (labels ((named (name)
             (case name
               ((:|DeviceGray| :|G| :|CalGray|) (gray-space))
               ((:|DeviceRGB| :|RGB| :|CalRGB|) (rgb-space))
               ((:|DeviceCMYK| :|CMYK|) (cmyk-space))
               (:|Pattern| (make-colorspace :kind :pattern :count 0
                                            :initial '()))
               (t (let* ((table (and resources
                                     (ref doc resources :|ColorSpace|)))
                         (entry (and (pdf-dict-p table)
                                     (dict-get table name))))
                    (and entry (not (eq (resolve doc entry) name))
                         (parse entry))))))
           (parse (object)
             (let ((object (resolve doc object)))
               (cond
                 ((keywordp object) (or (named object) (gray-space)))
                 ((and (simple-vector-p object) (plusp (length object)))
                  (let ((family (resolve doc (aref object 0))))
                    (case family
                      ((:|DeviceGray| :|G| :|DeviceRGB| :|RGB|
                        :|DeviceCMYK| :|CMYK|)
                       (named family))
                      ((:|CalGray|) (gray-space))
                      ((:|CalRGB|) (rgb-space))
                      (:|Lab| (lab-space doc (resolve doc (aref object 1))))
                      (:|ICCBased|
                       (let* ((stream (resolve doc (aref object 1)))
                              (n (if (pdf-stream-p stream)
                                     (ref-number doc stream :|N| 3)
                                     3)))
                         (by-count n)))
                      ((:|Indexed| :|I|) (indexed doc object))
                      (:|Separation| (tint-space doc object 1))
                      (:|DeviceN| (tint-space doc object nil))
                      (:|Pattern|
                       (make-colorspace
                        :kind :pattern :count 0 :initial '()
                        :base (and (> (length object) 1)
                                   (parse (aref object 1)))))
                      (t (gray-space)))))
                 (t (gray-space)))))
           (indexed (doc object)
             (let* ((base (parse (aref object 1)))
                    (hival (let ((h (resolve doc (aref object 2))))
                             (if (integerp h) (max 0 (min 255 h)) 0)))
                    (table (resolve doc (aref object 3)))
                    (lookup (cond ((pdf-string-p table) table)
                                  ((pdf-stream-p table)
                                   (stream-data doc table))
                                  (t (make-array 0 :element-type
                                                   '(unsigned-byte 8)))))
                    (n (colorspace-count base)))
               (make-colorspace
                :kind :indexed :count 1 :initial '(0d0) :base base
                :hival hival :lookup lookup
                :convert
                (lambda (c)
                  (let* ((index (max 0 (min hival
                                            (round (float (or (first c) 0)
                                                          1d0)))))
                         (comps (loop :for k :below n
                                      :for p := (+ (* index n) k)
                                      :collect (if (< p (length lookup))
                                                   (/ (aref lookup p) 255d0)
                                                   0d0)))
                         (comps (if (eq (colorspace-kind base) :lab)
                                    (list (* 100 (first comps))
                                          (- (* 255 (second comps)) 128)
                                          (- (* 255 (third comps)) 128))
                                    comps)))
                    (funcall (colorspace-convert base) comps))))))
           (tint-space (doc object fixed)
             (let* ((names (resolve doc (aref object 1)))
                    (n (or fixed (if (simple-vector-p names)
                                     (length names)
                                     1)))
                    (alternate (parse (aref object 2)))
                    (function (make-pdf-function doc (aref object 3)))
                    (none (or (eq names :|None|)
                              (and (simple-vector-p names)
                                   (every (lambda (x)
                                            (eq (resolve doc x) :|None|))
                                          names)))))
               (make-colorspace
                :kind (if fixed :separation :devicen)
                :count n :initial (make-list n :initial-element 1d0)
                :base alternate
                :convert
                (lambda (c)
                  (if (and function (not none))
                      (funcall (colorspace-convert alternate)
                               (funcall function
                                        (mapcar (lambda (x) (float x 1d0))
                                                c)))
                      (list 1d0 1d0 1d0)))))))
    (parse object)))
