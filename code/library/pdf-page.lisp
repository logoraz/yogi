(defpackage :yogi/library/pdf-page
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:make-octets
                #:octets)
  (:import-from :yogi/library/pdf-object
                #:dict-get
                #:pdf-dict-p
                #:pdf-ref-number
                #:pdf-ref-p
                #:pdf-stream-p)
  (:import-from :yogi/library/pdf-file
                #:get-object
                #:ref
                #:ref-array
                #:resolve
                #:stream-data
                #:pdf-document)
  (:export #:document-pages
           #:page-count
           #:pdf-page
           #:pdf-page-p
           #:pdf-page-document
           #:pdf-page-dict
           #:pdf-page-index
           #:page-resources
           #:page-media-box
           #:page-crop-box
           #:page-rotate
           #:page-size
           #:turned-page
           #:page-content)
  (:documentation "The pages of a PDF: the tree that holds them, flattened,
and what each page has of its own or from the nodes above it: its
resources, its boxes, its rotation, and the bytes of its content, made from
the streams the page names. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-page)

;;; Code:

(defstruct (pdf-page (:constructor make-pdf-page (document dict index))
                     (:copier nil))
  "A page: its DOCUMENT, its DICT, and its INDEX from 0."
  document dict (index 0 :type fixnum))

(defvar *page-lists* (make-hash-table :test 'eq :weakness :key)
  "The pages of each document that has been asked for them.")

(defparameter *inherited* '(:|Resources| :|MediaBox| :|CropBox| :|Rotate|)
  "The keys that a page has from its parent when it has none of its own.")

(defun collect-pages (doc node inherited seen out)
  "Add the pages under NODE, a dictionary, to the list OUT, going down
the tree with the entries INHERITED, a list of keys and values. Return the
list. NODEs that were SEEN are not visited again."
  (let ((node (resolve doc node)))
    (when (and (pdf-dict-p node) (not (member node seen)))
      (push node seen)
      (let ((inherited (copy-list inherited)))
        (dolist (key *inherited*)
          (let ((value (dict-get node key)))
            (when value
              (setf inherited (list* key value
                                     (loop :for (k v) :on inherited :by #'cddr
                                           :unless (eq k key)
                                             :append (list k v)))))))
        (let ((kids (resolve doc (dict-get node :|Kids|))))
          (if (or (simple-vector-p kids)
                  (eq :|Pages| (resolve doc (dict-get node :|Type|))))
              (when (simple-vector-p kids)
                (loop :for kid :across kids
                      :do (setf out (collect-pages doc kid inherited seen
                                                   out))))
              (let ((page (copy-page-dict node inherited)))
                (push page out))))))
    out))

(defun copy-page-dict (node inherited)
  "Return a dictionary that is NODE with the entries INHERITED added where
it has none."
  (let ((dict (yogi/library/pdf-object:make-pdf-dict)))
    (yogi/library/pdf-object:do-dict (key value node)
      (yogi/library/pdf-object:dict-set dict key value))
    (loop :for (key value) :on inherited :by #'cddr
          :do (unless (dict-get dict key)
                (yogi/library/pdf-object:dict-set dict key value)))
    dict))

(defun document-pages (doc)
  "Return the pages of DOC as a vector of PDF-PAGE, in order."
  (or (gethash doc *page-lists*)
      (setf (gethash doc *page-lists*)
            (let* ((root (resolve doc (dict-get
                                       (yogi/library/pdf-file:pdf-trailer doc)
                                       :|Root|)))
                   (pages (and (pdf-dict-p root)
                               (dict-get root :|Pages|)))
                   (dicts (nreverse (collect-pages doc pages '() '() '()))))
              (coerce (loop :for dict :in dicts
                            :for i :from 0
                            :collect (make-pdf-page doc dict i))
                      'simple-vector)))))

(defun page-count (doc)
  "Return the number of pages of DOC."
  (length (document-pages doc)))

(defun page-resources (page)
  "Return the resources dictionary of PAGE, an empty one when it has
none."
  (let ((value (ref (pdf-page-document page) (pdf-page-dict page)
                    :|Resources|)))
    (if (pdf-dict-p value) value (yogi/library/pdf-object:make-pdf-dict))))

(defun normalize-box (numbers)
  "Return the list of the four numbers NUMBERS as x0 y0 x1 y1 doubles with
the least first."
  (destructuring-bind (a b c d) (mapcar (lambda (x) (coerce x 'double-float))
                                        numbers)
    (list (min a c) (min b d) (max a c) (max b d))))

(defun box-of (page key)
  "Return the box KEY of PAGE as four numbers, or NIL."
  (let ((array (ref-array (pdf-page-document page) (pdf-page-dict page)
                          key)))
    (and array (= (length array) 4) (every #'realp array)
         (normalize-box (coerce array 'list)))))

(defun page-media-box (page)
  "Return the media box of PAGE as a list of x0 y0 x1 y1, which is letter
size when the page has none."
  (or (box-of page :|MediaBox|) (list 0d0 0d0 612d0 792d0)))

(defun page-crop-box (page)
  "Return the crop box of PAGE, which is the part that is shown, cut to
the media box, and is the media box when the page has none."
  (let ((media (page-media-box page))
        (crop (box-of page :|CropBox|)))
    (if crop
        (let ((box (list (max (first media) (first crop))
                         (max (second media) (second crop))
                         (min (third media) (third crop))
                         (min (fourth media) (fourth crop)))))
          (if (and (< (first box) (third box)) (< (second box) (fourth box)))
              box
              media))
        media)))

(defun page-rotate (page)
  "Return how far PAGE is turned clockwise when it is shown: 0, 90, 180
or 270."
  (let ((value (ref (pdf-page-document page) (pdf-page-dict page)
                    :|Rotate| 0)))
    (if (realp value) (mod (* 90 (round value 90)) 360) 0)))

(defun turned-page (page quarters)
  "Return PAGE turned QUARTERS more quarter turns clockwise than it is,
which may be negative, as a page of its own that has the same content. A
turn of none gives PAGE."
  (if (zerop (mod quarters 4))
      page
      (let ((dict (yogi/library/pdf-object:make-pdf-dict))
            (old (pdf-page-dict page)))
        (maphash (lambda (key value)
                   (yogi/library/pdf-object:dict-set dict key value))
                 (yogi/library/pdf-object::pdf-dict-table old))
        (yogi/library/pdf-object:dict-set
         dict :|Rotate|
         (mod (+ (page-rotate page) (* 90 quarters)) 360))
        (make-pdf-page (pdf-page-document page) dict
                       (pdf-page-index page)))))

(defun page-size (page)
  "Return the width and the height of PAGE as it is shown, in points, after
the crop box and the turn."
  (destructuring-bind (x0 y0 x1 y1) (page-crop-box page)
    (let ((w (- x1 x0)) (h (- y1 y0)))
      (if (member (page-rotate page) '(90 270))
          (values h w)
          (values w h)))))

(defun page-content (page)
  "Return the content of PAGE, the bytes of its content streams one after
the other with a line between them."
  (let* ((doc (pdf-page-document page))
         (contents (ref doc (pdf-page-dict page) :|Contents|))
         (streams (cond ((pdf-stream-p contents) (list contents))
                        ((simple-vector-p contents)
                         (loop :for item :across contents
                               :for s := (resolve doc item)
                               :when (pdf-stream-p s) :collect s))))
         (parts (mapcar (lambda (s) (ignore-errors (stream-data doc s)))
                        streams))
         (total (reduce #'+ (mapcar (lambda (p) (1+ (length p)))
                                    (remove nil parts))))
         (out (make-octets total))
         (pos 0))
    (dolist (part parts out)
      (when part
        (replace out part :start1 pos)
        (incf pos (length part))
        (setf (aref out pos) 10)
        (incf pos)))))
