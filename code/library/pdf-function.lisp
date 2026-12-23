(defpackage :yogi/library/pdf-function
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets)
  (:import-from :yogi/library/pdf-object
                #:octets-string
                #:parse-number
                #:pdf-dict-p
                #:pdf-stream-p)
  (:import-from :yogi/library/pdf-file
                #:ref
                #:ref-array
                #:ref-number
                #:resolve
                #:stream-data)
  (:export #:make-pdf-function
           #:call-pdf-function)
  (:documentation "The functions of PDF: sampled, exponential, stitching and
PostScript calculator. A function is made from its object and is a Lisp
function of a list of numbers that returns a list of numbers, held to the
domain and the range the object says. They give the tint transforms of
colors and the colors of shadings. Nothing here needs yogi or a window."))

(in-package :yogi/library/pdf-function)

;;; Code:

(defun numbers (doc dict key)
  "Return the array KEY of DICT as a list of doubles, or NIL."
  (let ((array (ref-array doc dict key)))
    (and array (map 'list (lambda (x) (if (realp x) (float x 1d0) 0d0))
                    array))))

(defun clip-to (values ranges)
  "Hold each of VALUES to the pair of numbers that RANGES has for it."
  (loop :for v :in values
        :for rest := ranges :then (cddr rest)
        :for lo := (first rest)
        :for hi := (second rest)
        :collect (if (and lo hi) (max lo (min hi v)) v)))

(defun interpolate (x xmin xmax ymin ymax)
  "Return the number that X, from XMIN to XMAX, is on the line from YMIN
to YMAX."
  (if (= xmin xmax)
      ymin
      (+ ymin (* (- x xmin) (/ (- ymax ymin) (- xmax xmin))))))

;;; Type 2

(defun exponential-function (doc dict domain range)
  "Return the function of type 2 of DICT."
  (let* ((c0 (or (numbers doc dict :|C0|) '(0d0)))
         (c1 (or (numbers doc dict :|C1|) '(1d0)))
         (n (float (ref-number doc dict :|N| 1) 1d0)))
    (lambda (inputs)
      (let* ((x (first (clip-to inputs domain)))
             (xn (if (= n 1d0) x (if (and (zerop x) (<= n 0)) 0d0
                                     (expt (max x 0d0) n)))))
        (clip-to (loop :for a :in c0 :for b :in c1
                       :collect (+ a (* xn (- b a))))
                 range)))))

;;; Type 3

(defun stitching-function (doc dict domain range)
  "Return the function of type 3 of DICT."
  (let* ((functions (map 'list (lambda (f) (make-pdf-function doc f))
                         (ref-array doc dict :|Functions|)))
         (bounds (numbers doc dict :|Bounds|))
         (encode (numbers doc dict :|Encode|))
         (d0 (first domain)) (d1 (second domain)))
    (lambda (inputs)
      (let* ((x (first (clip-to inputs domain)))
             (k (length functions))
             (i (or (position-if (lambda (b) (< x b)) bounds) (1- k)))
             (lo (if (zerop i) d0 (nth (1- i) bounds)))
             (hi (if (= i (1- k)) d1 (nth i bounds)))
             (e0 (nth (* 2 i) encode)) (e1 (nth (1+ (* 2 i)) encode)))
        (clip-to (funcall (nth i functions)
                          (list (interpolate x lo hi e0 e1)))
                 range)))))

;;; Type 0

(defun sampled-function (doc stream domain range)
  "Return the function of type 0 of STREAM."
  (let* ((dict (yogi/library/pdf-object:pdf-stream-dict stream))
         (size (map 'list #'identity (ref-array doc dict :|Size|)))
         (bits (ref-number doc dict :|BitsPerSample| 8))
         (m (length size))
         (n (floor (length range) 2))
         (encode (or (numbers doc dict :|Encode|)
                     (loop :for s :in size :append (list 0d0 (1- s) ))))
         (decode (or (numbers doc dict :|Decode|) range))
         (data (stream-data doc stream))
         (maxval (float (1- (ash 1 bits)) 1d0)))
    (labels ((sample (index component)
               (let ((bit (* bits (+ (* index n) component))))
                 (case bits
                   (8 (if (< (ash bit -3) (length data))
                          (aref data (ash bit -3)) 0))
                   (16 (let ((p (ash bit -3)))
                         (if (< (1+ p) (length data))
                             (+ (* 256 (aref data p)) (aref data (1+ p)))
                             0)))
                   (t (let ((v 0))
                        (dotimes (k bits v)
                          (let* ((b (+ bit k)) (p (ash b -3)))
                            (setf v (+ (* 2 v)
                                       (if (< p (length data))
                                           (ldb (byte 1 (- 7 (logand b 7)))
                                                (aref data p))
                                           0))))))))))
             (grid (indices component)
               (let ((index 0) (stride 1))
                 (loop :for i :in indices :for s :in size
                       :do (incf index (* i stride))
                           (setf stride (* stride s)))
                 (float (sample index component) 1d0))))
      (lambda (inputs)
        (let* ((x (clip-to inputs domain))
               (coords
                 (loop :for xi :in x :for (d0 d1) :on domain :by #'cddr
                       :for (e0 e1) :on encode :by #'cddr
                       :for s :in size
                       :collect (max 0d0 (min (float (1- s) 1d0)
                                              (interpolate xi d0 d1
                                                           e0 e1))))))
          (clip-to
           (loop :for c :below n
                 :for (r0 r1) :on decode :by #'cddr
                 :collect
                 (let ((acc 0d0))
                   ;; multilinear: all corners of the cell
                   (dotimes (corner (ash 1 m))
                     (let ((weight 1d0) (indices '()))
                       (loop :for k :below m
                             :for co :in coords
                             :for s :in size
                             :do (let* ((lo (floor co)) (f (- co lo)))
                                   (if (logbitp k corner)
                                       (progn (setf weight (* weight f))
                                              (push (min (1+ lo) (1- s))
                                                    indices))
                                       (progn (setf weight
                                                    (* weight (- 1 f)))
                                              (push lo indices)))))
                       (when (plusp weight)
                         (incf acc (* weight
                                      (grid (nreverse indices) c))))))
                   (interpolate acc 0d0 maxval r0 r1)))
           range))))))

;;; Type 4

(defun tokenize-calculator (text)
  "Return the program in TEXT, a string of braces, numbers and operators,
as nested lists."
  (let ((tokens '()) (i 0) (n (length text)))
    (loop :while (< i n)
          :do (let ((c (char text i)))
                (cond ((member c '(#\{ #\}))
                       (push c tokens) (incf i))
                      ((member c '(#\Space #\Newline #\Return #\Tab))
                       (incf i))
                      (t (let ((j i))
                           (loop :while (and (< j n)
                                             (not (member (char text j)
                                                          '(#\{ #\} #\Space
                                                            #\Newline #\Return
                                                            #\Tab))))
                                 :do (incf j))
                           (push (subseq text i j) tokens)
                           (setf i j))))))
    (setf tokens (nreverse tokens))
    (labels ((block-from (list)
               ;; returns (values program rest)
               (let ((program '()))
                 (loop
                   (when (null list) (return (values (nreverse program) nil)))
                   (let ((token (pop list)))
                     (cond ((eql token #\{)
                            (multiple-value-bind (inner rest) (block-from list)
                              (push inner program) (setf list rest)))
                           ((eql token #\})
                            (return (values (nreverse program) list)))
                           (t (push (or (parse-number token)
                                        (intern (string-upcase token)
                                                :keyword))
                                    program))))))))
      (let ((program (block-from (rest tokens))))
        program))))

(defun run-calculator (program inputs)
  "Run PROGRAM, a list from TOKENIZE-CALCULATOR, with INPUTS on the stack
and return the stack, the top last."
  (let ((stack (reverse (mapcar (lambda (x) (float x 1d0)) inputs))))
    (labels ((pop-value () (if stack (pop stack) 0d0))
             (push-value (v) (push v stack))
             (to-bool (b) (if b :true :false))
             (bool-value (v) (cond ((eq v :true) t)
                                   ((eq v :false) nil)
                                   (t (/= v 0))))
             (binary (f) (let* ((b (pop-value)) (a (pop-value)))
                           (push-value (funcall f a b))))
             (unary (f) (push-value (funcall f (pop-value))))
             (whole (a) (float (truncate a) 1d0))
             (operate (op)
               (case op
                 (:add (binary #'+))
                 (:sub (binary #'-))
                 (:mul (binary #'*))
                 (:div (binary (lambda (a b) (if (zerop b) 0d0 (/ a b)))))
                 (:idiv (binary (lambda (a b)
                                  (if (zerop (truncate b))
                                      0d0
                                      (float (truncate (truncate a)
                                                       (truncate b))
                                             1d0)))))
                 (:mod (binary (lambda (a b)
                                 (if (zerop (truncate b))
                                     0d0
                                     (float (rem (truncate a) (truncate b))
                                            1d0)))))
                 (:neg (unary #'-))
                 (:abs (unary #'abs))
                 (:ceiling (unary (lambda (a) (float (ceiling a) 1d0))))
                 (:floor (unary (lambda (a) (float (floor a) 1d0))))
                 (:round (unary (lambda (a) (float (floor (+ a 0.5d0)) 1d0))))
                 (:truncate (unary #'whole))
                 (:cvi (unary #'whole))
                 (:sqrt (unary (lambda (a) (sqrt (max a 0d0)))))
                 (:sin (unary (lambda (a) (sin (* a (/ pi 180))))))
                 (:cos (unary (lambda (a) (cos (* a (/ pi 180))))))
                 (:atan (binary (lambda (a b)
                                  (let ((d (* (atan a b) (/ 180 pi))))
                                    (if (minusp d) (+ d 360) d)))))
                 (:exp (binary (lambda (a b) (expt a b))))
                 (:ln (unary (lambda (a) (if (plusp a) (log a) 0d0))))
                 (:log (unary (lambda (a) (if (plusp a) (log a 10) 0d0))))
                 (:eq (binary (lambda (a b) (to-bool (equal a b)))))
                 (:ne (binary (lambda (a b) (to-bool (not (equal a b))))))
                 (:gt (binary (lambda (a b) (to-bool (> a b)))))
                 (:ge (binary (lambda (a b) (to-bool (>= a b)))))
                 (:lt (binary (lambda (a b) (to-bool (< a b)))))
                 (:le (binary (lambda (a b) (to-bool (<= a b)))))
                 (:and (binary (lambda (a b)
                                 (if (or (symbolp a) (symbolp b))
                                     (to-bool (and (bool-value a)
                                                   (bool-value b)))
                                     (float (logand (truncate a)
                                                    (truncate b))
                                            1d0)))))
                 (:or (binary (lambda (a b)
                                (if (or (symbolp a) (symbolp b))
                                    (to-bool (or (bool-value a)
                                                 (bool-value b)))
                                    (float (logior (truncate a)
                                                   (truncate b))
                                           1d0)))))
                 (:xor (binary (lambda (a b)
                                 (float (logxor (truncate a) (truncate b))
                                        1d0))))
                 (:not (unary (lambda (a)
                                (if (symbolp a)
                                    (to-bool (not (bool-value a)))
                                    (float (lognot (truncate a)) 1d0)))))
                 (:bitshift (binary (lambda (a b)
                                      (float (ash (truncate a) (truncate b))
                                             1d0))))
                 (:true (push-value :true))
                 (:false (push-value :false))
                 (:pop (pop-value))
                 (:exch (let* ((b (pop-value)) (a (pop-value)))
                          (push-value b)
                          (push-value a)))
                 (:dup (let ((a (pop-value)))
                         (push-value a)
                         (push-value a)))
                 (:copy (let ((n (truncate (pop-value))))
                          (when (and (plusp n) (<= n (length stack)))
                            (setf stack (append (subseq stack 0 n) stack)))))
                 (:index (let ((n (truncate (pop-value))))
                           (push-value (if (< -1 n (length stack))
                                           (nth n stack)
                                           0d0))))
                 (:roll (let* ((j (truncate (pop-value)))
                               (n (truncate (pop-value))))
                          (when (and (plusp n) (<= n (length stack)))
                            (let* ((top (reverse (subseq stack 0 n)))
                                   (k (mod j n))
                                   (rolled (append (last top k)
                                                   (butlast top k))))
                              (setf stack (append (reverse rolled)
                                                  (nthcdr n stack)))))))
                 (t nil)))
             (run (code)
               (loop :while code
                     :do (let ((item (pop code)))
                           (cond
                             ((realp item) (push-value (float item 1d0)))
                             ((consp item)
                              (cond
                                ((eq (first code) :if)
                                 (pop code)
                                 (when (bool-value (pop-value)) (run item)))
                                ((and (consp (first code))
                                      (eq (second code) :ifelse))
                                 (let ((else (pop code)))
                                   (pop code)
                                   (if (bool-value (pop-value))
                                       (run item)
                                       (run else))))))
                             ((null item) nil)
                             (t (operate item)))))))
      (run program))
    (mapcar (lambda (v) (cond ((eq v :true) 1d0) ((eq v :false) 0d0) (t v)))
            (reverse stack))))

(defun calculator-function (doc stream domain range)
  "Return the function of type 4 of STREAM."
  (let ((program (tokenize-calculator
                  (octets-string (stream-data doc stream)))))
    (lambda (inputs)
      (let* ((result (run-calculator program (clip-to inputs domain)))
             (n (floor (length range) 2))
             (tail (last result n)))
        (clip-to (if (< (length result) n)
                     (append (make-list (- n (length result))
                                        :initial-element 0d0)
                             result)
                     tail)
                 range)))))

;;; Entry

(defun make-pdf-function (doc object)
  "Return the Lisp function for OBJECT, a function of PDF, or an array of
functions that each return one number. It takes a list of numbers and
returns a list of numbers. Return NIL when OBJECT is not a function."
  (let ((object (resolve doc object)))
    (cond
      ((simple-vector-p object)
       (let ((functions (map 'list (lambda (f) (make-pdf-function doc f))
                             object)))
         (and (every #'identity functions)
              (lambda (inputs)
                (mapcan (lambda (f) (copy-list (funcall f inputs)))
                        functions)))))
      ((and (or (pdf-dict-p object) (pdf-stream-p object)))
       (let* ((type (ref-number doc object :|FunctionType| -1))
              (domain (numbers doc object :|Domain|))
              (range (numbers doc object :|Range|)))
         (case type
           (0 (and (pdf-stream-p object) range
                   (sampled-function doc object domain range)))
           (2 (exponential-function doc object domain range))
           (3 (stitching-function doc object domain range))
           (4 (and (pdf-stream-p object) range
                   (calculator-function doc object domain range)))
           (t nil))))
      ((eq object :|Identity|) #'identity)
      (t nil))))

(defun call-pdf-function (function &rest inputs)
  "Call FUNCTION, from MAKE-PDF-FUNCTION, on the numbers INPUTS and return
the list of what it gives."
  (funcall function inputs))
