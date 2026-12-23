(defpackage :yogi/library/stroker
  (:use :cl)
  (:import-from :yogi/library/path
                #:make-path
                #:map-path
                #:path-close
                #:path-line-to
                #:path-move-to)
  (:export #:flatten-path
           #:stroke-outline)
  (:documentation "The outline of a stroke: STROKE-OUTLINE turns a path and
the parameters of a line, its width, caps, joins, miter limit and dash, into
a path that is filled with the nonzero rule to give the stroke. Curves are
cut into short lines, the dash is cut from them, and each segment, join and
cap becomes a small polygon, all of them turned the same way round so that
their union is what the nonzero rule fills. Nothing here needs yogi or a
window."))

(in-package :yogi/library/stroker)

;;; Code:

(defconstant +pi+ (coerce pi 'double-float)
  "Pi as a double float.")

(defun d (x)
  "Return X as a double float."
  (coerce x 'double-float))

;;; Flattening

(defun curve-points (x0 y0 x1 y1 x2 y2 x3 y3 tolerance)
  "Return the points after the first of the cubic curve, as a list of
conses, enough of them for the lines to be within about TOLERANCE of the
curve."
  (let* ((len (+ (hypot (- x1 x0) (- y1 y0))
                 (hypot (- x2 x1) (- y2 y1))
                 (hypot (- x3 x2) (- y3 y2))))
         (n (max 2 (min 120 (ceiling (* 0.5d0 (sqrt (/ len tolerance)))))))
         (points '()))
    (loop :for i :from 1 :to n
          :do (let* ((tt (/ (d i) n)) (u (- 1d0 tt))
                     (a (* u u u)) (b (* 3 u u tt))
                     (c (* 3 u tt tt)) (e (* tt tt tt)))
                (push (cons (+ (* a x0) (* b x1) (* c x2) (* e x3))
                            (+ (* a y0) (* b y1) (* c y2) (* e y3)))
                      points)))
    (nreverse points)))

(defun hypot (x y)
  "Return the length of the vector X, Y."
  (sqrt (+ (* x x) (* y y))))

(defun flatten-path (path tolerance)
  "Return the parts of PATH as a list of lists, each of a list of points,
conses of x and y, and T when the part is closed."
  (let ((result '()) (points '()) (closed nil) (cx 0d0) (cy 0d0))
    (flet ((finish ()
             (when points
               (push (list (nreverse points) closed) result))
             (setf points '() closed nil)))
      (map-path
       (lambda (op x1 y1 x2 y2 x3 y3)
         (ecase op
           (:move (finish)
            (setf points (list (cons x1 y1)) cx x1 cy y1))
           (:line (unless points (push (cons cx cy) points))
            (push (cons x1 y1) points) (setf cx x1 cy y1))
           (:curve (unless points (push (cons cx cy) points))
            (dolist (p (curve-points cx cy x1 y1 x2 y2 x3 y3 tolerance))
              (push p points))
            (setf cx x3 cy y3))
           (:close (when points
                     (let ((start (car (last points))))
                       (setf closed t cx (car start) cy (cdr start)))
                     (finish)))))
       path)
      (finish))
    (nreverse result)))

;;; Dashes

(defun dashed (points closed dash phase)
  "Return the pieces of the polyline POINTS, closed or not, that the pattern
DASH, a list of lengths on, off, on, ..., leaves from the start PHASE on,
as a list of lists of points."
  (let* ((pattern (let ((l (mapcar #'d dash)))
                    (if (oddp (length l)) (append l l) l)))
         (total (reduce #'+ pattern))
         (points (if closed (append points (list (first points))) points))
         (pieces '()) (current '())
         (index 0) (left 0d0) (on t))
    (let ((p (mod (d phase) total)))
      (loop :while (>= p (nth index pattern))
            :do (decf p (nth index pattern))
                (setf index (mod (1+ index) (length pattern))
                      on (not on)))
      (setf left (- (nth index pattern) p)))
    (when on (setf current (list (first points))))
    (loop :for (a b) :on points :while b
          :do (let* ((dx (- (car b) (car a))) (dy (- (cdr b) (cdr a)))
                     (len (hypot dx dy)) (at 0d0))
                (loop :while (> (- len at) left)
                      :do (incf at left)
                          (let ((p (cons (+ (car a) (* dx (/ at len)))
                                         (+ (cdr a) (* dy (/ at len))))))
                            (if on
                                (progn (push p current)
                                       (push (nreverse current) pieces)
                                       (setf current '()))
                                (setf current (list p))))
                          (setf on (not on)
                                index (mod (1+ index) (length pattern))
                                left (nth index pattern)))
                (decf left (- len at))
                (when on (push b current))))
    (when (and on (cdr current)) (push (nreverse current) pieces))
    (nreverse pieces)))

;;; Pieces

(defun emit (path points)
  "Add the polygon POINTS to PATH, turned the positive way round."
  (let ((area 0d0))
    (loop :for (a b) :on (append points (list (first points))) :while b
          :do (incf area (- (* (car a) (cdr b)) (* (car b) (cdr a)))))
    (when (minusp area) (setf points (reverse points))))
  (path-move-to path (car (first points)) (cdr (first points)))
  (dolist (p (rest points)) (path-line-to path (car p) (cdr p)))
  (path-close path))

(defun circle-steps (h tolerance)
  "Return how many steps a circle of radius H is cut into."
  (if (<= h tolerance)
      8
      (max 8 (min 90 (ceiling +pi+ (acos (- 1d0 (/ tolerance h))))))))

(defun sweep-between (from to)
  "Return the angle, from -pi to pi, to turn from the angle FROM to TO."
  (let ((delta (- to from)))
    (loop :while (> delta +pi+) :do (decf delta (* 2 +pi+)))
    (loop :while (< delta (- +pi+)) :do (incf delta (* 2 +pi+)))
    delta))

(defun arc-points (cx cy h from sweep steps)
  "Return the points of the arc of radius H round CX, CY that starts at the
angle FROM and turns by SWEEP, ends included."
  (let ((n (max 1 (ceiling (* steps (abs sweep)) (* 2 +pi+)))))
    (loop :for i :from 0 :to n
          :collect (let ((a (+ from (* sweep (/ (d i) n)))))
                     (cons (+ cx (* h (cos a))) (+ cy (* h (sin a))))))))

(defun circle (path cx cy h steps)
  "Add a circle to PATH."
  (emit path (loop :for i :below steps
                   :collect (let ((a (* 2 +pi+ (/ (d i) steps))))
                              (cons (+ cx (* h (cos a)))
                                    (+ cy (* h (sin a))))))))

(defun clean (points)
  "Return POINTS without the points that repeat the one before."
  (let ((result '()))
    (dolist (p points (nreverse result))
      (unless (and result (< (abs (- (car p) (car (first result)))) 1d-12)
                   (< (abs (- (cdr p) (cdr (first result)))) 1d-12))
        (push p result)))))

(defun add-join (path p d0 d1 h join miter-limit steps)
  "Add the join at the point P of the segments with unit directions D0 and
D1."
  (let* ((cross (- (* (car d0) (cdr d1)) (* (cdr d0) (car d1))))
         (dot (+ (* (car d0) (car d1)) (* (cdr d0) (cdr d1)))))
    (unless (and (< (abs cross) 1d-9) (plusp dot))
      (let* ((side (if (plusp cross) -1d0 1d0))
             ;; The outer side: right of a left turn.
             (n0 (cons (* side (- (cdr d0))) (* side (car d0))))
             (n1 (cons (* side (- (cdr d1))) (* side (car d1))))
             (a (cons (+ (car p) (* h (car n0))) (+ (cdr p) (* h (cdr n0)))))
             (b (cons (+ (car p) (* h (car n1))) (+ (cdr p) (* h (cdr n1))))))
        (ecase join
          (:round
           (let ((from (atan (cdr n0) (car n0))))
             (emit path (cons p (arc-points
                                 (car p) (cdr p) h from
                                 (sweep-between from
                                                (atan (cdr n1) (car n1)))
                                 steps)))))
          (:bevel (emit path (list p a b)))
          (:miter
           (let ((ratio (if (> (+ 1 dot) 1d-9)
                            (/ 1d0 (sqrt (/ (+ 1 dot) 2)))
                            1d9)))
             (if (<= ratio miter-limit)
                 (let* ((k (/ h (+ 1 dot)))
                        (tip (cons (+ (car p) (* k (+ (car n0) (car n1))))
                                   (+ (cdr p) (* k (+ (cdr n0) (cdr n1)))))))
                   (emit path (list p a tip b)))
                 (emit path (list p a b))))))))))

(defun add-cap (path p dir h cap steps)
  "Add the cap at the end P of a line that runs in the direction DIR, a
unit vector pointing out of the line."
  (let* ((nx (- (cdr dir))) (ny (car dir)))
    (ecase cap
      (:butt nil)
      (:square
       (emit path (list (cons (+ (car p) (* h nx)) (+ (cdr p) (* h ny)))
                        (cons (+ (car p) (* h nx) (* h (car dir)))
                              (+ (cdr p) (* h ny) (* h (cdr dir))))
                        (cons (+ (car p) (* h (- nx)) (* h (car dir)))
                              (+ (cdr p) (* h (- ny)) (* h (cdr dir))))
                        (cons (+ (car p) (* h (- nx)))
                              (+ (cdr p) (* h (- ny)))))))
      (:round
       (let ((from (atan ny nx)))
         (emit path (arc-points (car p) (cdr p) h from (- +pi+)
                                steps)))))))

(defun add-polyline (path points closed h cap join miter-limit steps)
  "Add the stroke of the polyline POINTS to PATH."
  (let ((points (clean points)))
    (when (and closed (cdr points)
               (< (hypot (- (car (first points)) (car (car (last points))))
                         (- (cdr (first points)) (cdr (car (last points)))))
                  1d-12))
      (setf points (butlast points)))
    (cond
      ((null (cdr points))
       (let ((p (first points)))
         (when p
           (ecase cap
             (:butt nil)
             (:round (circle path (car p) (cdr p) h steps))
             (:square (emit path (list (cons (- (car p) h) (- (cdr p) h))
                                       (cons (+ (car p) h) (- (cdr p) h))
                                       (cons (+ (car p) h) (+ (cdr p) h))
                                       (cons (- (car p) h)
                                             (+ (cdr p) h)))))))))
      (t
       (let* ((ring (if closed (append points (list (first points))) points))
              (dirs (loop :for (a b) :on ring :while b
                          :collect (let* ((dx (- (car b) (car a)))
                                          (dy (- (cdr b) (cdr a)))
                                          (len (hypot dx dy)))
                                     (cons (/ dx len) (/ dy len)))))
              (n (length dirs)))
         (loop :for (a b) :on ring :for dir :in dirs :while b
               :do (let ((nx (* h (- (cdr dir)))) (ny (* h (car dir))))
                     (emit path (list (cons (+ (car a) nx) (+ (cdr a) ny))
                                      (cons (+ (car b) nx) (+ (cdr b) ny))
                                      (cons (- (car b) nx) (- (cdr b) ny))
                                      (cons (- (car a) nx) (- (cdr a) ny))))))
         (loop :for i :from 1 :below n
               :do (add-join path (nth i ring) (nth (1- i) dirs) (nth i dirs)
                             h join miter-limit steps))
         (if closed
             (add-join path (first ring) (car (last dirs)) (first dirs)
                       h join miter-limit steps)
             (progn
               (add-cap path (first points) (cons (- (car (first dirs)))
                                                  (- (cdr (first dirs))))
                        h cap steps)
               (add-cap path (car (last points)) (car (last dirs))
                        h cap steps))))))))

;;; Entry

(defun stroke-outline (path &key (width 1) (cap :butt) (join :miter)
                              (miter-limit 10) dash (phase 0)
                              (tolerance 0.05d0))
  "Return the path that, filled with the nonzero rule, is the stroke of PATH.
WIDTH, CAP (:BUTT, :ROUND, :SQUARE), JOIN (:MITER, :ROUND, :BEVEL),
MITER-LIMIT, DASH (a list of lengths) and PHASE are those of a PDF line,
in the space of PATH. TOLERANCE is how far the lines may be from the curves
and circles they stand for, in that space."
  (let* ((result (make-path))
         (h (/ (d width) 2))
         (tolerance (d tolerance))
         (steps (circle-steps h tolerance))
         (dash (and dash (plusp (reduce #'+ dash)) dash)))
    (when (plusp h)
      (dolist (part (flatten-path path tolerance))
        (destructuring-bind (points closed) part
          (if dash
              (dolist (piece (dashed points closed dash phase))
                (add-polyline result piece nil h cap join (d miter-limit)
                              steps))
              (add-polyline result points closed h cap join
                            (d miter-limit) steps)))))
    result))
