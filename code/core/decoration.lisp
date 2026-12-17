(defpackage :yogi/core/decoration
  (:use :cl)
  (:export #:decorations
           #:make-decorations
           #:decorations-count
           #:add-decoration
           #:remove-decorations
           #:clear-decorations
           #:decorations-in
           #:decorations-at
           #:decorations-edit
           #:map-offset
           #:map-range)
  (:documentation "Ranges of a text that something says a thing of: a
search hit, a color, a fold, a message of the compiler. There may be
thousands in a text, and they must keep to the text as it is changed.

A decoration is a range, from START up to END, a KIND that says what it
is, such as :HIT, some DATA, and a gravity at each end, as a marker has:
text put at a place where an end is goes before the end when its gravity is
:RIGHT, which then moves, and after it when it is :LEFT, which stays. By
default the start is :RIGHT and the end :LEFT, so that text put at either
end is outside the range. A range whose text is all deleted is gone.

DECORATIONS keeps them as a sorted run of chunks of up to a hundred or
so, each with a base, the place of its first, and its decorations placed
from that. A change of the text, DECORATIONS-EDIT, moves the bases of the
chunks after it and no decoration in them, so it costs about the number of
chunks, and not of decorations. The chunks know how far their ranges reach,
so that DECORATIONS-IN finds those in a window without going through the
rest. Nothing here needs a window or a buffer.

MAP-OFFSET and MAP-RANGE move a place or a range through changes, for
work that was done on the text as it was at some time and comes back when
it is not that any more."))

(in-package :yogi/core/decoration)

;;; Code:

(defconstant +chunk-max+ 128
  "The most decorations a chunk holds before it is split.")

(defconstant +chunk-fill+ 64
  "How many decorations a chunk holds when many are put in at once, and the
most that two chunks have when they are joined.")

(defstruct (item (:constructor make-item (rel len kind data start-gravity
                                          end-gravity)))
  "One decoration, with its start relative to the base of its chunk."
  (rel 0 :type fixnum)
  (len 0 :type fixnum)
  (kind nil)
  (data nil)
  (start-gravity :right :type (member :left :right))
  (end-gravity :left :type (member :left :right)))

(defstruct (chunk (:constructor make-chunk (base items count reach)))
  "A run of decorations: the place BASE, which is not after any of them,
the ITEMS in order of start, how many, and how far the last end of them
is from the base."
  (base 0 :type fixnum)
  (items #() :type simple-vector)
  (count 0 :type fixnum)
  (reach 0 :type fixnum))

(defstruct (decorations (:constructor %make-decorations))
  "The decorations of a text: the chunks that hold them, in order, and how
many there are. DECORATIONS-COUNT says how many."
  (chunks #() :type simple-vector)
  (count 0 :type fixnum))

(defun make-decorations ()
  "Return a set of decorations with none in it."
  (%make-decorations))


;;; Chunks

(defun item-end (item)
  "Return the end of ITEM, from the base of its chunk."
  (+ (item-rel item) (item-len item)))

(defun recompute-reach (chunk)
  "Work out again how far the decorations of CHUNK reach."
  (let ((reach 0)
        (items (chunk-items chunk)))
    (dotimes (i (chunk-count chunk))
      (setf reach (max reach (item-end (svref items i)))))
    (setf (chunk-reach chunk) reach)
    chunk))

(defun chunk-from-items (items)
  "Return a chunk of the decorations in the list ITEMS, which are given
with their starts as places, as (START . ITEM) pairs, in order."
  (let* ((count (length items))
         (base (car (first items)))
         (vector (make-array (max 4 count))))
    (loop :for (start . item) :in items
          :for i :from 0
          :do (setf (item-rel item) (- start base)
                    (svref vector i) item))
    (recompute-reach (make-chunk base vector count 0))))

(defun chunk-start (chunk index)
  "Return the start of the decoration INDEX of CHUNK, as a place."
  (+ (chunk-base chunk) (item-rel (svref (chunk-items chunk) index))))

(defun chunk-rebase (chunk base)
  "Make BASE, which is not after the first decoration, the base of CHUNK."
  (let ((shift (- (chunk-base chunk) base)))
    (dotimes (i (chunk-count chunk))
      (incf (item-rel (svref (chunk-items chunk) i)) shift))
    (incf (chunk-reach chunk) shift)
    (setf (chunk-base chunk) base)))

(defun chunk-insert (chunk start item)
  "Put ITEM, which starts at the place START, in CHUNK after those that
start at or before it."
  (when (< start (chunk-base chunk))
    (chunk-rebase chunk start))
  (setf (item-rel item) (- start (chunk-base chunk)))
  (let ((items (chunk-items chunk))
        (count (chunk-count chunk))
        (low 0) (high (chunk-count chunk)))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (<= (item-rel (svref items middle)) (item-rel item))
                    (setf low (1+ middle))
                    (setf high middle))))
    (when (= count (length items))
      (let ((new (make-array (* 2 (max 4 count)))))
        (replace new items)
        (setf items new
              (chunk-items chunk) new)))
    (replace items items :start1 (1+ low) :start2 low :end2 count)
    (setf (svref items low) item
          (chunk-count chunk) (1+ count)
          (chunk-reach chunk) (max (chunk-reach chunk) (item-end item)))
    chunk))

(defun chunk-split (chunk at)
  "Take the decorations of CHUNK from the index AT on out of it into a new
chunk, and return that."
  (let* ((items (chunk-items chunk))
         (count (chunk-count chunk))
         (base (chunk-start chunk at))
         (new (make-array (max 4 (- count at)))))
    (loop :for i :from at :below count
          :for item := (svref items i)
          :do (decf (item-rel item) (- base (chunk-base chunk)))
              (setf (svref new (- i at)) item
                    (svref items i) nil))
    (setf (chunk-count chunk) at)
    (recompute-reach chunk)
    (recompute-reach (make-chunk base new (- count at) 0))))

(defun chunks-with (chunks index new)
  "Return a vector of CHUNKS with the list NEW in place of the chunk at
INDEX, which is not there any more when NEW is empty."
  (concatenate 'simple-vector (subseq chunks 0 index) new
               (subseq chunks (1+ index))))

(defun chunk-index (decorations place)
  "Return the index of the last chunk whose base is not after PLACE, or
NIL when there is none."
  (let* ((chunks (decorations-chunks decorations))
         (low 0) (high (length chunks)))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (<= (chunk-base (svref chunks middle)) place)
                    (setf low (1+ middle))
                    (setf high middle))))
    (and (plusp low) (1- low))))

(defun chunk-index-before (decorations place)
  "Return the index of the last chunk whose base is before PLACE, or NIL
when there is none."
  (let* ((chunks (decorations-chunks decorations))
         (low 0) (high (length chunks)))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (< (chunk-base (svref chunks middle)) place)
                    (setf low (1+ middle))
                    (setf high middle))))
    (and (plusp low) (1- low))))


;;; Putting in and taking out

(defun add-decoration (decorations start end kind
                       &key data (start-gravity :right) (end-gravity :left))
  "Put in DECORATIONS a range from START up to END, of KIND, with DATA,
and the gravity of each end. Return DECORATIONS."
  (unless (and (integerp start) (integerp end) (<= 0 start end))
    (error "The range ~S to ~S is not a range of a text." start end))
  (let ((item (make-item 0 (- end start) kind data start-gravity
                         end-gravity))
        (chunks (decorations-chunks decorations))
        (index (chunk-index decorations start)))
    (cond
      ((zerop (length chunks))
       (setf (decorations-chunks decorations)
             (vector (chunk-from-items (list (cons start item))))))
      (t
       (let* ((index (or index 0))
              (chunk (svref chunks index)))
         (chunk-insert chunk start item)
         (when (> (chunk-count chunk) +chunk-max+)
           (let ((right (chunk-split chunk (floor (chunk-count chunk) 2))))
             (setf (decorations-chunks decorations)
                   (concatenate 'simple-vector (subseq chunks 0 (1+ index))
                                (vector right)
                                (subseq chunks (1+ index)))))))))
    (incf (decorations-count decorations))
    decorations))

(defun matching-p (item kind)
  "True when ITEM is of KIND, which is NIL for any kind."
  (or (null kind) (eql kind (item-kind item))))

(defun remove-decorations (decorations &key (start 0) end kind within)
  "Take away the decorations that touch the range from START up to END,
which is the end of the text when it is not given, or, with WITHIN, those
that are in it; only those of KIND when that is given. Return how many."
  (let ((removed 0)
        (emptied nil))
    (loop :for chunk :across (decorations-chunks decorations)
          :do (when (and (or (null end) (< (chunk-base chunk) end))
                         (>= (+ (chunk-base chunk) (chunk-reach chunk))
                             start))
                (let ((items (chunk-items chunk))
                      (keep 0))
                  (dotimes (i (chunk-count chunk))
                    (let* ((item (svref items i))
                           (from (+ (chunk-base chunk) (item-rel item)))
                           (to (+ from (item-len item))))
                      (if (and (matching-p item kind)
                               (if within
                                   (and (>= from start)
                                        (or (null end) (<= to end)))
                                   (overlaps-p from to start end)))
                          (incf removed)
                          (progn (setf (svref items keep) item)
                                 (incf keep)))))
                  (loop :for i :from keep :below (chunk-count chunk)
                        :do (setf (svref items i) nil))
                  (unless (= keep (chunk-count chunk))
                    (setf (chunk-count chunk) keep)
                    (recompute-reach chunk)
                    (when (zerop keep)
                      (setf emptied t))))))
    (when emptied
      (setf (decorations-chunks decorations)
            (remove-if (lambda (chunk) (zerop (chunk-count chunk)))
                       (decorations-chunks decorations))))
    (decf (decorations-count decorations) removed)
    removed))

(defun clear-decorations (decorations &key kind)
  "Take away every decoration, or those of KIND. Return how many."
  (remove-decorations decorations :kind kind))

(defun overlaps-p (from to start end)
  "True when the range FROM up to TO touches the one from START up to END,
which has no end when END is NIL: when they have a place in common, or the
first is empty and in the second."
  (if (= from to)
      (and (<= start from) (or (null end) (< from end)))
      (and (> to start) (or (null end) (< from end)))))


;;; Asking

(defun decorations-in (decorations start end &key kind)
  "Return the decorations that touch the range from START up to END, as
lists of the start, the end, the kind and the data, in order of start; only
those of KIND when that is given."
  (let ((found '()))
    (loop :for chunk :across (decorations-chunks decorations)
          :while (< (chunk-base chunk) end)
          :do (when (>= (+ (chunk-base chunk) (chunk-reach chunk)) start)
                (dotimes (i (chunk-count chunk))
                  (let* ((item (svref (chunk-items chunk) i))
                         (from (+ (chunk-base chunk) (item-rel item)))
                         (to (+ from (item-len item))))
                    (when (and (matching-p item kind)
                               (overlaps-p from to start end))
                      (push (list from to (item-kind item) (item-data item))
                            found))))))
    (stable-sort (nreverse found) #'< :key #'first)))

(defun decorations-at (decorations place &key kind)
  "Return the decorations that have the character at PLACE in them, as
DECORATIONS-IN gives them."
  (remove-if-not (lambda (found)
                   (and (<= (first found) place) (< place (second found))))
                 (decorations-in decorations place (1+ place) :kind kind)))


;;; Changes of the text

(defun map-offset (place gravity start deleted inserted)
  "Return where PLACE is after a change that put INSERTED characters in
place of the DELETED that began at START. A place in what was deleted comes
to START, and one at START goes after what was put in if its GRAVITY is
:RIGHT."
  (let ((at place))
    (when (> at start)
      (setf at (if (> at (+ start deleted)) (- at deleted) start)))
    (when (and (plusp inserted)
               (or (> at start)
                   (and (= at start) (eq gravity :right))))
      (incf at inserted))
    at))

(defun map-range (start end edits &key (start-gravity :right)
                                    (end-gravity :left))
  "Return the start and the end that the range from START up to END has
after EDITS, a list of (START DELETED INSERTED) in the order they were
made, or NIL when it had text in it and has none left."
  (let ((empty (= start end)))
    (dolist (edit edits)
      (destructuring-bind (at deleted inserted) edit
        (setf start (map-offset start start-gravity at deleted inserted)
              end (if empty
                      start
                      (map-offset end end-gravity at deleted inserted)))
        (when (and (not empty) (>= start end))
          (return-from map-range nil))))
    (values start end)))

(defun first-index-from (decorations chunk-index place)
  "Return the index in the chunk CHUNK-INDEX of the first decoration that
starts at PLACE or after, or the count when there is none."
  (let* ((chunk (svref (decorations-chunks decorations) chunk-index))
         (low 0) (high (chunk-count chunk)))
    (loop :while (< low high)
          :do (let ((middle (floor (+ low high) 2)))
                (if (< (chunk-start chunk middle) place)
                    (setf low (1+ middle))
                    (setf high middle))))
    low))

(defun boundary (decorations place)
  "Make sure a chunk starts with the first decoration that starts at PLACE
or after, splitting a chunk if it must be, and return its index, which is
the number of chunks when there is none."
  (let ((index (chunk-index-before decorations place)))
    (if (null index)
        0
        (let* ((at (first-index-from decorations index place))
               (chunks (decorations-chunks decorations))
               (chunk (svref chunks index)))
          (cond ((= at (chunk-count chunk)) (1+ index))
                ((zerop at) index)
                (t
                 (let ((right (chunk-split chunk at)))
                   (setf (decorations-chunks decorations)
                         (concatenate 'simple-vector
                                      (subseq chunks 0 (1+ index))
                                      (vector right)
                                      (subseq chunks (1+ index)))))
                 (1+ index)))))))

(defun merge-chunks (decorations index)
  "Join the chunk INDEX and the one after it when together they hold few."
  (let ((chunks (decorations-chunks decorations)))
    (when (and (>= index 0) (< (1+ index) (length chunks)))
      (let ((left (svref chunks index))
            (right (svref chunks (1+ index))))
        (when (<= (+ (chunk-count left) (chunk-count right)) +chunk-fill+)
          (let ((shift (- (chunk-base right) (chunk-base left)))
                (items (make-array (max 4 (+ (chunk-count left)
                                             (chunk-count right))))))
            (replace items (chunk-items left) :end2 (chunk-count left))
            (dotimes (i (chunk-count right))
              (let ((item (svref (chunk-items right) i)))
                (incf (item-rel item) shift)
                (setf (svref items (+ (chunk-count left) i)) item)))
            (setf (chunk-items left) items
                  (chunk-count left) (+ (chunk-count left)
                                        (chunk-count right)))
            (recompute-reach left)
            (setf (decorations-chunks decorations)
                  (concatenate 'simple-vector (subseq chunks 0 (1+ index))
                               (subseq chunks (+ index 2))))))))))

(defun compact (decorations)
  "Put the decorations in chunks that are as full as they are made at
once, when there are many more chunks than that."
  (let ((all '()))
    (loop :for chunk :across (decorations-chunks decorations)
          :do (dotimes (i (chunk-count chunk))
                (push (cons (chunk-start chunk i)
                            (svref (chunk-items chunk) i))
                      all)))
    (setf all (nreverse all))
    (setf (decorations-chunks decorations)
          (coerce (loop :while all
                        :collect (chunk-from-items
                                  (loop :repeat +chunk-fill+
                                        :while all
                                        :collect (pop all))))
                  'simple-vector))))

(defun decorations-edit (decorations start deleted inserted)
  "Move the decorations for a change of the text that put INSERTED
characters in place of the DELETED that began at START. A decoration whose
text was all deleted is gone. Return DECORATIONS."
  (when (and (plusp (length (decorations-chunks decorations)))
             (or (plusp deleted) (plusp inserted)))
    (let* ((change (- inserted deleted))
           (first (boundary decorations start))
           (last (boundary decorations (+ start deleted 1)))
           (chunks (decorations-chunks decorations))
           (middle '()))
      ;; The decorations that start before the change, and end in it or
      ;; after it, have their ends moved.
      (dotimes (i first)
        (let ((chunk (svref chunks i)))
          (when (>= (+ (chunk-base chunk) (chunk-reach chunk)) start)
            (dotimes (j (chunk-count chunk))
              (let* ((item (svref (chunk-items chunk) j))
                     (from (+ (chunk-base chunk) (item-rel item)))
                     (to (+ from (item-len item))))
                (when (>= to start)
                  (setf (item-len item)
                        (- (map-offset to (item-end-gravity item) start
                                       deleted inserted)
                           from)))))
            (recompute-reach chunk))))
      ;; Those that start in it are put in order again after it.
      (loop :for i :from first :below last
            :do (let ((chunk (svref chunks i)))
                  (dotimes (j (chunk-count chunk))
                    (let* ((item (svref (chunk-items chunk) j))
                           (from (+ (chunk-base chunk) (item-rel item)))
                           (to (+ from (item-len item)))
                           (new-from (map-offset from (item-start-gravity
                                                       item)
                                                 start deleted inserted))
                           (new-to (if (= from to)
                                       new-from
                                       (map-offset to (item-end-gravity item)
                                                   start deleted inserted))))
                      (if (and (/= from to) (>= new-from new-to))
                          (decf (decorations-count decorations))
                          (progn
                            (setf (item-len item) (- new-to new-from))
                            (push (cons new-from item) middle)))))))
      (setf middle (stable-sort (nreverse middle) #'< :key #'car))
      ;; Those that start after it move with the text.
      (loop :for i :from last :below (length chunks)
            :do (incf (chunk-base (svref chunks i)) change))
      (let* ((new (coerce (loop :while middle
                                :collect (chunk-from-items
                                          (loop :repeat +chunk-fill+
                                                :while middle
                                                :collect (pop middle))))
                          'simple-vector))
             (joint (+ first (length new) -1)))
        (setf (decorations-chunks decorations)
              (concatenate 'simple-vector (subseq chunks 0 first) new
                           (subseq chunks last)))
        (merge-chunks decorations joint)
        (unless (= joint (1- first))
          (merge-chunks decorations (1- first))))
      (when (> (length (decorations-chunks decorations))
               (+ 16 (ceiling (decorations-count decorations) 32)))
        (compact decorations))))
  decorations)
