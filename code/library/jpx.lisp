(defpackage :yogi/library/jpx
  (:use :cl)
  (:import-from :yogi/library/inflate
                #:octets
                #:make-octets)
  (:import-from :yogi/library/mq
                #:make-mq
                #:mq-decode
                #:make-contexts
                #:set-context)
  (:export #:decode-jpx
           #:jpx-error)
  (:documentation "A JPEG 2000 decoder, the JPX filter of PDF. It reads a
JP2 file, or a bare codestream, of any number of tiles, components and
layers: every progression order, precincts, the reversible 5/3 and the
irreversible 9/7 wavelets, the component transforms, and all the styles of
code block, bypass, reset, termination on each pass, vertically causal
contexts and segmentation symbols. The palette, the channel definitions
and the color specification of the file are applied. The result is one
byte for each sample, scaled from the depth of the component. Nothing here
needs yogi or a window."))

(in-package :yogi/library/jpx)

;;; Code:

(define-condition jpx-error (error)
  ((message :initarg :message :reader jpx-error-message))
  (:report (lambda (condition stream)
             (format stream "JPX: ~A" (jpx-error-message condition))))
  (:documentation "Data that is not JPEG 2000 that can be read here."))

(defun fail (control &rest arguments)
  "Signal a JPX-ERROR with the message made by CONTROL and ARGUMENTS."
  (error 'jpx-error :message (apply #'format nil control arguments)))

(defun u8 (data pos)
  "Return the byte of DATA at POS, or fail when it is not there."
  (if (< -1 pos (length data))
      (aref data pos)
      (fail "data ends early")))

(defun u16 (data pos)
  "Return the big endian 16 bit number of DATA at POS."
  (logior (ash (u8 data pos) 8) (u8 data (+ pos 1))))

(defun u32 (data pos)
  "Return the big endian 32 bit number of DATA at POS."
  (logior (ash (u16 data pos) 16) (u16 data (+ pos 2))))

(defun ceil-div (a b)
  "Return A divided by B, rounded up."
  (- (floor (- a) b)))

(defun ceil-shift (a n)
  "Return A divided by 2 to the N, rounded up."
  (ash (+ a (1- (ash 1 n))) (- n)))

;;; Parameters

(defstruct (cinfo (:constructor make-cinfo (depth signed xr yr)))
  "A component of the image: its DEPTH in bits, whether it is SIGNED, and
the subsampling XR and YR."
  depth signed xr yr)

(defstruct (cparams (:constructor make-cparams))
  "What the COD and QCD markers say of one component: the decomposition
LEVELS, the code block exponents XCB and YCB, the block STYLE, whether the
wavelet is REVERSIBLE, the PRECINCTS as conses of exponents for each
resolution, and the quantization: its style QSTYLE, the guard bits GUARD,
the STEPS as conses of exponent and mantissa, and the ROI shift."
  (levels 0) (xcb 6) (ycb 6) (style 0) (reversible t) precincts
  (qstyle 0) (guard 2) steps (roishift 0))

(defstruct (tparams (:constructor make-tparams))
  "What the COD marker says of the whole tile: the progression order
PROG, the LAYERS, the component transform MCT, SOP and EPH markers, and the
progression order changes POCS."
  (prog 0) (layers 1) (mct 0) (sop nil) (eph nil) (pocs nil))

(defstruct (codestream (:constructor make-codestream))
  "A codestream: the image area, the tile grid, the components INFOS, the
default parameters, and the data of each tile BODIES, by tile number."
  xsiz ysiz xosiz yosiz xtsiz ytsiz xtosiz ytosiz infos tparams cparams
  (bodies (make-hash-table)) (tile-tparams (make-hash-table))
  (tile-cparams (make-hash-table)))

(defun read-cod-body (data pos coc)
  "Read the code block parameters at POS: the part of COD or COC from the
decomposition levels on. SCOD gives whether precincts are listed. Return a
CPARAMS without quantization."
  (let* ((scod coc)
         (levels (u8 data pos))
         (xcb (+ 2 (logand 15 (u8 data (+ pos 1)))))
         (ycb (+ 2 (logand 15 (u8 data (+ pos 2)))))
         (style (u8 data (+ pos 3)))
         (transform (u8 data (+ pos 4)))
         (precincts (loop :for r :to levels
                          :collect (if (logtest scod 1)
                                       (let ((b (u8 data (+ pos 5 r))))
                                         (cons (logand b 15) (ash b -4)))
                                       (cons 15 15)))))
    (when (> levels 32) (fail "too many levels"))
    (make-cparams :levels levels :xcb xcb :ycb ycb :style style
                  :reversible (= transform 1) :precincts precincts)))

(defun copy-cparams-of (vector)
  "Return a copy of the vector VECTOR of CPARAMS, each copied."
  (map 'vector #'copy-cparams vector))

(defun apply-quantization (params data pos end)
  "Put the quantization that the QCD or QCC marker body from POS to END
holds into PARAMS."
  (let* ((sq (u8 data pos))
         (style (logand sq 31))
         (steps '()))
    (setf pos (1+ pos))
    (case style
      (0 (loop :while (< pos end)
               :do (push (cons (ash (u8 data pos) -3) 0) steps)
                   (incf pos)))
      (t (loop :while (< (1+ pos) end)
               :do (let ((v (u16 data pos)))
                     (push (cons (ash v -11) (logand v #x7FF)) steps)
                     (incf pos 2)))))
    (setf (cparams-qstyle params) style
          (cparams-guard params) (ash sq -5)
          (cparams-steps params) (coerce (nreverse steps) 'simple-vector))))

(defun read-siz (cs data pos)
  "Read the SIZ marker body at POS into the codestream CS."
  (setf (codestream-xsiz cs) (u32 data (+ pos 2))
        (codestream-ysiz cs) (u32 data (+ pos 6))
        (codestream-xosiz cs) (u32 data (+ pos 10))
        (codestream-yosiz cs) (u32 data (+ pos 14))
        (codestream-xtsiz cs) (u32 data (+ pos 18))
        (codestream-ytsiz cs) (u32 data (+ pos 22))
        (codestream-xtosiz cs) (u32 data (+ pos 26))
        (codestream-ytosiz cs) (u32 data (+ pos 30)))
  (let ((n (u16 data (+ pos 34))))
    (when (or (zerop n) (> n 16384)) (fail "bad component count"))
    (when (or (zerop (codestream-xtsiz cs)) (zerop (codestream-ytsiz cs))
              (<= (codestream-xsiz cs) (codestream-xosiz cs))
              (<= (codestream-ysiz cs) (codestream-yosiz cs)))
      (fail "bad image size"))
    (setf (codestream-infos cs)
          (coerce (loop :for i :below n
                        :for p = (+ pos 36 (* 3 i))
                        :collect (let ((s (u8 data p)))
                                   (make-cinfo (1+ (logand s 127))
                                               (logtest s 128)
                                               (max 1 (u8 data (+ p 1)))
                                               (max 1 (u8 data (+ p 2))))))
                  'simple-vector))))

(defun component-index (cs data pos)
  "Return the component number at POS of DATA, and the position after it."
  (if (< (length (codestream-infos cs)) 257)
      (values (u8 data pos) (1+ pos))
      (values (u16 data pos) (+ pos 2))))

(defun read-marker-segment (cs data marker pos end tparams cparams tile)
  "Read the marker segment MARKER whose body is from POS up to END into
TPARAMS and CPARAMS, the vector of the parameters of the components. TILE
is true in the header of a tile."
  (declare (ignorable tile))
  (case marker
    (#xFF52
     (let* ((scod (u8 data pos))
            (poc-prog (u8 data (+ pos 1)))
            (layers (u16 data (+ pos 2)))
            (mct (u8 data (+ pos 4)))
            (base (read-cod-body data (+ pos 5) scod)))
       (setf (tparams-prog tparams) poc-prog
             (tparams-layers tparams) (max 1 layers)
             (tparams-mct tparams) mct
             (tparams-sop tparams) (logtest scod 2)
             (tparams-eph tparams) (logtest scod 4))
       (dotimes (i (length cparams))
         (let ((c (aref cparams i)))
           (setf (cparams-levels c) (cparams-levels base)
                 (cparams-xcb c) (cparams-xcb base)
                 (cparams-ycb c) (cparams-ycb base)
                 (cparams-style c) (cparams-style base)
                 (cparams-reversible c) (cparams-reversible base)
                 (cparams-precincts c) (cparams-precincts base))))))
    (#xFF53
     (multiple-value-bind (i p) (component-index cs data pos)
       (let* ((scoc (u8 data p))
              (base (read-cod-body data (1+ p) scoc))
              (c (aref cparams i)))
         (setf (cparams-levels c) (cparams-levels base)
               (cparams-xcb c) (cparams-xcb base)
               (cparams-ycb c) (cparams-ycb base)
               (cparams-style c) (cparams-style base)
               (cparams-reversible c) (cparams-reversible base)
               (cparams-precincts c) (cparams-precincts base)))))
    (#xFF5C
     (dotimes (i (length cparams))
       (apply-quantization (aref cparams i) data pos end)))
    (#xFF5D
     (multiple-value-bind (i p) (component-index cs data pos)
       (apply-quantization (aref cparams i) data p end)))
    (#xFF5E
     (multiple-value-bind (i p) (component-index cs data pos)
       (setf (cparams-roishift (aref cparams i)) (u8 data (+ p 1)))))
    (#xFF5F
     (let ((p pos) (wide (>= (length (codestream-infos cs)) 257)))
       (loop :while (< p end)
             :do (let* ((rs (u8 data p))
                        (cs0 (if wide (u16 data (+ p 1)) (u8 data (+ p 1))))
                        (q (+ p (if wide 3 2)))
                        (lye (u16 data q))
                        (re (u8 data (+ q 2)))
                        (ce0 (if wide (u16 data (+ q 3)) (u8 data (+ q 3))))
                        (q2 (+ q (if wide 5 4)))
                        (prog (u8 data q2)))
                   (setf (tparams-pocs tparams)
                         (append (tparams-pocs tparams)
                                 (list (list rs cs0 lye re
                                             (if (zerop ce0) 256 ce0)
                                             prog))))
                   (setf p (1+ q2))))))
    ((#xFF60 #xFF61) (fail "packed packet headers"))))

(defun read-main-header (cs data)
  "Read the main header of the codestream DATA into CS. Return the
position of the first tile part."
  (unless (and (= (u8 data 0) #xFF) (= (u8 data 1) #x4F))
    (fail "no start of codestream"))
  (let ((pos 2) (tp (make-tparams)) (cp nil))
    (loop
      (let ((marker (u16 data pos)))
        (when (= marker #xFF90)
          (setf (codestream-tparams cs) tp
                (codestream-cparams cs) cp)
          (return pos))
        (let* ((len (u16 data (+ pos 2)))
               (body (+ pos 4)) (end (+ pos 2 len)))
          (when (= marker #xFF51)
            (read-siz cs data body)
            (setf cp (coerce (loop :repeat (length (codestream-infos cs))
                                   :collect (make-cparams))
                             'simple-vector)))
          (unless (member marker '(#xFF51))
            (unless cp (fail "no SIZ"))
            (read-marker-segment cs data marker body end tp cp nil))
          (setf pos end))))))

(defun read-tile-parts (cs data pos)
  "Read the tile parts of DATA from POS on, and keep the body of every
tile in CS."
  (loop
    (when (>= (+ pos 2) (length data)) (return))
    (let ((marker (u16 data pos)))
      (cond
        ((= marker #xFFD9) (return))
        ((/= marker #xFF90) (fail "marker ~X where a tile part belongs"
                                  marker))
        (t
         (let* ((tile (u16 data (+ pos 4)))
                (psot (u32 data (+ pos 6)))
                (end (if (zerop psot) (length data) (+ pos psot)))
                (p (+ pos 12))
                (tp (or (gethash tile (codestream-tile-tparams cs))
                        (setf (gethash tile (codestream-tile-tparams cs))
                              (copy-tparams (codestream-tparams cs)))))
                (cp (or (gethash tile (codestream-tile-cparams cs))
                        (setf (gethash tile (codestream-tile-cparams cs))
                              (copy-cparams-of (codestream-cparams cs))))))
           (setf end (min end (length data)))
           (loop
             (let ((m (u16 data p)))
               (when (= m #xFF93) (incf p 2) (return))
               (let ((len (u16 data (+ p 2))))
                 (read-marker-segment cs data m (+ p 4) (+ p 2 len) tp cp t)
                 (incf p (+ 2 len)))))
           (push (cons p end) (gethash tile (codestream-bodies cs)))
           (setf pos end)))))))

;;; Tag trees

(defstruct (tagtree (:constructor %make-tagtree))
  "A tag tree: LEVELS from the leaves to the root, each a list of the
width, the height, the VALUE vector and the LOW vector."
  levels)

(defun make-tagtree (w h)
  "Return a tag tree for W by H leaves."
  (let ((levels '()))
    (loop
      (push (list w h (make-array (* w h) :initial-element 1000000)
                  (make-array (* w h) :initial-element 0))
            levels)
      (when (and (<= w 1) (<= h 1)) (return))
      (setf w (ceiling w 2) h (ceiling h 2)))
    (%make-tagtree :levels (nreverse levels))))

;;; Packet headers

(defstruct (pbr (:constructor make-pbr (data pos end)))
  "A reader of the bits of a packet header, which skips the bit that
follows a byte of 255."
  (data nil :type octets) (pos 0 :type fixnum) (end 0 :type fixnum)
  (buf 0 :type fixnum) (ct 0 :type fixnum))

(defun pbr-bit (r)
  "Read one bit of the packet header R."
  (when (= 0 (pbr-ct r))
    (when (>= (pbr-pos r) (pbr-end r)) (fail "packet ends early"))
    (setf (pbr-ct r) (if (= (pbr-buf r) 255) 7 8)
          (pbr-buf r) (aref (pbr-data r) (pbr-pos r)))
    (incf (pbr-pos r)))
  (decf (pbr-ct r))
  (logand 1 (ash (pbr-buf r) (- (pbr-ct r)))))

(defun pbr-bits (r n)
  "Read N bits of R as a number."
  (let ((v 0))
    (dotimes (i n v) (setf v (logior (ash v 1) (pbr-bit r))))))

(defun pbr-align (r)
  "Go on to the next whole byte of R, past a stuffed byte."
  (when (= (pbr-buf r) 255)
    (incf (pbr-pos r)))
  (setf (pbr-ct r) 0 (pbr-buf r) 0))

(defun tagtree-decode (tree x y threshold r)
  "Read from the packet header R whether the value of the leaf X, Y of
TREE is below THRESHOLD, and return true when it is."
  (let ((path '()))
    ;; the nodes from the root to the leaf
    (loop :for (w h value low) :in (tagtree-levels tree)
          :for shift :from 0
          :do (push (list value low (+ (ash x (- shift))
                                       (* w (ash y (- shift)))))
                    path))
    (let ((low 0) (last nil))
      (dolist (node path)
        (destructuring-bind (value lows index) node
          (when (> low (aref lows index)) (setf (aref lows index) low))
          (setf low (aref lows index))
          (loop :while (and (< low threshold)
                            (< low (aref value index)))
                :do (if (= 1 (pbr-bit r))
                        (setf (aref value index) low)
                        (incf low)))
          (setf (aref lows index) low)
          (setf last (< (aref value index) threshold))))
      last)))

;;; Tiles

(defstruct (cblk (:constructor make-cblk (x0 y0 x1 y1)))
  "A code block: its edges in the coordinates of the band, whether it is
INCLUDED, the zero bit planes ZBP, LBLOCK, the passes seen, and the SEGS."
  x0 y0 x1 y1 (included nil) (zbp 0) (lblock 3) (npasses 0) (segs nil))

(defstruct (seg (:constructor make-seg (maxpasses)))
  "A segment of code block data: the passes it can hold and has, and the
CHUNKS, conses of start and end in the body of the tile."
  maxpasses (passes 0) (chunks nil))

(defstruct (pband (:constructor make-pband))
  "The code blocks of a band within one precinct."
  (cblks #()) (ncw 0) (nch 0) incl zbp)

(defstruct (band (:constructor make-band))
  "A subband: its ORIENT, 0 LL, 1 HL, 2 LH, 3 HH, the edges, the number
of bit planes NUMBPS and the STEP, and the DATA of its coefficients."
  orient x0 y0 x1 y1 numbps step data)

(defstruct (res (:constructor make-res))
  "A resolution: the edges, the number of precincts across PW and down PH,
the exponents of the precinct, the BANDS and the PRECINCTS, each a list of
PBANDs."
  x0 y0 x1 y1 pw ph ppx ppy bands precincts)

(defstruct (tcomp (:constructor make-tcomp))
  "A component of a tile: the edges, the RESOLUTIONS and the parameters."
  x0 y0 x1 y1 resolutions params info)

(defun band-quantization (params orient resno depth)
  "Return the quantization step and the number of bit planes of the band
ORIENT of resolution RESNO of a component of DEPTH bits with PARAMS."
  (let* ((levels (cparams-levels params))
         (index (if (= resno 0) 0 (+ 1 (* 3 (1- resno)) (1- orient))))
         (nb (if (= resno 0) levels (- levels resno -1)))
         (steps (cparams-steps params))
         (derived (= 1 (cparams-qstyle params)))
         (entry (if derived
                    (aref steps 0)
                    (aref steps (min index (1- (length steps))))))
         (exp (if derived (+ (car entry) (- nb levels)) (car entry)))
         (mant (cdr entry))
         (gain (ecase orient (0 0) (1 1) (2 1) (3 2)))
         (numbps (+ (cparams-guard params) exp -1
                    (cparams-roishift params))))
    (values (if (= 0 (cparams-qstyle params))
                1.0
                (* (expt 2.0 (- (+ depth gain) exp))
                   (+ 1.0 (/ mant 2048.0))))
            numbps)))

(defun build-resolution (tc params resno info)
  "Make resolution RESNO of the tile component TC, with its bands and the
code blocks of its precincts."
  (let* ((levels (cparams-levels params))
         (shift (- levels resno))
         (rx0 (ceil-shift (tcomp-x0 tc) shift))
         (ry0 (ceil-shift (tcomp-y0 tc) shift))
         (rx1 (ceil-shift (tcomp-x1 tc) shift))
         (ry1 (ceil-shift (tcomp-y1 tc) shift))
         (pp (nth resno (cparams-precincts params)))
         (ppx (car pp)) (ppy (cdr pp))
         (pw (if (= rx1 rx0) 0
                 (- (ceil-shift rx1 ppx) (ash rx0 (- ppx)))))
         (ph (if (= ry1 ry0) 0
                 (- (ceil-shift ry1 ppy) (ash ry0 (- ppy)))))
         (res (make-res :x0 rx0 :y0 ry0 :x1 rx1 :y1 ry1 :pw pw :ph ph
                        :ppx ppx :ppy ppy))
         (orients (if (= resno 0) '(0) '(1 2 3))))
    (setf (res-bands res)
          (loop :for orient :in orients
                :collect
                (let* ((nb (if (= resno 0) levels (1+ shift)))
                       (xob (if (member orient '(1 3)) 1 0))
                       (yob (if (member orient '(2 3)) 1 0))
                       (half (if (= resno 0) 0 (ash 1 (1- nb))))
                       (b (make-band
                           :orient orient
                           :x0 (ceil-shift (- (tcomp-x0 tc) (* half xob)) nb)
                           :y0 (ceil-shift (- (tcomp-y0 tc) (* half yob)) nb)
                           :x1 (ceil-shift (- (tcomp-x1 tc) (* half xob)) nb)
                           :y1 (ceil-shift (- (tcomp-y1 tc) (* half yob))
                                           nb))))
                  (multiple-value-bind (step numbps)
                      (band-quantization params orient resno
                                         (cinfo-depth info))
                    (setf (band-step b) step (band-numbps b) numbps))
                  b)))
    (let ((xcb (min (cparams-xcb params) (if (= resno 0) ppx (1- ppx))))
          (ycb (min (cparams-ycb params) (if (= resno 0) ppy (1- ppy)))))
      (setf (res-precincts res)
            (loop :for piy :below ph
                  :append
                  (loop :for pix :below pw
                        :collect
                        (loop :for b :in (res-bands res)
                              :collect
                              (build-pband b res resno pix piy xcb ycb))))))
    res))

(defun build-pband (b res resno pix piy xcb ycb)
  "Return the PBAND of the band B in the precinct PI, PJ of RES, with its
code blocks of the exponents XCB and YCB."
  (let* ((psx (if (= resno 0) (res-ppx res) (1- (res-ppx res))))
         (psy (if (= resno 0) (res-ppy res) (1- (res-ppy res))))
         (base-x (ash (+ (ash (res-x0 res) (- (res-ppx res))) pix) psx))
         (base-y (ash (+ (ash (res-y0 res) (- (res-ppy res))) piy) psy))
         (x0 (max base-x (band-x0 b)))
         (y0 (max base-y (band-y0 b)))
         (x1 (min (+ base-x (ash 1 psx)) (band-x1 b)))
         (y1 (min (+ base-y (ash 1 psy)) (band-y1 b)))
         (pb (make-pband)))
    (when (and (< x0 x1) (< y0 y1))
      (let* ((cx0 (ash (ash x0 (- xcb)) xcb))
             (cy0 (ash (ash y0 (- ycb)) ycb))
             (ncw (- (ceil-shift x1 xcb) (ash x0 (- xcb))))
             (nch (- (ceil-shift y1 ycb) (ash y0 (- ycb)))))
        (setf (pband-ncw pb) ncw (pband-nch pb) nch
              (pband-incl pb) (make-tagtree ncw nch)
              (pband-zbp pb) (make-tagtree ncw nch)
              (pband-cblks pb)
              (coerce
               (loop :for j :below nch
                     :append
                     (loop :for i :below ncw
                           :collect
                           (let ((gx (+ cx0 (ash i xcb)))
                                 (gy (+ cy0 (ash j ycb))))
                             (make-cblk (max gx x0) (max gy y0)
                                        (min (+ gx (ash 1 xcb)) x1)
                                        (min (+ gy (ash 1 ycb)) y1)))))
               'simple-vector))))
    pb))

;;; Packets

(defun segment-limit (style passno)
  "Return how many passes the segment that holds pass PASSNO may have, for
the block STYLE."
  (cond ((logtest style 4) 1)
        ((logtest style 1)
         (cond ((< passno 10) (- 10 passno))
               ((= 0 (mod (- passno 10) 3)) 2)
               ((= 1 (mod (- passno 10) 3)) 1)
               (t 1)))
        (t 109)))

(defun read-pass-count (r)
  "Read the number of coding passes of a block from the packet header R."
  (cond ((= 0 (pbr-bit r)) 1)
        ((= 0 (pbr-bit r)) 2)
        (t (let ((v (pbr-bits r 2)))
             (if (< v 3)
                 (+ 3 v)
                 (let ((w (pbr-bits r 5)))
                   (if (< w 31) (+ 6 w) (+ 37 (pbr-bits r 7)))))))))

(defun read-packet (r tile-data res precinct layer style eph)
  "Read the packet of PRECINCT of RES for LAYER, its header from the
reader R and the data from TILE-DATA after it. Return the position after
the packet. STYLE is the block style, and EPH true when the header ends
with a marker."
  (let ((included '()))
    (when (= 1 (pbr-bit r))
      (loop :for pb :in precinct :for band :in (res-bands res)
            :do (loop :for cb :across (pband-cblks pb)
                      :for index :from 0
                      :do (multiple-value-bind (cy cx)
                              (floor index (pband-ncw pb))
                            (let ((inc
                                    (if (cblk-included cb)
                                        (= 1 (pbr-bit r))
                                        (tagtree-decode (pband-incl pb) cx
                                                        cy (1+ layer) r))))
                              (when inc
                                (unless (cblk-included cb)
                                  (let ((i 1))
                                    (loop :until (tagtree-decode
                                                  (pband-zbp pb) cx cy i r)
                                          :do (incf i)
                                              (when (> i 100)
                                                (fail "bad bit planes")))
                                    (setf (cblk-zbp cb) (1- i)
                                          (cblk-included cb) t)))
                                (let ((n (read-pass-count r)))
                                  (loop :while (= 1 (pbr-bit r))
                                        :do (incf (cblk-lblock cb)))
                                  (let ((remaining n))
                                    (loop :while (> remaining 0)
                                          :do
                                             (let ((seg (first
                                                         (cblk-segs cb))))
                                               (when (or (null seg)
                                                         (>= (seg-passes seg)
                                                             (seg-maxpasses
                                                              seg)))
                                                 (setf seg
                                                       (make-seg
                                                        (segment-limit
                                                         style
                                                         (cblk-npasses cb))))
                                                 (push seg (cblk-segs cb)))
                                               (let* ((take
                                                        (min remaining
                                                             (- (seg-maxpasses
                                                                 seg)
                                                                (seg-passes
                                                                 seg))))
                                                      (bits
                                                        (+ (cblk-lblock cb)
                                                           (1- (integer-length
                                                                take))))
                                                      (len (pbr-bits
                                                            r bits)))
                                                 (incf (seg-passes seg)
                                                       take)
                                                 (incf (cblk-npasses cb)
                                                       take)
                                                 (decf remaining take)
                                                 (push (list seg len)
                                                       included)))))))))))
      (pbr-align r))
    (when (and eph (< (1+ (pbr-pos r)) (pbr-end r))
               (= #xFF (aref (pbr-data r) (pbr-pos r)))
               (= #x92 (aref (pbr-data r) (1+ (pbr-pos r)))))
      (incf (pbr-pos r) 2))
    (let ((pos (pbr-pos r)))
      (dolist (entry (nreverse included))
        (destructuring-bind (seg len) entry
          (when (> (+ pos len) (length tile-data))
            (setf len (max 0 (- (length tile-data) pos))))
          (push (cons pos (+ pos len)) (seg-chunks seg))
          (incf pos len)))
      pos)))

;;; Code blocks

(defstruct (raw (:constructor make-raw (data)))
  "A reader of the bits of a segment that is not arithmetic coded."
  (data nil :type octets) (pos 0 :type fixnum) (buf 0 :type fixnum)
  (ct 0 :type fixnum))

(defun raw-bit (r)
  "Read one bit of the raw segment R."
  (when (= 0 (raw-ct r))
    (let ((prev (raw-buf r)))
      (setf (raw-buf r) (if (< (raw-pos r) (length (raw-data r)))
                            (aref (raw-data r) (raw-pos r))
                            0)
            (raw-ct r) (if (= prev 255) 7 8))
      (incf (raw-pos r))))
  (decf (raw-ct r))
  (logand 1 (ash (raw-buf r) (- (raw-ct r)))))

(defun reset-contexts (contexts)
  "Put the 19 CONTEXTS of a block at their first states."
  (fill contexts 0)
  (set-context contexts 0 4 0)
  (set-context contexts 17 3 0)
  (set-context contexts 18 46 0))

(defun zero-context (orient h v d)
  "Return the context of the significance of a sample of a band with
orientation ORIENT, from the counts H, V and D of its significant
neighbors, Table D.1."
  (declare (type fixnum orient h v d))
  (when (= orient 1) (rotatef h v))
  (if (= orient 3)
      (let ((hv (+ h v)))
        (cond ((>= d 3) 8)
              ((= d 2) (if (>= hv 1) 7 6))
              ((= d 1) (cond ((>= hv 2) 5) ((= hv 1) 4) (t 3)))
              (t (cond ((>= hv 2) 2) ((= hv 1) 1) (t 0)))))
      (cond ((= h 2) 8)
            ((= h 1) (cond ((>= v 1) 7) ((>= d 1) 6) (t 5)))
            (t (cond ((= v 2) 4) ((= v 1) 3) ((>= d 2) 2) ((= d 1) 1)
                     (t 0))))))

(defun decode-codeblock (cb band body style reversible)
  "Decode the code block CB of BAND, whose bytes are in BODY, with the
block STYLE, and put its coefficients into the data of the band."
  (declare (type octets body) (type fixnum style))
  (let* ((w (- (cblk-x1 cb) (cblk-x0 cb)))
         (h (- (cblk-y1 cb) (cblk-y0 cb)))
         (numbps (- (band-numbps band) (cblk-zbp cb)))
         (orient (band-orient band))
         (stride (+ w 2))
         (flags (make-array (* stride (+ h 2))
                            :element-type '(unsigned-byte 8)
                            :initial-element 0))
         (mag (make-array (* w h) :element-type '(signed-byte 32)
                                  :initial-element 0))
         (contexts (make-contexts 19))
         (bypass (logtest style 1))
         (reset (logtest style 2))
         (vsc (logtest style 8))
         (segsym (logtest style 32))
         (bp (1- numbps))
         (passtype 2)
         (passno 0)
         (mq nil) (raw nil))
    (declare (type fixnum w h numbps stride bp passtype passno orient)
             (type (simple-array (unsigned-byte 8) (*)) flags)
             (type (simple-array (signed-byte 32) (*)) mag))
    (when (or (<= numbps 0) (> numbps 30)) (return-from decode-codeblock))
    (reset-contexts contexts)
    (flet ((sig (i) (logand 1 (aref flags i)))
           (contribution (i)
             (let ((f (aref flags i)))
               (if (logtest f 1) (if (logtest f 2) -1 1) 0))))
      (declare (inline sig contribution))
      (labels ((counts (idx below)
                 (values (+ (sig (1- idx)) (sig (1+ idx)))
                         (+ (sig (- idx stride))
                            (if below (sig (+ idx stride)) 0))
                         (+ (sig (- idx stride 1)) (sig (+ (- idx stride) 1))
                            (if below
                                (+ (sig (+ idx stride -1))
                                   (sig (+ idx stride 1)))
                                0))))
               (zc (idx below)
                 (multiple-value-bind (hh v d) (counts idx below)
                   (zero-context orient hh v d)))
               (decode-bit (ctx)
                 (if raw (raw-bit raw) (mq-decode mq contexts ctx)))
               (sign-bit (idx below)
                 (let* ((hc (max -1 (min 1 (+ (contribution (1- idx))
                                              (contribution (1+ idx))))))
                        (vc (max -1 (min 1 (+ (contribution (- idx stride))
                                              (if below
                                                  (contribution
                                                   (+ idx stride))
                                                  0))))))
                   (multiple-value-bind (ctx xor)
                       (case hc
                         (1 (values (ecase vc (1 13) (0 12) (-1 11)) 0))
                         (0 (ecase vc (1 (values 10 0)) (0 (values 9 0))
                              (-1 (values 10 1))))
                         (t (values (ecase vc (1 11) (0 12) (-1 13)) 1)))
                     (if raw
                         (raw-bit raw)
                         (logxor xor (mq-decode mq contexts ctx))))))
               (set-significant (idx pos negative)
                 (setf (aref flags idx)
                       (logior (aref flags idx) 1 (if (= negative 1) 2 0))
                       (aref mag pos) (ash 3 bp)))
               (below-p (y) (not (and vsc (= 3 (logand y 3)))))
               (neighbors-p (idx y)
                 (multiple-value-bind (hh v d) (counts idx (below-p y))
                   (> (+ hh v d) 0)))
               (sig-pass ()
                 (loop :for y0 :of-type fixnum :from 0 :below h :by 4
                       :do (dotimes (x w)
                             (loop :for y :of-type fixnum :from y0
                                     :below (min h (+ y0 4))
                                   :do (let* ((idx (+ (1+ x)
                                                      (* (1+ y) stride)))
                                              (below (below-p y)))
                                         (when (= 0 (logand
                                                     (aref flags idx) 1))
                                           (let ((ctx (zc idx below)))
                                             (when (/= ctx 0)
                                               (when (= 1 (decode-bit ctx))
                                                 (set-significant
                                                  idx (+ x (* y w))
                                                  (sign-bit idx below)))
                                               (setf (aref flags idx)
                                                     (logior (aref flags idx)
                                                             4))))))))))
               (ref-pass ()
                 (let ((one (ash 1 bp)))
                   (loop :for y0 :of-type fixnum :from 0 :below h :by 4
                         :do (dotimes (x w)
                               (loop :for y :of-type fixnum :from y0
                                       :below (min h (+ y0 4))
                                     :do (let* ((idx (+ (1+ x)
                                                        (* (1+ y) stride)))
                                                (f (aref flags idx)))
                                           (when (= 1 (logand f 5))
                                             (let* ((ctx
                                                      (cond
                                                        ((logtest f 8) 16)
                                                        ((neighbors-p
                                                          idx y)
                                                         15)
                                                        (t 14)))
                                                    (bit (decode-bit ctx))
                                                    (pos (+ x (* y w))))
                                               (incf (aref mag pos)
                                                     (if (= bit 1)
                                                         one (- one)))
                                               (setf (aref flags idx)
                                                     (logior f 8))))))))))
               (clean-pass ()
                 (loop :for y0 :of-type fixnum :from 0 :below h :by 4
                       :do (dotimes (x w)
                             (let ((start 0))
                               (declare (type fixnum start))
                               (when (and (< (+ y0 3) h)
                                          (loop :for k :below 4
                                                :always
                                                (let ((idx (+ (1+ x)
                                                              (* (+ y0 k 1)
                                                                 stride))))
                                                  (and (= 0 (logand
                                                             (aref flags idx)
                                                             5))
                                                       (= 0 (zc idx
                                                                (below-p
                                                                 (+ y0
                                                                    k))))))))
                                 (if (= 0 (mq-decode mq contexts 17))
                                     (setf start 4)
                                     (let* ((r (logior
                                                (ash (mq-decode mq contexts
                                                                18)
                                                     1)
                                                (mq-decode mq contexts 18)))
                                            (y (+ y0 r))
                                            (idx (+ (1+ x)
                                                    (* (1+ y) stride))))
                                       (set-significant
                                        idx (+ x (* y w))
                                        (sign-bit idx (below-p y)))
                                       (setf start (1+ r)))))
                               (loop :for k :of-type fixnum :from start
                                       :below 4
                                     :for y :of-type fixnum = (+ y0 k)
                                     :while (< y h)
                                     :do (let* ((idx (+ (1+ x)
                                                        (* (1+ y) stride)))
                                                (below (below-p y)))
                                           (when (= 0 (logand
                                                       (aref flags idx) 5))
                                             (let ((ctx (zc idx below)))
                                               (when (= 1 (mq-decode
                                                           mq contexts ctx))
                                                 (set-significant
                                                  idx (+ x (* y w))
                                                  (sign-bit idx below)))))
                                           (setf (aref flags idx)
                                                 (logandc2 (aref flags idx)
                                                           4)))))))
                 (when segsym
                   (dotimes (k 4) (mq-decode mq contexts 18)))))
        (declare (inline counts zc decode-bit below-p))
        (dolist (seg (reverse (cblk-segs cb)))
          (let* ((data (let ((out (make-octets
                                   (reduce #'+ (seg-chunks seg)
                                           :key (lambda (c)
                                                  (- (cdr c) (car c)))
                                           :initial-value 0)))
                             (at 0))
                         (dolist (c (reverse (seg-chunks seg)) out)
                           (replace out body :start1 at :start2 (car c)
                                             :end2 (cdr c))
                           (incf at (- (cdr c) (car c))))))
                 (rawp (and bypass (>= passno 10) (/= passtype 2))))
            (setf raw (and rawp (make-raw data))
                  mq (and (not rawp) (make-mq data 0 (length data))))
            (dotimes (i (seg-passes seg))
              (when (< bp 0) (return))
              (ecase passtype
                (0 (sig-pass))
                (1 (ref-pass))
                (2 (clean-pass)))
              (when reset (reset-contexts contexts))
              (incf passno)
              (incf passtype)
              (when (= passtype 3)
                (setf passtype 0)
                (decf bp)))))))
    ;; the coefficients into the band
    (let* ((bw (- (band-x1 band) (band-x0 band)))
           (data (band-data band))
           (step (band-step band))
           (ox (- (cblk-x0 cb) (band-x0 band)))
           (oy (- (cblk-y0 cb) (band-y0 band))))
      (dotimes (y h)
        (dotimes (x w)
          (let* ((v (aref mag (+ x (* y w))))
                 (neg (logtest (aref flags (+ (1+ x) (* (1+ y) stride))) 2))
                 (at (+ ox x (* (+ oy y) bw))))
            (declare (type fixnum v at))
            (if reversible
                (let ((m (ash v -1)))
                  (setf (aref (the (simple-array (signed-byte 32) (*))
                                   data)
                              at)
                        (if neg (- m) m)))
                (let ((m (* v 0.5 step)))
                  (setf (aref (the (simple-array single-float (*)) data)
                              at)
                        (if neg (- m) m))))))))))

;;; Wavelets

(defconstant +pad+ 6
  "How far the extension of a line goes past each end.")

(declaim (inline reflect-index))
(defun reflect-index (j n)
  "Return the index in 0 to N-1 that J reflects to at the ends of a line
of N samples, symmetric about the first and the last."
  (declare (type fixnum j n))
  (if (= n 1)
      0
      (let* ((p (* 2 (1- n))) (m (mod j p)))
        (if (>= m n) (- p m) m))))

(defun synth-53 (buf n u0)
  "Undo the reversible 5/3 filter on the N samples of BUF, interleaved
from the absolute index U0, in the middle of the line of +PAD+ extra
samples each side."
  (declare (type (simple-array (signed-byte 32) (*)) buf)
           (type fixnum n u0) (optimize speed (safety 0)))
  (if (= n 1)
      (when (oddp u0)
        (setf (aref buf +pad+) (truncate (aref buf +pad+) 2)))
      (progn
        (loop :for k :of-type fixnum :from 1 :to +pad+
              :do (setf (aref buf (- +pad+ k))
                        (aref buf (+ +pad+ (reflect-index (- k) n)))
                        (aref buf (+ +pad+ n -1 k))
                        (aref buf (+ +pad+ (reflect-index (+ n -1 k) n)))))
        (loop :for j :of-type fixnum :from -2 :to (+ n 1)
              :when (evenp (+ u0 j))
                :do (let ((i (+ +pad+ j)))
                      (decf (aref buf i)
                            (ash (+ (aref buf (1- i)) (aref buf (1+ i)) 2)
                                 -2))))
        (loop :for j :of-type fixnum :from -1 :to n
              :when (oddp (+ u0 j))
                :do (let ((i (+ +pad+ j)))
                      (incf (aref buf i)
                            (ash (+ (aref buf (1- i)) (aref buf (1+ i)))
                                 -1)))))))

(defconstant +alpha+ -1.586134342059924f0 "A lifting constant of 9/7.")
(defconstant +beta+ -0.052980118572961f0 "A lifting constant of 9/7.")
(defconstant +gamma+ 0.882911075530934f0 "A lifting constant of 9/7.")
(defconstant +delta+ 0.443506852043971f0 "A lifting constant of 9/7.")
(defconstant +k+ 1.230174104914001f0 "The scale of 9/7.")

(defun synth-97 (buf n u0)
  "Undo the irreversible 9/7 filter on the N samples of BUF, as SYNTH-53
does for the other."
  (declare (type (simple-array single-float (*)) buf)
           (type fixnum n u0) (optimize speed (safety 0)))
  (if (= n 1)
      (when (oddp u0)
        (setf (aref buf +pad+) (* 0.5f0 (aref buf +pad+))))
      (progn
        (loop :for k :of-type fixnum :from 1 :to +pad+
              :do (setf (aref buf (- +pad+ k))
                        (aref buf (+ +pad+ (reflect-index (- k) n)))
                        (aref buf (+ +pad+ n -1 k))
                        (aref buf (+ +pad+ (reflect-index (+ n -1 k) n)))))
        (loop :for j :of-type fixnum :from (- +pad+) :below (+ n +pad+)
              :do (if (evenp (+ u0 j))
                      (setf (aref buf (+ +pad+ j))
                            (* +k+ (aref buf (+ +pad+ j))))
                      (setf (aref buf (+ +pad+ j))
                            (/ (aref buf (+ +pad+ j)) +k+))))
        (flet ((lift (from to parity c)
                 (declare (type fixnum from to parity)
                          (type single-float c))
                 (loop :for j :of-type fixnum :from from :below to
                       :when (= parity (mod (+ u0 j) 2))
                         :do (let ((i (+ +pad+ j)))
                               (decf (aref buf i)
                                     (* c (+ (aref buf (1- i))
                                             (aref buf (1+ i)))))))))
          (lift (+ (- +pad+) 1) (- (+ n +pad+) 1) 0 +delta+)
          (lift (+ (- +pad+) 2) (- (+ n +pad+) 2) 1 +gamma+)
          (lift (+ (- +pad+) 3) (- (+ n +pad+) 3) 0 +beta+)
          (lift 0 n 1 +alpha+)))))

(defun synthesize (res-list reversible)
  "Return the samples of the tile component TC, after the inverse wavelet
transform of its resolutions RES-LIST, as one array and its width."
  (let* ((r0 (first res-list))
         (lowest (band-data (first (res-bands r0))))
         (cur lowest))
    (loop :for res :in (rest res-list)
          :for prev :in res-list
          :do (let* ((w (- (res-x1 res) (res-x0 res)))
                     (h (- (res-y1 res) (res-y0 res)))
                     (out (if reversible
                              (make-array (* w h)
                                          :element-type '(signed-byte 32)
                                          :initial-element 0)
                              (make-array (* w h)
                                          :element-type 'single-float
                                          :initial-element 0.0f0)))
                     (pw (- (res-x1 prev) (res-x0 prev)))
                     (hl (first (res-bands res)))
                     (lh (second (res-bands res)))
                     (hh (third (res-bands res))))
                (flet ((band-w (b) (- (band-x1 b) (band-x0 b))))
                  (dotimes (j h)
                    (dotimes (i w)
                      (let* ((x (+ (res-x0 res) i)) (y (+ (res-y0 res) j))
                             (u (ash x -1)) (v (ash y -1))
                             (value
                               (cond
                                 ((and (evenp x) (evenp y))
                                  (aref cur (+ (- u (res-x0 prev))
                                               (* pw (- v (res-y0 prev))))))
                                 ((evenp y)
                                  (aref (band-data hl)
                                        (+ (- u (band-x0 hl))
                                           (* (band-w hl)
                                              (- v (band-y0 hl))))))
                                 ((evenp x)
                                  (aref (band-data lh)
                                        (+ (- u (band-x0 lh))
                                           (* (band-w lh)
                                              (- v (band-y0 lh))))))
                                 (t
                                  (aref (band-data hh)
                                        (+ (- u (band-x0 hh))
                                           (* (band-w hh)
                                              (- v (band-y0 hh)))))))))
                        (setf (aref out (+ i (* j w))) value)))))
                (if reversible
                    (filter-plane out w h (res-x0 res) (res-y0 res)
                                  #'synth-53 '(signed-byte 32) 0)
                    (filter-plane out w h (res-x0 res) (res-y0 res)
                                  #'synth-97 'single-float 0.0f0))
                (setf cur out)))
    cur))

(defun filter-plane (plane w h x0 y0 function type zero)
  "Run FUNCTION, a one dimensional synthesis, over the rows and then the
columns of PLANE, W by H, which starts at X0, Y0."
  (let ((line (make-array (+ w (* 2 +pad+)) :element-type type
                                            :initial-element zero)))
    (dotimes (j h)
      (dotimes (i w)
        (setf (aref line (+ +pad+ i)) (aref plane (+ i (* j w)))))
      (funcall function line w x0)
      (dotimes (i w)
        (setf (aref plane (+ i (* j w))) (aref line (+ +pad+ i)))))
    (let ((column (make-array (+ h (* 2 +pad+)) :element-type type
                                                :initial-element zero)))
      (dotimes (i w)
        (dotimes (j h)
          (setf (aref column (+ +pad+ j)) (aref plane (+ i (* j w)))))
        (funcall function column h y0)
        (dotimes (j h)
          (setf (aref plane (+ i (* j w))) (aref column (+ +pad+ j))))))))

;;; Tiles

(defun tile-bounds (cs index)
  "Return the edges of tile INDEX of the codestream CS."
  (let* ((ntx (ceil-div (- (codestream-xsiz cs) (codestream-xtosiz cs))
                        (codestream-xtsiz cs)))
         (p (mod index ntx)) (q (floor index ntx))
         (xt (codestream-xtsiz cs)) (yt (codestream-ytsiz cs)))
    (values (max (+ (codestream-xtosiz cs) (* p xt)) (codestream-xosiz cs))
            (max (+ (codestream-ytosiz cs) (* q yt)) (codestream-yosiz cs))
            (min (+ (codestream-xtosiz cs) (* (1+ p) xt))
                 (codestream-xsiz cs))
            (min (+ (codestream-ytosiz cs) (* (1+ q) yt))
                 (codestream-ysiz cs)))))

(defun build-tile-components (cs index cparams)
  "Return the components of tile INDEX, with their resolutions, bands and
code blocks, for the parameters CPARAMS."
  (multiple-value-bind (tx0 ty0 tx1 ty1) (tile-bounds cs index)
    (coerce
     (loop :for info :across (codestream-infos cs)
           :for params :across cparams
           :collect
           (let ((tc (make-tcomp
                      :x0 (ceil-div tx0 (cinfo-xr info))
                      :y0 (ceil-div ty0 (cinfo-yr info))
                      :x1 (ceil-div tx1 (cinfo-xr info))
                      :y1 (ceil-div ty1 (cinfo-yr info))
                      :params params :info info)))
             (setf (tcomp-resolutions tc)
                   (loop :for r :to (cparams-levels params)
                         :collect (build-resolution tc params r info)))
             (dolist (res (tcomp-resolutions tc))
               (setf (res-precincts res)
                     (coerce (res-precincts res) 'simple-vector))
               (dolist (b (res-bands res))
                 (let ((n (* (max 0 (- (band-x1 b) (band-x0 b)))
                             (max 0 (- (band-y1 b) (band-y0 b))))))
                   (setf (band-data b)
                         (if (cparams-reversible params)
                             (make-array n :element-type '(signed-byte 32)
                                           :initial-element 0)
                             (make-array n :element-type 'single-float
                                           :initial-element 0.0f0))))))
             tc))
     'simple-vector)))

(defun packet-sequence (tcomps tparams tx0 ty0 tx1 ty1 emit)
  "Call EMIT with the layer, resolution, component and precinct number of
every packet of the tile, in the order that TPARAMS says."
  (let* ((ncomps (length tcomps))
         (maxres (loop :for tc :across tcomps
                       :maximize (length (tcomp-resolutions tc))))
         (layers (tparams-layers tparams))
         (done (make-hash-table :test 'equal))
         (volumes (or (tparams-pocs tparams)
                      (list (list 0 0 layers maxres ncomps
                                  (tparams-prog tparams))))))
    (labels ((res-of (c r)
               (let ((list (tcomp-resolutions (aref tcomps c))))
                 (and (< r (length list)) (nth r list))))
             (go-packet (l r c p)
               (let ((key (list l r c p)))
                 (unless (gethash key done)
                   (setf (gethash key done) t)
                   (funcall emit l r c p))))
             (all-precincts (l r c)
               (let ((res (res-of c r)))
                 (when res
                   (dotimes (p (* (res-pw res) (res-ph res)))
                     (go-packet l r c p)))))
             (position-step (axis)
               (let ((best nil))
                 (loop :for c :below ncomps
                       :do (let* ((tc (aref tcomps c))
                                  (levels (cparams-levels (tcomp-params tc)))
                                  (xr (if (eq axis :x)
                                          (cinfo-xr (tcomp-info tc))
                                          (cinfo-yr (tcomp-info tc)))))
                             (loop :for r :to levels
                                   :for res = (res-of c r)
                                   :do (let ((s (* xr
                                                   (ash 1
                                                        (+ (if (eq axis :x)
                                                               (res-ppx res)
                                                               (res-ppy res))
                                                           (- levels r))))))
                                         (setf best (if best (min best s)
                                                        s))))))
                 best))
             (at-position (c r x y)
               ;; the precinct number that begins at X, Y, or NIL
               (let ((res (res-of c r)))
                 (when (and res (plusp (res-pw res)) (plusp (res-ph res)))
                   (let* ((tc (aref tcomps c))
                          (levels (cparams-levels (tcomp-params tc)))
                          (lv (- levels r))
                          (xr (cinfo-xr (tcomp-info tc)))
                          (yr (cinfo-yr (tcomp-info tc)))
                          (rpx (+ (res-ppx res) lv))
                          (rpy (+ (res-ppy res) lv)))
                     (when (and (or (zerop (mod y (ash yr rpy)))
                                    (and (= y ty0)
                                         (/= 0 (mod (ash (res-y0 res) lv)
                                                    (ash 1 rpy)))))
                                (or (zerop (mod x (ash xr rpx)))
                                    (and (= x tx0)
                                         (/= 0 (mod (ash (res-x0 res) lv)
                                                    (ash 1 rpx))))))
                       (let ((pix (- (ash (ceil-div x (ash xr lv))
                                         (- (res-ppx res)))
                                    (ash (res-x0 res) (- (res-ppx res)))))
                             (piy (- (ash (ceil-div y (ash yr lv))
                                         (- (res-ppy res)))
                                    (ash (res-y0 res) (- (res-ppy res))))))
                         (when (and (< -1 pix (res-pw res))
                                    (< -1 piy (res-ph res)))
                           (+ pix (* piy (res-pw res))))))))))
             (by-position (function)
               ;; call FUNCTION with each X and Y that can begin a
               ;; precinct, in raster order
               (let ((dx (position-step :x)) (dy (position-step :y)))
                 (loop :for y = ty0 :then (+ y (- dy (mod y dy)))
                       :while (< y ty1)
                       :do (loop :for x = tx0 :then (+ x (- dx (mod x dx)))
                                 :while (< x tx1)
                                 :do (funcall function x y)))))
             (at-all-layers (r c x y lye)
               (let ((p (at-position c r x y)))
                 (when p
                   (dotimes (l lye) (go-packet l r c p)))))
             (walk (rs cs lye re ce prog)
               (let ((ce (min ce ncomps)) (re (min re maxres))
                     (lye (min lye layers)))
                 (ecase prog
                   (0 (loop :for l :below lye
                            :do (loop :for r :from rs :below re
                                      :do (loop :for c :from cs :below ce
                                                :do (all-precincts l r c)))))
                   (1 (loop :for r :from rs :below re
                            :do (loop :for l :below lye
                                      :do (loop :for c :from cs :below ce
                                                :do (all-precincts l r c)))))
                   (2 (loop :for r :from rs :below re
                            :do (by-position
                                 (lambda (x y)
                                   (loop :for c :from cs :below ce
                                         :do (at-all-layers r c x y
                                                            lye))))))
                   (3 (by-position
                       (lambda (x y)
                         (loop :for c :from cs :below ce
                               :do (loop :for r :from rs :below re
                                         :do (at-all-layers r c x y
                                                            lye))))))
                   (4 (loop :for c :from cs :below ce
                            :do (by-position
                                 (lambda (x y)
                                   (loop :for r :from rs :below re
                                         :do (at-all-layers r c x y
                                                            lye))))))))))
      (dolist (v volumes)
        (destructuring-bind (rs cs lye re ce prog) v
          (walk rs cs lye re ce prog))))))

(defun tile-body (cs index data)
  "Return the bytes of tile INDEX, its tile parts joined."
  (let* ((parts (reverse (gethash index (codestream-bodies cs))))
         (out (make-octets (reduce #'+ parts
                                   :key (lambda (p) (- (cdr p) (car p)))
                                   :initial-value 0)))
         (at 0))
    (dolist (p parts out)
      (replace out data :start1 at :start2 (car p) :end2 (cdr p))
      (incf at (- (cdr p) (car p))))))

(defun decode-tile (cs index data planes)
  "Decode tile INDEX of CS, from the codestream DATA, into the vectors
PLANES, one for each component."
  (let* ((tparams (or (gethash index (codestream-tile-tparams cs))
                      (codestream-tparams cs)))
         (cparams (or (gethash index (codestream-tile-cparams cs))
                      (codestream-cparams cs)))
         (tcomps (build-tile-components cs index cparams))
         (body (tile-body cs index data))
         (pos 0))
    (multiple-value-bind (tx0 ty0 tx1 ty1) (tile-bounds cs index)
      (handler-case
          (packet-sequence
           tcomps tparams tx0 ty0 tx1 ty1
           (lambda (layer r c p)
             (let* ((tc (aref tcomps c))
                    (res (nth r (tcomp-resolutions tc)))
                    (style (cparams-style (tcomp-params tc))))
               (when (and (tparams-sop tparams)
                          (< (+ pos 5) (length body))
                          (= #xFF (aref body pos))
                          (= #x91 (aref body (1+ pos))))
                 (incf pos 6))
               (when (>= pos (length body)) (fail "no more packets"))
               (setf pos (read-packet (make-pbr body pos (length body)) body
                                      res (svref (res-precincts res) p)
                                      layer style (tparams-eph tparams))))))
        (jpx-error () nil)))
    ;; the code blocks
    (loop :for tc :across tcomps
          :do (let* ((params (tcomp-params tc))
                     (style (cparams-style params)))
                (dolist (res (tcomp-resolutions tc))
                  (loop :for precinct :across (res-precincts res)
                        :do (loop :for pb :in precinct
                                  :for band :in (res-bands res)
                                  :do (loop :for cb :across (pband-cblks pb)
                                            :when (cblk-segs cb)
                                              :do (decode-codeblock
                                                   cb band body style
                                                   (cparams-reversible
                                                    params))))))))
    ;; the wavelets
    (let ((arrays (map 'vector
                       (lambda (tc)
                         (synthesize (tcomp-resolutions tc)
                                     (cparams-reversible
                                      (tcomp-params tc))))
                       tcomps)))
      (when (and (/= 0 (tparams-mct tparams)) (>= (length arrays) 3))
        (inverse-mct arrays (cparams-reversible
                             (tcomp-params (aref tcomps 0)))))
      (loop :for tc :across tcomps :for array :across arrays
            :for plane :across planes :for info :across
                                               (codestream-infos cs)
            :do (store-tile tc array plane info cs)))))

(defun inverse-mct (arrays reversible)
  "Undo the component transform on the first three of ARRAYS."
  (let ((a (aref arrays 0)) (b (aref arrays 1)) (c (aref arrays 2)))
    (when (= (length a) (length b) (length c))
      (dotimes (i (length a))
        (if reversible
            (let* ((y0 (aref a i)) (y1 (aref b i)) (y2 (aref c i))
                   (g (- y0 (ash (+ y1 y2) -2))))
              (setf (aref a i) (+ y2 g) (aref b i) g (aref c i) (+ y1 g)))
            (let ((y0 (aref a i)) (y1 (aref b i)) (y2 (aref c i)))
              (setf (aref a i) (+ y0 (* 1.402f0 y2))
                    (aref b i) (- y0 (* 0.34413f0 y1) (* 0.71414f0 y2))
                    (aref c i) (+ y0 (* 1.772f0 y1)))))))))

(defun store-tile (tc array plane info cs)
  "Put the samples of ARRAY, a tile component, into the whole component
PLANE, shifted to unsigned and cut to the depth of INFO."
  (let* ((xr (cinfo-xr info)) (yr (cinfo-yr info))
         (cx0 (ceil-div (codestream-xosiz cs) xr))
         (cy0 (ceil-div (codestream-yosiz cs) yr))
         (cw (- (ceil-div (codestream-xsiz cs) xr) cx0))
         (depth (cinfo-depth info))
         (shift (if (cinfo-signed info) 0 (ash 1 (1- depth))))
         (lo (if (cinfo-signed info) (- (ash 1 (1- depth))) 0))
         (hi (if (cinfo-signed info) (1- (ash 1 (1- depth)))
                 (1- (ash 1 depth))))
         (w (- (tcomp-x1 tc) (tcomp-x0 tc)))
         (h (- (tcomp-y1 tc) (tcomp-y0 tc))))
    (dotimes (j h)
      (dotimes (i w)
        (let* ((raw (aref array (+ i (* j w))))
               (v (+ shift (if (integerp raw) raw (round raw))))
               (at (+ (- (+ (tcomp-x0 tc) i) cx0)
                      (* cw (- (+ (tcomp-y0 tc) j) cy0)))))
          (setf (aref plane at) (max lo (min hi v))))))))

;;; The file

(defun decode-codestream (data)
  "Decode the codestream DATA. Return the planes, a vector of arrays of the
samples of each component, the width and height of the image, and the
CINFOs of the components."
  (let ((cs (make-codestream)))
    (let ((pos (read-main-header cs data)))
      (read-tile-parts cs data pos))
    (let* ((width (- (codestream-xsiz cs) (codestream-xosiz cs)))
           (height (- (codestream-ysiz cs) (codestream-yosiz cs)))
           (ntx (ceil-div (- (codestream-xsiz cs) (codestream-xtosiz cs))
                          (codestream-xtsiz cs)))
           (nty (ceil-div (- (codestream-ysiz cs) (codestream-ytosiz cs))
                          (codestream-ytsiz cs)))
           (infos (codestream-infos cs)))
      (when (> (* width height (length infos)) 400000000)
        (fail "image too large"))
      (when (> (* ntx nty) 65535) (fail "too many tiles"))
      (let ((planes
              (map 'vector
                   (lambda (info)
                     (let ((cx0 (ceil-div (codestream-xosiz cs)
                                          (cinfo-xr info)))
                           (cy0 (ceil-div (codestream-yosiz cs)
                                          (cinfo-yr info))))
                       (make-array
                        (* (- (ceil-div (codestream-xsiz cs) (cinfo-xr info))
                              cx0)
                           (- (ceil-div (codestream-ysiz cs)
                                        (cinfo-yr info))
                              cy0))
                        :element-type '(signed-byte 32)
                        :initial-element 0)))
                   infos)))
        (dotimes (index (* ntx nty))
          (when (gethash index (codestream-bodies cs))
            (decode-tile cs index data planes)))
        (values planes width height infos
                (codestream-xosiz cs) (codestream-yosiz cs))))))

(defstruct (jp2 (:constructor make-jp2))
  "What the boxes of a JP2 file say: the ENUMCS of the color
specification, whether an ICC profile is used, the PALETTE as a list of
columns, the component mapping CMAP, and the channel definitions CDEF."
  (enumcs nil) (palette nil) (cmap nil) (cdef nil) (codestream nil))

(defun read-boxes (data start end function)
  "Call FUNCTION with the type, as a string, and the start and end of the
body of each box of DATA from START up to END."
  (let ((pos start))
    (loop :while (<= (+ pos 8) end)
          :do (let* ((len (u32 data pos))
                     (type (map 'string #'code-char
                                (subseq data (+ pos 4) (+ pos 8))))
                     (body (+ pos 8)))
                (when (= len 1)
                  (setf len (logior (ash (u32 data (+ pos 8)) 32)
                                    (u32 data (+ pos 12)))
                        body (+ pos 16)))
                (let ((box-end (if (= len 0) end (min end (+ pos len)))))
                  (when (< box-end body) (return))
                  (funcall function type body box-end)
                  (setf pos box-end))))))

(defun read-jp2 (data)
  "Read the boxes of the JP2 file DATA and return a JP2."
  (let ((jp2 (make-jp2)))
    (read-boxes
     data 0 (length data)
     (lambda (type start end)
       (cond
         ((string= type "jp2c")
          (setf (jp2-codestream jp2) (subseq data start end)))
         ((string= type "jp2h")
          (read-boxes
           data start end
           (lambda (type start end)
             (cond
               ((string= type "colr")
                (when (and (null (jp2-enumcs jp2)) (= 1 (u8 data start)))
                  (setf (jp2-enumcs jp2) (u32 data (+ start 3)))))
               ((string= type "pclr")
                (let* ((ne (u16 data start)) (npc (u8 data (+ start 2)))
                       (depths (loop :for i :below npc
                                     :collect (1+ (logand 127
                                                          (u8 data
                                                              (+ start 3
                                                                 i))))))
                       (pos (+ start 3 npc))
                       (columns (loop :repeat npc :collect
                                      (make-array ne))))
                  (dotimes (e ne)
                    (loop :for column :in columns :for d :in depths
                          :do (let ((bytes (ceiling d 8)) (v 0))
                                (dotimes (k bytes)
                                  (setf v (logior (ash v 8)
                                                  (u8 data (+ pos k)))))
                                (incf pos bytes)
                                (setf (aref column e)
                                      (cond ((= d 8) v)
                                            ((< d 8)
                                             (floor (* (min v (1- (ash 1 d)))
                                                       255)
                                                    (1- (ash 1 d))))
                                            (t (ash v (- 8 d))))))))
                  (setf (jp2-palette jp2) columns)))
               ((string= type "cmap")
                (setf (jp2-cmap jp2)
                      (loop :for p :from start :below (- end 3) :by 4
                            :collect (list (u16 data p) (u8 data (+ p 2))
                                           (u8 data (+ p 3))))))
               ((string= type "cdef")
                (setf (jp2-cdef jp2)
                      (loop :for p :from (+ start 2) :below (- end 5) :by 6
                            :collect (list (u16 data p) (u16 data (+ p 2))
                                           (u16 data (+ p 4)))))))))))))
    jp2))

(defun to-byte (value depth signed)
  "Return the sample VALUE of DEPTH bits as a byte."
  (let ((v (if signed (+ value (ash 1 (1- depth))) value)))
    (cond ((= depth 8) v)
          ((> depth 8) (ash v (- 8 depth)))
          (t (floor (* v 255) (1- (ash 1 depth)))))))

(defun decode-jpx (data &key (expand-palette t))
  "Decode the JPEG 2000 DATA, a JP2 file or a codestream. When the file
has a palette and EXPAND-PALETTE is false, the single channel of indexes
is returned as it is. Return the bytes
of the samples, one for each, the components of a point together, the
width and height, the number of components, the color space as :GRAY, :RGB,
:CMYK or NIL when the file does not say, and the bytes of the alpha channel
or NIL."
  (let* ((jp2 (cond ((and (> (length data) 12)
                          (= (u32 data 0) 12) (= (u32 data 4) #x6A502020))
                     (read-jp2 data))
                    (t (let ((j (make-jp2)))
                         (setf (jp2-codestream j) data)
                         j))))
         (codestream (or (jp2-codestream jp2) (fail "no codestream"))))
    (multiple-value-bind (planes width height infos xo yo)
        (decode-codestream codestream)
      (let* ((n (length planes))
             (channels '()))
        ;; every channel as bytes of the whole picture: (index . bytes)
        (dotimes (c n)
          (let* ((info (aref infos c))
                 (plane (aref planes c))
                 (xr (cinfo-xr info)) (yr (cinfo-yr info))
                 (cx0 (ceil-div xo xr)) (cy0 (ceil-div yo yr))
                 (cw (- (ceil-div (+ xo width) xr) cx0))
                 (ch (- (ceil-div (+ yo height) yr) cy0))
                 (out (make-octets (* width height))))
            (dotimes (y height)
              (dotimes (x width)
                (let ((cx (min (1- cw) (max 0 (- (floor (+ xo x) xr) cx0))))
                      (cy (min (1- ch) (max 0 (- (floor (+ yo y) yr) cy0)))))
                  (setf (aref out (+ x (* y width)))
                        (max 0 (min 255
                                    (to-byte (aref plane (+ cx (* cy cw)))
                                             (cinfo-depth info)
                                             (cinfo-signed info))))))))
            (push out channels)))
        (setf channels (coerce (nreverse channels) 'vector))
        ;; the palette
        (when (and (jp2-palette jp2) (not expand-palette))
          (let* ((depth (cinfo-depth (aref infos 0)))
                 (source (aref channels 0))
                 (out (make-octets (length source))))
            (dotimes (i (length source))
              (setf (aref out i)
                    (if (< depth 8)
                        (floor (* (aref source i) (1- (ash 1 depth)))
                               255)
                        (aref source i))))
            (setf channels (vector out))))
        (when (and expand-palette (jp2-palette jp2) (jp2-cmap jp2))
          (setf channels
                (coerce
                 (loop :for (component type column) :in (jp2-cmap jp2)
                       :collect
                       (let ((source (aref channels component)))
                         (if (= type 1)
                             (let ((out (make-octets (length source)))
                                   (table (nth column (jp2-palette jp2)))
                                   (depth (cinfo-depth
                                           (aref infos component))))
                               (dotimes (i (length source) out)
                                 (let* ((index
                                          (if (< depth 8)
                                              (floor (* (aref source i)
                                                        (1- (ash 1 depth)))
                                                     255)
                                              (aref source i))))
                                   (setf (aref out i)
                                         (aref table
                                               (min index
                                                    (1- (length table))))))))
                             source)))
                 'vector)))
        (when (and expand-palette (jp2-palette jp2)
                   (null (jp2-cmap jp2)) (= 1 (length channels)))
          (let ((source (aref channels 0)))
            (setf channels
                  (coerce
                   (loop :for table :in (jp2-palette jp2)
                         :collect
                         (let ((out (make-octets (length source))))
                           (dotimes (i (length source) out)
                             (setf (aref out i)
                                   (aref table
                                         (min (aref source i)
                                              (1- (length table))))))))
                   'vector))))
        ;; color and alpha channels
        (let* ((count (length channels))
               (color '()) (alpha nil))
          (if (jp2-cdef jp2)
              (let ((colors (remove-if-not (lambda (e) (= 0 (second e)))
                                           (jp2-cdef jp2))))
                (setf color (mapcar #'first
                                    (sort (copy-list colors) #'<
                                          :key #'third)))
                (let ((a (find-if (lambda (e) (member (second e) '(1 2)))
                                  (jp2-cdef jp2))))
                  (when a (setf alpha (aref channels (first a))))))
              (setf color (loop :for i :below count :collect i)))
          (let* ((enumcs (or (jp2-enumcs jp2)
                             ;; chroma that is subsampled is sYCC, as
                             ;; the reference decoder takes it
                             (and (>= count 3) (null (jp2-cdef jp2))
                                  (< 1 (max (cinfo-xr (aref infos 1))
                                            (cinfo-yr (aref infos 1))))
                                  18)))
                 (nc (cond ((member enumcs '(16 18)) 3)
                           ((= (or enumcs 0) 17) 1)
                           ((= (or enumcs 0) 12) 4)
                           (t (min (length color)
                                   (if (>= (length color) 4) 4
                                       (if (>= (length color) 3) 3
                                           (length color))))))))
            (setf color (subseq color 0 (min nc (length color))))
            (let* ((nc (length color))
                   (out (make-octets (* width height nc))))
              (dotimes (i (* width height))
                (dotimes (k nc)
                  (setf (aref out (+ k (* i nc)))
                        (aref (aref channels (nth k color)) i))))
              (when (and (eql enumcs 18) (= nc 3))
                (dotimes (i (* width height))
                  (let* ((y (aref out (* 3 i)))
                         (cb (- (aref out (+ 1 (* 3 i))) 128))
                         (cr (- (aref out (+ 2 (* 3 i))) 128)))
                    (flet ((clamp (v) (max 0 (min 255 (round v)))))
                      (setf (aref out (* 3 i)) (clamp (+ y (* 1.402 cr)))
                            (aref out (+ 1 (* 3 i)))
                            (clamp (- y (* 0.344136 cb) (* 0.714136 cr)))
                            (aref out (+ 2 (* 3 i)))
                            (clamp (+ y (* 1.772 cb))))))))
              (values out width height nc
                      (case nc (1 :gray) (3 :rgb) (4 :cmyk))
                      alpha))))))))
