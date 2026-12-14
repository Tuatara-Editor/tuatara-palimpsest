;;;; local.lisp --- A scanned page's local traces set beside the rest of the page, region by region.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A page saved as a JPEG keeps the traces of that save all over: every
;;;; block of 8 by 8 pixels was rounded to the same steps. A region laid in
;;;; after the save, a word typed again over healed paper, a stamp or a
;;;; signature put on, a patch of cloned paper, lacks them, though it may
;;;; match the page's look, ink and grain. The page is cut into tiles of
;;;; 16 by 16 pixels; what each holds of the traces is set beside what the
;;;; whole page holds, and tiles that fall short together make a region.
;;;; The same tiles tell paper painted over: a scanner leaves grain on all
;;;; the paper it reads, a box or a brush of one colour none.

(in-package #:palimpsest)

(defstruct (trace-region (:copier nil) (:predicate nil))
  "A region of a scanned picture whose traces of a JPEG save fall short of
the rest of the page's (LOCAL-TRACES), or that a later save changed
\(PICTURE-CHANGES, kind :REWRITTEN). KIND is :LATTICE, a picture kept
without loss whose blocks were once a JPEG's (LATTICE-TILES), or
:REQUANTISED, a JPEG saved twice whose blocks show the first save's steps
\(REQUANTISED-TILES), or :FLAT, paper with far less grain than the page's,
painted over (FLAT-REGIONS). X0 Y0 X1 Y1 are its pixels in the picture (the
last excluded), TILES how many tiles of 16 by 16 pixels it holds. SCORE is
how many standard deviations it stands from the page (TRACE-REGIONS), or for
:FLAT how many times less its paper strays than the page's. OWN and USUAL
are the measure in the region and over the page: the mean cosine of a whole
turn times its frequencies for :LATTICE, the share of its frequencies on the
first save's empty steps for :REQUANTISED, the mean square of how far its
paper's pixels lie from their mean in each tile for :FLAT."
  kind x0 y0 x1 y1 (tiles 0) (score 0d0) (own 0d0) (usual 0d0))

(defparameter *trace-tile* 16
  "The side, in pixels, of the tiles a scanned page is cut into for its local
traces (LOCAL-TRACES): two JPEG blocks across and down, as small as a figure
or a short word, large enough for a tile to hold a few dozen frequencies.")

(defparameter *trace-tile-least* 2d0
  "How many standard deviations, at least, a tile must fall short of its
page for it to join a region (TRACE-REGIONS). The region is then judged on
all of its tiles together.")

(defun trace-regions (counts sums deviation tiles-across x0 y0 kind
                      &key (rate (/ (reduce #'+ sums) (max 1 (reduce #'+ counts)))) (least *trace-tile-least*))
  "The regions of a page cut into tiles (*TRACE-TILE*), TILES-ACROSS to a
row, the first at pixel X0, Y0, whose measure stands apart from the page's.
COUNTS and SUMS hold, for each tile, how many values were measured and
their sum; DEVIATION, called with the page's RATE, a count and a sum, says
how far that sum stands from what the rate gives for so many values, in
the measure's own units (standard deviations, or times as far as is
typical), more being further on the side that tells. RATE is the sum of
SUMS over the sum of COUNTS unless given. A tile of 4 values or
more standing LEAST or more (*TRACE-TILE-LEAST* unless given) joins its
neighbours that do, across and down and on the slant; each region so joined
is judged on the counts and sums of all its tiles together. As
TRACE-REGIONs of KIND, the furthest first; their USUAL is RATE."
  (declare (type (simple-array fixnum (*)) counts) (type (simple-array double-float (*)) sums)
           (type fixnum tiles-across))
  (let* ((n (length counts)) (z (make-array n :element-type 'double-float :initial-element 0d0))
         (seen (make-array n :element-type 'bit :initial-element 0)) (out '()))
    (dotimes (k n)
      (when (>= (aref counts k) 4)
        (setf (aref z k) (funcall deviation rate (aref counts k) (aref sums k)))))
    (dotimes (k n)
      (when (and (zerop (sbit seen k)) (>= (aref z k) least))
        (let ((stack (list k)) (count 0) (sum 0d0) (tiles 0)
              (left most-positive-fixnum) (top most-positive-fixnum) (right -1) (bottom -1))
          (setf (sbit seen k) 1)
          (loop while stack
                do (let* ((at (pop stack)) (tx (mod at tiles-across)) (ty (floor at tiles-across)))
                     (incf tiles) (incf count (aref counts at)) (incf sum (aref sums at))
                     (setf left (min left tx) right (max right tx) top (min top ty) bottom (max bottom ty))
                     (loop for dy from -1 to 1
                           do (loop for dx from -1 to 1
                                    for nx = (+ tx dx) for ny = (+ ty dy) for next = (+ (* ny tiles-across) nx)
                                    when (and (< -1 nx tiles-across) (< -1 next n) (zerop (sbit seen next))
                                              (>= (aref z next) least))
                                      do (setf (sbit seen next) 1) (push next stack)))))
          (push (make-trace-region :kind kind :tiles tiles
                                   :x0 (+ x0 (* left *trace-tile*)) :y0 (+ y0 (* top *trace-tile*))
                                   :x1 (+ x0 (* (1+ right) *trace-tile*)) :y1 (+ y0 (* (1+ bottom) *trace-tile*))
                                   :score (funcall deviation rate count sum) :own (/ sum (max 1 count)) :usual rate)
                out))))
    (sort out #'> :key #'trace-region-score)))

(defun lattice-deviation (rate count sum)
  "How many standard deviations SUM, the sum of the cosine of a whole turn
times each of COUNT frequencies (LATTICE-TILES), stands below what RATE,
the page's mean cosine, gives for so many. Spread evenly, as a region laid
in after the JPEG save leaves them, each cosine strays by the root of a
half."
  (/ (- (* count rate) sum) (sqrt (/ count 2d0))))

(defun count-deviation (rate count sum)
  "How far SUM, how many of COUNT values fell on an empty step
\(REQUANTISED-TILES), stands above what RATE, the page's share, gives for so
many: the signed root of twice the Poisson deviance. A few values falling
where the page holds almost none cannot carry it far, as a share's plain
deviation would."
  (let ((expected (* count rate)))
    (if (<= expected 0)
        0d0
        (let ((d (* 2 (- (if (plusp sum) (* sum (log (/ sum expected))) 0) (- sum expected)))))
          (float (* (signum (- sum expected)) (sqrt (max 0 d))) 1d0)))))

(defun tile-grid (width height x0 y0)
  "How many tiles (*TRACE-TILE*) a picture WIDTH by HEIGHT holds across and
down from pixel X0, Y0, as two values; none past its edge."
  (values (max 0 (floor (- width x0) *trace-tile*)) (max 0 (floor (- height y0) *trace-tile*))))

(defun lattice-tiles (grey width height colours x0 y0)
  "For each tile (*TRACE-TILE*) of the picture GREY (WIDTH by HEIGHT, in
COLOURS as PICTURE-GREY gives them) kept without loss but once saved as a
JPEG whose grid of blocks began at X0, Y0 (JPEG-HISTORY), how near whole
numbers the frequencies of its blocks lie, as HISTORY-LATTICE measures it:
how many frequencies were measured and the sum of the cosine of a whole
turn times each, as two vectors, a tile after another along each row. The
page's whole sums them all. A block with a pixel clipped or of one grey
level is passed over."
  (declare (type grey-pixels grey) (type fixnum width height x0 y0))
  (multiple-value-bind (across down) (tile-grid width height x0 y0)
    (let* ((counts (make-array (* across down) :element-type 'fixnum :initial-element 0))
           (sums (make-array (* across down) :element-type 'double-float :initial-element 0d0))
           (clipped (clipped-pixels grey colours))
           (rows (make-array 64 :element-type 'double-float)) (out (make-array 64 :element-type 'double-float))
           (least (float *history-least* 1d0)) (per (floor *trace-tile* 8))
           (left (let ((mask (make-array 64 :element-type 'bit :initial-element 0)))
                   (dolist (k *history-rational* mask) (setf (sbit mask k) 1)))))
      (declare (type simple-bit-vector clipped left) (type double-float least) (type fixnum per))
      (dotimes (by (* down per))
        (job-check-stop)
        (dotimes (bx (* across per))
          (let ((bx0 (+ x0 (* bx 8))) (by0 (+ y0 (* by 8))) (tile (+ (* (floor by per) across) (floor bx per))))
            (declare (type fixnum bx0 by0 tile))
            (unless (loop for j below 8
                          thereis (let ((at (+ (* (+ by0 j) width) bx0)))
                                    (loop for i below 8 thereis (= 1 (sbit clipped (+ at i))))))
              (when (block-all-frequencies grey width bx0 by0 rows out)
                (dotimes (k 64)
                  (when (zerop (sbit left k))
                    (let ((c (aref out k)))
                      (when (>= (abs c) least)
                        (incf (aref sums tile) (cos (* 2d0 pi c)))
                        (incf (aref counts tile)))))))))))
      (values counts sums across))))

(defparameter *requantised-tile-frequencies* 15
  "How many of a JPEG's lowest frequencies are read in each block for the
first save's steps (REQUANTISED-TILES).")

(defun empty-steps (histogram)
  "Which steps of HISTOGRAM, a 2-dimensional array of counts (frequency,
step plus 40 for steps from -40 to 40), a first save with coarser steps
left all but empty: two or more from nothing, holding under a fifth of the
geometric mean of the steps beside them, the fuller of which holds 50
blocks or more. As a bit array of the same shape, and how many such steps
there are."
  (let ((empty (make-array (array-dimensions histogram) :element-type 'bit :initial-element 0)) (count 0))
    (dotimes (j (array-dimension histogram 0))
      (loop for v from -39 to 39
            for before = (aref histogram j (+ v 39)) for after = (aref histogram j (+ v 41))
            when (and (>= (abs v) 2) (>= (max before after) 50)
                      (< (aref histogram j (+ v 40)) (* 0.2 (sqrt (* before after)))))
              do (setf (aref empty j (+ v 40)) 1) (incf count)))
    (values empty count)))

(defparameter *requantised-corner-off* 0.15
  "How far from its steps, at most, a JPEG's frequencies may lie on the grid
from its corner (JPEG-GRID) for the grid to be taken there without trying
the other 63 places (REQUANTISED-TILES), a quarter being none: the most
REQUANTISED-MEASURE takes for a JPEG left as it was decoded.")

(defun requantised-tiles (grey width height colours table)
  "For each tile (*TRACE-TILE*) of the JPEG whose pixels are GREY (WIDTH by
HEIGHT, in COLOURS as PICTURE-GREY gives them), saved with TABLE (its 64 steps
in the order it keeps them), how many of the values of its lowest
*REQUANTISED-TILE-FREQUENCIES* frequencies (those whose steps are 1 or
more), two steps or more from nothing,
fall on a step a first save with coarser steps left all but empty over the
whole picture (EMPTY-STEPS). A JPEG saved twice so leaves those steps
empty in every block that went through both saves; a block made between
the two lands on them as often as on any. As five values: how many such
values each tile holds and how many of them lie on empty steps, as two
vectors, a tile after another along each row; the tiles across; the corner
of the picture's grid (X0 Y0, JPEG-GRID); and how many empty steps the
picture has. A picture turned a quarter as its EXIF says it is held has its
frequencies across and down swapped: TABLE is read so when its frequencies
lie nearer its steps that way, at the corner or wherever the grid is
searched for. NIL when the grid is not found, or fewer than 5 frequencies
have steps."
  (declare (type grey-pixels grey) (type fixnum width height))
  (flet ((step-of (p turned)
           ;; the step of frequency P, across plus eight times down; for a picture turned a quarter, as its EXIF
           ;; says it is held, that of the frequency down plus eight times across
           (elt table (position (if turned (+ (* 8 (mod p 8)) (floor p 8)) p) *zigzag*))))
    (let* ((positions (coerce (loop for k from 1 to *requantised-tile-frequencies*
                                    for p = (aref *zigzag* k)
                                    ;; a step of nothing rounds nothing: such a frequency is not read
                                    when (and (>= (step-of p nil) 1) (>= (step-of p t) 1)) collect p)
                              '(simple-array fixnum (*))))
           (clipped (clipped-pixels grey colours))
           (ways (loop for turned in '(nil t)
                       collect (map '(simple-array double-float (*)) (lambda (p) (float (step-of p turned) 1d0))
                                    positions)))
           (steps nil))
      (when (< (length positions) 5)
        (return-from requantised-tiles nil))
      (multiple-value-bind (x0 y0)
          ;; a JPEG decoded as it was saved has its grid at the corner, on its own steps or, turned a quarter, on
          ;; its steps turned; elsewhere both are searched for on fewer blocks; the way lying nearer its steps wins
          (let ((some (subseq positions 0 5)) (best-off nil) (best-x nil) (best-y nil))
            (flet ((try (corners most)
                     (dolist (these ways)
                       (multiple-value-bind (x y off) (jpeg-grid grey clipped width height some (subseq these 0 5)
                                                                 corners most)
                         (when (and x (or (null best-off) (< off best-off)))
                           (setf steps these best-off off best-x x best-y y))))))
              (try '(0) 20000)
              (unless (and best-off (<= best-off *requantised-corner-off*))
                (setf best-off nil)
                (try (loop for k below 64 collect k) 4000))
              (values best-x best-y)))
      (when x0
        (multiple-value-bind (across down) (tile-grid width height x0 y0)
          (let* ((per (floor *trace-tile* 8)) (blocks-across (* across per)) (blocks-down (* down per))
                 (frequencies (length positions))
                 (values (make-array (* blocks-across blocks-down frequencies) :element-type '(signed-byte 8)
                                                                               :initial-element 0))
                 (histogram (make-array (list frequencies 81) :element-type 'fixnum :initial-element 0))
                 (out (make-array frequencies :element-type 'double-float))
                 (counts (make-array (* across down) :element-type 'fixnum :initial-element 0))
                 (sums (make-array (* across down) :element-type 'double-float :initial-element 0d0)))
            ;; 0 stands for a value not kept: nothing, one step, past 40 steps, or a block clipped
            (dotimes (by blocks-down)
              (job-check-stop)
              (dotimes (bx blocks-across)
                (when (block-frequencies grey clipped width (+ x0 (* bx 8)) (+ y0 (* by 8)) positions out)
                  (dotimes (j frequencies)
                    (let ((v (round (aref out j) (aref steps j))))
                      (when (<= (abs v) 40)
                        (incf (aref histogram j (+ v 40)))
                        (when (>= (abs v) 2)
                          (setf (aref values (+ (* (+ (* by blocks-across) bx) frequencies) j)) v))))))))
            (multiple-value-bind (empty count) (empty-steps histogram)
              (dotimes (by blocks-down)
                (dotimes (bx blocks-across)
                  (let ((tile (+ (* (floor by per) across) (floor bx per))))
                    (dotimes (j frequencies)
                      (let ((v (aref values (+ (* (+ (* by blocks-across) bx) frequencies) j))))
                        (unless (zerop v)
                          (incf (aref counts tile))
                          (incf (aref sums tile) (sbit empty j (+ v 40)))))))))
              (values counts sums across (list x0 y0) count)))))))))

(defparameter *flat-ink-reach* 3
  "How near ink, in pixels, a pixel may lie and still not be measured as
blank paper for its grain (GRAIN-TILES): the blur of a scan's strokes
reaches about so far.")

(defun near-ink (grey width height level)
  "Which pixels of GREY (WIDTH by HEIGHT) lie within *FLAT-INK-REACH* pixels
across, down or both of one darker than LEVEL, that one too: a vector of
bits, 1 for near ink."
  (declare (type grey-pixels grey) (type fixnum width height level))
  (let ((across (make-array (length grey) :element-type 'bit :initial-element 0))
        (near (make-array (length grey) :element-type 'bit :initial-element 0))
        (reach *flat-ink-reach*))
    (declare (type simple-bit-vector across near) (type fixnum reach) (optimize speed))
    (dotimes (y height)
      (let ((at (* y width)) (last most-negative-fixnum))
        (declare (type fixnum at last))
        (dotimes (x width)
          (when (< (aref grey (+ at x)) level)
            (loop for k of-type fixnum from (max 0 (+ last reach 1) (- x reach)) to (min (1- width) (+ x reach))
                  do (setf (sbit across (+ at k)) 1))
            (setf last x)))))
    (dotimes (x width)
      (let ((last most-negative-fixnum))
        (declare (type fixnum last))
        (dotimes (y height)
          (when (= 1 (sbit across (+ (* y width) x)))
            (loop for k of-type fixnum from (max 0 (+ last reach 1) (- y reach)) to (min (1- height) (+ y reach))
                  do (setf (sbit near (+ (* k width) x)) 1))
            (setf last y)))))
    near))

(defun grain-tiles (grey width height level)
  "For each tile (*TRACE-TILE*) of the picture GREY (WIDTH by HEIGHT) from
its corner, how far its blank paper strays from its mean: how many of its
pixels are blank paper, with no pixel darker than LEVEL near them
\(NEAR-INK) and not on the picture's edge, and the sum of the squares of how
far each lies from their mean, as two vectors, a tile after another along
each row; the tiles across; and the middle grey of that paper. A tile
holding less than half a tile of blank paper counts none: the paper between
the strokes of a word lies too near their blur to tell. A scanner's grain
and the paper's mottle both count, so paper a scanner's software smoothed
or a line out of focus keeps some, and paint none."
  (declare (type grey-pixels grey) (type fixnum width height level))
  (multiple-value-bind (across down) (tile-grid width height 0 0)
    (let* ((counts (make-array (* across down) :element-type 'fixnum :initial-element 0))
           (sums (make-array (* across down) :element-type 'double-float :initial-element 0d0))
           (levels (make-array 256 :element-type 'fixnum :initial-element 0))
           (near (near-ink grey width height level))
           (tile *trace-tile*) (half (floor (* tile tile) 2)))
      (declare (type simple-bit-vector near) (type fixnum tile half))
      (dotimes (ty down)
        (job-check-stop)
        (dotimes (tx across)
          (let ((count 0) (sum 0) (squares 0))
            (declare (type fixnum count sum squares))
            (loop for y of-type fixnum from (max 1 (* ty tile)) below (min (1- height) (* (1+ ty) tile))
                  do (loop for x of-type fixnum from (max 1 (* tx tile)) below (min (1- width) (* (1+ tx) tile))
                           for at of-type fixnum = (+ (* y width) x)
                           when (zerop (sbit near at))
                             do (let ((g (aref grey at)))
                                  (incf count) (incf sum g) (incf squares (* g g)) (incf (aref levels g)))))
            (when (>= count half)
              (setf (aref counts (+ (* ty across) tx)) count
                    (aref sums (+ (* ty across) tx)) (max 0d0 (- squares (/ (* sum sum) (float count 1d0)))))))))
      (values counts sums across
              (let ((total (reduce #'+ levels)) (seen 0))
                (dotimes (g 256 255)
                  (when (> (* 2 (incf seen (aref levels g))) total) (return g))))))))

(defparameter *flat-share* 0.05d0
  "The largest share of the page's grain a tile's blank paper may keep and
count as painted over (FLAT-REGIONS), each measured as the mean square of
how far the paper's pixels lie from their mean (GRAIN-TILES). See
doc/measures.org.")

(defparameter *flat-grain-least* 1d0
  "How much grain, at least, the tiles of a page must keep in the middle,
measured as for *FLAT-SHARE*, for paper painted over to be told on it
\(FLAT-REGIONS). A JPEG of middling quality rounds the grain of plain paper
away, and a page whose paper was made white has none: on such a page all
the paper is as smooth as paint.")

(defparameter *flat-tiles-least* 3
  "The fewest tiles (*TRACE-TILE*) a region of paper painted over must hold
\(FLAT-REGIONS): a box over a figure or two of body type.")

(defparameter *flat-pieces-most* 0.002d0
  "The most separate pieces of smooth paper (*FLAT-SHARE*) a page may hold
for each of its tiles of blank paper for paper painted over to be told on
it (FLAT-REGIONS); a page holding more is not judged so, and the report
says so for the record. See doc/measures.org.")

(defparameter *flat-white-paper* 246
  "The grey level from which a page's paper is so near white that a scanner
may have clipped some of it to white, flat as paint: a region whose paper
is half white or more (254 or 255) is not taken as painted over on such a
page (FLAT-REGIONS).")

(defun flat-times (rate count sum)
  "How many times less the blank paper of a region strays than the page's,
measured as mean squares (GRAIN-TILES): RATE the page's, SUM the sum of the
squares of COUNT of its pixels; at most 10,000, a hundred times less as
grey levels go."
  (if (plusp count) (/ (* rate count) (max sum (/ (* rate count) 10000))) 0d0))

(defun beside-text-p (words x0 y0 x1 y1)
  "True when the region from X0 Y0 to X1 Y1 (the last excluded) lies where
text runs, among WORDS (WORD-BOXes): a word on its left and one on its
right, each in its rows or within its own height of them and no further
across than six times that height; or a word above and one below, each
within twice its height and over the region's columns. So a smooth margin
or a gutter beside text, with words on one side only, is not taken, and a
line painted over from end to end is."
  (flet ((some-word (test)
           (some (lambda (w)
                   (and (not (word-box-faint w))
                        (funcall test w (- (word-box-y1 w) (word-box-y0 w)))))
                 words)))
    (flet ((in-rows-p (w high)
             (let ((middle (floor (+ (word-box-y0 w) (word-box-y1 w)) 2)))
               (<= (- y0 high) middle (+ y1 high))))
           (over-columns-p (w)
             (and (< (word-box-x0 w) x1) (> (word-box-x1 w) x0))))
      (or (and (some-word (lambda (w high)
                            (and (in-rows-p w high) (< (word-box-x0 w) x0)
                                 (<= (- x0 (word-box-x1 w)) (* 6 high)))))
               (some-word (lambda (w high)
                            (and (in-rows-p w high) (> (word-box-x1 w) x1)
                                 (<= (- (word-box-x0 w) x1) (* 6 high))))))
          (and (some-word (lambda (w high)
                            (and (over-columns-p w) (<= (word-box-y1 w) (+ y0 high))
                                 (<= (- y0 (word-box-y1 w)) (* 2 high)))))
               (some-word (lambda (w high)
                            (and (over-columns-p w) (>= (word-box-y0 w) (- y1 high))
                                 (<= (- (word-box-y0 w) y1) (* 2 high))))))))))

(defun flat-regions (grey width height level words)
  "The regions of the scanned picture GREY (WIDTH by HEIGHT, its ink darker
than LEVEL) whose blank paper keeps *FLAT-SHARE* or less of the grain the
middle tile of the page keeps (GRAIN-TILES): painted over in one colour, as
a white box or a brush hides words. Only on a page whose middle tile keeps
*FLAT-GRAIN-LEAST* or more; only regions of *FLAT-TILES-LEAST* tiles or
more, clear of the picture's edges, which a scanner's lid or a crop leaves
flat; not a region whose paper is half white or more on paper whiter than
*FLAT-WHITE-PAPER*; and only where text runs among WORDS (BESIDE-TEXT-P).
As TRACE-REGIONs of kind :FLAT, the smoothest first; their SCORE is how many
times less their paper strays than the page's, in mean squares
\(FLAT-TIMES). :CROWDED instead when the page's smooth paper lies in more
than *FLAT-PIECES-MOST* pieces for each tile of blank paper: it is not
judged."
  (declare (type grey-pixels grey) (type fixnum width height level))
  (multiple-value-bind (counts sums across paper) (grain-tiles grey width height level)
    (let* ((down (if (plusp across) (floor (length counts) across) 0))
           (shares (loop for k below (length counts)
                         when (plusp (aref counts k)) collect (/ (aref sums k) (aref counts k))))
           (rate (and shares (median-of shares))))
      (when (and rate (>= rate *flat-grain-least*))
        (let ((pieces (trace-regions counts sums #'flat-times across 0 0 :flat :rate rate :least (/ *flat-share*))))
          (if (> (length pieces) (* *flat-pieces-most* (length shares)))
              :crowded
              (flet ((keep (r)
                       (let ((x0 (trace-region-x0 r)) (y0 (trace-region-y0 r))
                             (x1 (trace-region-x1 r)) (y1 (trace-region-y1 r)))
                         (and (>= (trace-region-tiles r) *flat-tiles-least*)
                              (plusp x0) (plusp y0) (< x1 (* across *trace-tile*)) (< y1 (* down *trace-tile*))
                              (not (and (>= paper *flat-white-paper*)
                                        (let ((white 0) (all 0))
                                          (loop for y from y0 below y1
                                                do (loop for x from x0 below x1
                                                         for g = (aref grey (+ (* y width) x))
                                                         when (>= g level)
                                                           do (incf all) (when (>= g 254) (incf white))))
                                          (>= (* 2 white) all))))
                              (beside-text-p words x0 y0 x1 y1)))))
                (remove-if-not #'keep pieces))))))))

(defparameter *lattice-region-least* 10
  "How many standard deviations, at least, a region of a picture kept
without loss but once saved as a JPEG must stand below the page in how near
whole numbers its frequencies lie (LATTICE-TILES, LATTICE-DEVIATION) for it
to be worth a look. See doc/measures.org.")

(defparameter *requantised-steps-least* 30
  "How many steps, at least, of a JPEG's lowest frequencies a first save with
coarser steps must have left all but empty over the whole picture
\(EMPTY-STEPS) for its regions to be set beside it (REQUANTISED-TILES). A
JPEG's table is read turned when its frequencies lie nearer it so. See
doc/measures.org.")

(defparameter *requantised-region-least* 9
  "How far, at least, a region of a JPEG saved twice must stand above the
page in its share of values on the first save's empty steps (COUNT-DEVIATION)
for it to be worth a look. See doc/measures.org.")

(defparameter *trace-regions-most* 10
  "The most regions of one picture kept as falling short of its page's JPEG
traces (LOCAL-TRACES), the furthest first.")

(defun picture-jpeg-table (pdf revision number)
  "The luminance quantisation table of the picture object NUMBER of
REVISION, a JPEG, its 64 steps in the order the JPEG keeps them
\(JPEG-TABLES), read from its stream with the filters before the JPEG's
undone (STREAM-DATA); for a picture file examined as a page, that file's.
NIL when it holds none."
  (if *picture-file*
      (third (picture-file-tables *picture-file*))
      (let ((object (revision-object pdf revision number)))
        (when object
          (multiple-value-bind (data why) (stream-data pdf object)
            (and data (jpeg-filter-p why)
                 (third (multiple-value-list (jpeg-tables data)))))))))

(defun rewritten-trace (pdf revision mark page grey width height)
  "The entry (:REWRITTEN . FOUND) of a scanned picture's local traces
\(LOCAL-TRACES): the picture MARK draws on PAGE of REVISION, its pixels
GREY (WIDTH by HEIGHT), set beside the pictures its page drew before
\(PICTURE-CHANGES), or the condition comparing them failed with."
  (cons :rewritten (found-or-condition (lambda () (picture-changes pdf revision mark page grey width height)))))

(defun local-traces (pdf revision mark page grey width height colours once words level)
  "The local traces of the scanned picture MARK draws on PAGE of REVISION,
joined from strips or not, whose pixels are GREY (WIDTH by HEIGHT, in
COLOURS as PICTURE-GREY gives them), whose WORDS are WORD-BOXes and whose
ink is darker than LEVEL. As a list of three entries, each (KIND . FOUND),
each measured on its own so that one failing leaves the others standing:
- :JPEG, the regions lacking the traces of a JPEG save the rest of it
  carries (JPEG-TRACES);
- :FLAT, its regions of paper painted over (FLAT-REGIONS), or :CROWDED when
  the page's smooth paper lies all over it and it was not judged;
- :REWRITTEN, the picture set beside those its page drew before the save
  that wrote it, as PICTURE-CHANGES gives them (REWRITTEN-TRACE).
For the first two FOUND is a list of TRACE-REGIONs, the furthest first, at
most *TRACE-REGIONS-MOST*. For each, when measuring failed on what the
picture holds, it is the condition, so that the check is said not to have
finished (CHECK-LOCAL-TRACES)."
  (flet ((regions (measure)
           (let ((found (found-or-condition measure)))
             (if (listp found) (subseq found 0 (min (length found) *trace-regions-most*)) found))))
    (list (cons :jpeg (regions (lambda ()
                                 (jpeg-traces pdf revision (mark-objects mark) grey width height colours once))))
          (cons :flat (regions (lambda () (flat-regions grey width height level words))))
          (rewritten-trace pdf revision mark page grey width height))))

(defun jpeg-traces (pdf revision numbers grey width height colours once)
  "The regions of the scanned picture LOCAL-TRACES is given that lack the
traces of a JPEG save the rest of it carries, as TRACE-REGIONs, the
furthest first. A picture kept without loss but once saved as a JPEG whose
grid began at ONCE, (COLUMN ROW) (JPEG-HISTORY), is measured for regions
whose frequencies lie off whole numbers (LATTICE-TILES),
*LATTICE-REGION-LEAST* deviations or more. A JPEG whose first save left
*REQUANTISED-STEPS-LEAST* steps empty or more is measured for regions whose
values fall on them (REQUANTISED-TILES), *REQUANTISED-REGION-LEAST* or more;
strips are so only when they share one table. Others have none."
  (cond ((picture-jpeg-p pdf revision (first numbers))
         (let ((table (let ((tables (mapcar (lambda (n) (picture-jpeg-table pdf revision n))
                                            (or numbers (list nil)))))
                        (and (every (lambda (table) (equalp table (first tables))) tables) (first tables)))))
           (when (and table (= (length table) 64))
             (multiple-value-bind (counts sums across corner empty)
                 (requantised-tiles grey width height colours table)
               (when (and counts (>= empty *requantised-steps-least*))
                 (remove-if (lambda (r) (< (trace-region-score r) *requantised-region-least*))
                            (trace-regions counts sums #'count-deviation across (first corner)
                                           (second corner) :requantised)))))))
        (once
         (destructuring-bind (x0 y0) once
           (multiple-value-bind (counts sums across) (lattice-tiles grey width height colours x0 y0)
             (remove-if (lambda (r) (< (trace-region-score r) *lattice-region-least*))
                        (trace-regions counts sums #'lattice-deviation across x0 y0 :lattice)))))))

(defparameter *trace-region-words*
  '((:lattice
     ("lacks the traces of the JPEG the rest of the page was once saved as"
      "lack the traces of the JPEG the rest of the page was once saved as")
     #.(concatenate 'string "A JPEG rounds the frequencies of each block of 8 by 8 pixels to whole steps; a "
                            "page decoded from one and kept without loss keeps them near whole numbers in every "
                            "block. A region whose frequencies lie off them was made after that save: a word typed "
                            "again over healed paper, a stamp, a signature or a patch of cloned paper laid in, "
                            "however well its look, ink and grain match. A part of the page a program drew after "
                            "the save, as a scanner's own note or stamp, or filtered after it, as a scanner that "
                            "removes specks along an edge does, gives the same sign honestly.")
     "its frequencies' mean cosine ~,2f, the page's ~,2f, ~,1f standard deviations from the page"
     :piece-laid-in)
    (:requantised
     ("holds values on the steps the page's first JPEG save left empty"
      "hold values on the steps the page's first JPEG save left empty")
     #.(concatenate 'string "A JPEG saved twice, with coarser steps the first time, leaves some steps of its "
                            "frequencies all but empty in every block that went through both saves. A region "
                            "whose values fall on them as often as on any went through the last save only: laid "
                            "in between the two, as a word typed again, a stamp, a signature or cloned paper is. "
                            "A part of the page a program drew or filtered between the saves, as a scanner's or a "
                            "phone app's own note or its removing specks along an edge, gives the same sign "
                            "honestly.")
     "~,1f% of its values on those steps, the page's ~,1f%, ~,1f standard deviations from the page"
     :piece-laid-in)
    (:flat
     ("is blank paper without the grain the rest of the page's paper has"
      "are blank paper without the grain the rest of the page's paper has")
     #.(concatenate 'string "A scanner leaves grain on all the paper it reads: each pixel strays a little from its "
                            "neighbours. Paper painted over in one colour, a white box or a brush laid over words "
                            "in a picture editor, has little or none. A region a program drew after the scan, as a "
                            "scanner's own note or an office's blanking out of what may not be shown, gives the "
                            "same sign honestly; so do correction fluid, a glossy label or a flash's glare, which "
                            "clip to white, and a page whose paper was made white in parts.")
     "its paper strays ~,2f grey levels from its mean, the page's ~,2f, ~,1f times less"
     :painted-over)
    (:rewritten
     ("differs from the picture the page drew before" "differ from the picture the page drew before")
     #.(concatenate 'string "A later save that writes a page's picture again leaves the pictures it replaced in "
                            "the file. Saved again unchanged, two of them differ by what the save's rounding "
                            "makes, little on blank paper and more where ink lies; a tile far further apart "
                            "than the page's tiles of like content typically lie was changed between the saves. A "
                            "page number, a Bates number or a filing stamp burnt into the page, a blanking, a "
                            "scanning program that whitens borders and punch holes or takes specks off, and a "
                            "page that now draws another sheet of the same form change it honestly; so does "
                            "the same sheet scanned again, which is told by its grain and said for the record.")
     "~,1f times as far from that picture as tiles of like content typically lie"
     :picture-editor))
  "For each kind of TRACE-REGION: what it shows, in words, said of one region
and of several; the rule; the detail of its measure, given its own, the
page's and its score (for :REWRITTEN its score alone); and the way of
editing it tells of (*METHODS*).")

(defun trace-region-detail (mark region width height &optional more)
  "The line of REGION, a TRACE-REGION of the picture MARK draws (WIDTH by
HEIGHT), in a finding's details: its place, its measure in words
\(*TRACE-REGION-WORDS*), how many tiles it holds, and MORE, further words,
when given."
  (format nil "~a: ~?, over ~d tile~:p of ~d by ~d pixels~@[; ~a~]"
          (pixels-place mark (trace-region-x0 region) (trace-region-y0 region) (trace-region-x1 region)
                        (trace-region-y1 region) width height)
          (fourth (assoc (trace-region-kind region) *trace-region-words*))
          (let ((own (trace-region-own region)) (usual (trace-region-usual region))
                (score (trace-region-score region)))
            (case (trace-region-kind region)
              (:requantised (list (* 100 own) (* 100 usual) score))
              (:flat (list (sqrt own) (sqrt usual) (sqrt score)))
              (:rewritten (list score))
              (t (list own usual score))))
          (trace-region-tiles region) *trace-tile* *trace-tile* more))

(defun strip-table-findings (pdf revision)
  "For each scanned page of REVISION joined from strips kept as JPEGs
\(SCAN-MARKS), whose strips were not all saved with one luminance table
\(PICTURE-JPEG-TABLE), a finding worth a look naming the strips saved with
another table than most of them, the first strip's table taken of two as
common. Only the tables are read, so a page whose pixels cannot be read is
told too."
  (loop for (mark page) in (scan-marks pdf revision)
        for strips = (mark-strips mark)
        for tables = (and strips (picture-jpeg-p pdf revision (mark-object mark))
                          (mapcar (lambda (s) (picture-jpeg-table pdf revision (mark-object (first s)))) strips))
        for usual = (and tables (let ((counts (make-hash-table :test 'equalp)))
                                  (dolist (table tables) (incf (gethash table counts 0)))
                                  ;; of tables as common, the first strip's in the order of the picture's rows
                                  (let ((most (loop for count being the hash-values of counts maximize count)))
                                    (find-if (lambda (table) (= (gethash table counts) most)) tables))))
        for odd = (loop for s in strips for table in tables unless (equalp table usual) collect s)
        when odd
          collect (found :look (format nil "On page ~d, ~d of the ~d JPEG strips the scanned page is joined from ~
                                            ~:[were~;was~] saved with other tables than the rest: saved again, or ~
                                            laid in from another scan, or a scanner that sets its quality strip by ~
                                            strip."
                                       (1+ (page-index page)) (length odd) (length strips) (= (length odd) 1))
                         :rule (concatenate 'string "A scanner that keeps a page as strips saves every strip with the "
                                            "same tables of steps, the same quality. A strip saved with other tables "
                                            "than the rest went through a save of its own: a strip saved again after "
                                            "it was changed, or put in from another scan.")
                         :revision (revision-index revision) :page (1+ (page-index page))
                         :tally (list (length odd) "strip")
                         :objects (mapcar (lambda (s) (mark-object (first s))) odd)
                         :details (loop for (s row height) in odd
                                        collect (format nil "picture ~a (object ~d), rows ~d to ~d of the page joined ~
                                                             from strips: ~:[no table found~;its own table~]"
                                                        (mark-text s) (mark-object s) row (+ row height)
                                                        (picture-jpeg-table pdf revision (mark-object s))))
                         :evidence (pictures-evidence pdf revision (mapcar (lambda (s) (mark-object (first s))) odd))
                         :method :piece-laid-in)))

;;; A page's picture written again in a later save
;;;
;;; A later save that writes a page's picture again leaves the pictures it
;;; replaced in the file. Saved again unchanged, two of them differ by what
;;; the save's rounding makes: little on blank paper, more where ink lies.
;;; Edited in between, they differ far more where the edit lies. So each
;;; tile is set beside the tiles of like content on its own page, ink
;;; beside ink and paper beside paper.

(defparameter *rewritten-times* 4
  "How many times as far apart as tiles of like content typically lie a
tile of a page's picture written again in a later save must lie from a
picture the page drew before for a save to have changed it
\(PICTURE-REGIONS). See doc/measures.org.")

(defparameter *rewritten-least* 1
  "The least taken for how far apart tiles of like content of a page's
picture written again and a picture it replaced typically lie, in grey
levels (PICTURE-REGIONS): a save without loss leaves them the same, and
rounding alone moves a pixel by one.")

(defparameter *rewritten-spreads* '(2 4 8 16 32 48 64)
  "The grey levels that part the tiles of a picture by how far their pixels
stray from their mean (PICTURE-REGIONS): blank paper, its grain, the edge of
a word, light ink and heavy. A save moves ink further than paper, so a tile
is set beside tiles of its own kind.")

(defparameter *rewritten-ink-spread* 16
  "How far, at least, in grey levels, the pixels of a tile stray from their
mean for the tile to hold ink (PICTURE-REGIONS). Tiles of ink are never
taken together with tiles of paper.")

(defparameter *rewritten-alike-least* 32
  "How many tiles of one kind, at least, say how far apart tiles of that
kind typically lie (PICTURE-REGIONS); a kind holding fewer is taken together
with the kinds next to it, ink with ink and paper with paper, and where
those hold fewer too, its tiles are not judged.")

(defparameter *rewritten-reach* 5
  "How many pixels each way a save's move of a page's picture is looked for
\(PICTURE-SHIFT). A picture moved fewer is laid back over the picture it
replaced; one that lies nearest at the end of the reach was moved further,
and is not.")

(defparameter *rewritten-weak-times* 6
  "How many times as far apart as is typical of its kind a region of a
page's picture written again must lie to count however many such regions
the page holds (PICTURE-REGIONS). Regions nearer than that, just over
*REWRITTEN-TIMES*, count only where the two pictures hold no more than
*REWRITTEN-WEAK-MOST* of them. See doc/measures.org.")

(defparameter *rewritten-weak-most* 2
  "How many regions just over *REWRITTEN-TIMES* two pictures of a page may
hold for them to tell of a place (PICTURE-REGIONS). More, scattered over
the page, are what a coarse save or another exposure leaves.")

(defparameter *rewritten-grain-kept* 1/8
  "How much of the earlier picture's grain, at least, the paper of a page's
picture written again must keep for the two to be one capture of the sheet
\(PICTURE-REGIONS): by how much either grain follows the other, pixel for
pixel. A sheet scanned again has grain of its own that follows the earlier
by nothing; a coarse save's is what it made of the earlier. See
doc/measures.org.")

(defparameter *rewritten-sample* 256
  "How many tiles holding ink, at most, are laid over the earlier picture at
every shift to tell how far a save moved the page (PICTURE-SHIFT).")

(defparameter *rewritten-agree-least* 2/3
  "The least share of the sampled tiles of ink that must lie nearest the
earlier picture at one and the same shift for two pictures of a page to be
set side by side (PICTURE-REGIONS). Fewer, and their ink does not lie where
the earlier picture's does: a page scanned again, turned or drawn anew,
which tells of no place. See doc/measures.org.")

(defparameter *rewritten-pixels-most* 100000000
  "How many pixels of earlier pictures, at most, are read to set a page's
picture written again beside those it replaced (PICTURES-BEFORE): the
latest of them and the first are read first.")

(defun pictures-before (pdf revision mark page width height)
  "The scanned pictures PAGE drew in the saves before the one that wrote the
picture MARK draws in REVISION (WIDTH by HEIGHT pixels), each (MARK REVISION
BY-PLACE), the latest first: each picture once, however many saves kept it.
The page is followed by its object's number, so that a page put in or moved
by a save is not taken for another. Where an earlier save holds no such
page, but at the page's place one that the later save no longer has, that
one is taken, BY-PLACE true: a page taken out and put in again by one save.
The list ends where neither is found, or the page drew no scanned picture
\(SCAN-PICTURE-P) or more than one. Where reading them all would take more
than *REWRITTEN-PIXELS-MOST* pixels, the latest and the first are kept and
those between left out. NIL for a picture written in the first save or
joined from strips. Each step reads one page of an earlier revision."
  (let ((written (and (null (mark-strips mark)) (written-in pdf revision (mark-object mark)))) (out '()))
    (when written
      (loop with r = (1- (revision-index written))
            with number = (page-number page) and index = (page-index page)
            with later = (mapcar #'page-number (pages-of pdf revision))
            while (>= r 0)
            do (let* ((before (aref (pdf-revisions pdf) r))
                      (pages (pages-of pdf before))
                      (same (find number pages :key #'page-number))
                      (old (or same
                               (let ((there (nth index pages)))
                                 (and there (not (member (page-number there) later)) there))))
                      (scans (and old (loop for m across (marks-of pdf before old)
                                            when (scan-picture-p old m) collect m)))
                      (wrote (and scans (null (rest scans)) (written-in pdf before (mark-object (first scans))))))
                 (unless wrote (return))
                 (push (list (first scans) before (not same)) out)
                 (setf r (1- (revision-index wrote)) number (page-number old) index (page-index old)
                       later (mapcar #'page-number pages)))))
    (let ((out (nreverse out)) (most (max 2 (floor *rewritten-pixels-most* (max 1 (* width height))))))
      (if (> (length out) most)
          (append (subseq out 0 (1- most)) (last out))
          out))))

(defun picture-shift (grey was width spreads across)
  "By how many pixels across and down the picture GREY lies moved against
WAS, a picture of its size (WIDTH across), whose tiles' pixels stray by
SPREADS, ACROSS tiles to a row (TILES-APART): as three values, the shift
across, the shift down, and the share of the tiles sampled that lie nearest
at that shift. Up to *REWRITTEN-SAMPLE* tiles holding ink
\(*REWRITTEN-INK-SPREAD*), spread over the page and none at its edge, are
laid over GREY at every shift of *REWRITTEN-REACH* pixels or fewer each way;
the shift is the one at which they lie nearest taken together, the lesser
shift of two as near. A tile lies nearest at that shift when it lies there
within a quarter of its own least distance: a tile of a rule lies as near at
every shift along the rule, give or take what a save's rounding makes, and
so agrees with the page's. NIL when fewer than *REWRITTEN-ALIKE-LEAST* tiles
hold ink."
  (declare (type grey-pixels grey was) (type fixnum width across))
  (let* ((tile *trace-tile*) (reach *rewritten-reach*) (side (1+ (* 2 reach)))
         (down (floor (length spreads) (max 1 across)))
         (inked (loop for k below (length spreads)
                      when (and (>= (aref spreads k) *rewritten-ink-spread*)
                                (< 0 (mod k across) (1- across)) (< 0 (floor k across) (1- down)))
                        collect k)))
    (declare (type fixnum tile reach side down))
    (when (>= (length inked) *rewritten-alike-least*)
      (let* ((step (max 1 (floor (length inked) *rewritten-sample*)))
             (sampled (loop for k in inked by (lambda (rest) (nthcdr step rest))
                            repeat *rewritten-sample* collect k))
             (apart (make-array (* (length sampled) side side) :element-type 'fixnum :initial-element 0))
             (totals (make-array (* side side) :initial-element 0)))
        (loop for k in sampled for i from 0
              do (let ((x0 (* tile (mod k across))) (y0 (* tile (floor k across))))
                   (declare (type fixnum x0 y0))
                   (dotimes (j (* side side))
                     (let ((dx (- (mod j side) reach)) (dy (- (floor j side) reach)) (sum 0))
                       (declare (type fixnum dx dy sum))
                       (loop for y from y0 below (+ y0 tile)
                             do (loop for x from x0 below (+ x0 tile)
                                      do (let ((d (- (aref grey (+ (* (+ y dy) width) x dx))
                                                     (aref was (+ (* y width) x)))))
                                           (incf sum (* d d)))))
                       (setf (aref apart (+ (* i side side) j)) sum)
                       (incf (svref totals j) sum)))))
        (flet ((far (j) (+ (abs (- (mod j side) reach)) (abs (- (floor j side) reach)))))
          (let ((best 0))
            (dotimes (j (* side side))
              (when (or (< (svref totals j) (svref totals best))
                        (and (= (svref totals j) (svref totals best)) (< (far j) (far best))))
                (setf best j)))
            (values (- (mod best side) reach) (- (floor best side) reach)
                    (/ (loop for i below (length sampled)
                             count (<= (* 4 (aref apart (+ (* i side side) best)))
                                       (* 5 (loop for j below (* side side)
                                                  minimize (aref apart (+ (* i side side) j))))))
                       (length sampled)))))))))

(defun tiles-apart (grey was width height dx dy)
  "For each tile (*TRACE-TILE*) of WAS, a picture WIDTH by HEIGHT, set beside
GREY, a picture of its size laid DX pixels across and DY down from it, as
five values. Three are vectors of double-floats: the sum of the squared
differences of their pixels; how far GREY's pixels stray there from their
mean, the root of their mean squared difference from it; and how far WAS's
do. The fourth is how many tiles lie across (TILE-GRID). The fifth, a
vector of double-floats, is how the two stray together there: the mean of
the products of how far each pixel of the two lies from its tile's mean. A
pixel GREY does not hold there counts as the same. One pass over the pixels
of both."
  (declare (type grey-pixels grey was) (type fixnum width height dx dy))
  (multiple-value-bind (across down) (tile-grid width height 0 0)
    (let* ((tile *trace-tile*) (area (* tile tile)) (n (* across down))
           (apart (make-array n :element-type 'double-float :initial-element 0d0))
           (spreads (make-array n :element-type 'double-float :initial-element 0d0))
           (was-spreads (make-array n :element-type 'double-float :initial-element 0d0))
           (together (make-array n :element-type 'double-float :initial-element 0d0)))
      (declare (type fixnum tile area across down n))
      (flet ((spread (total squares)
               (sqrt (/ (max 0 (- (* area squares) (* total total))) (float (* area area) 1d0)))))
        (dotimes (ty down)
          (job-check-stop)
          (dotimes (tx across)
            (let* ((x0 (* tx tile)) (y0 (* ty tile)) (sum 0) (total 0) (squares 0) (was-total 0) (was-squares 0)
                   (products 0)
                   ;; the whole tile lies within GREY once moved: no pixel of it need be asked
                   (inside (and (<= 0 (+ x0 dx)) (<= (+ x0 dx tile) width)
                                (<= 0 (+ y0 dy)) (<= (+ y0 dy tile) height))))
              (declare (type fixnum x0 y0 sum total squares was-total was-squares products))
              (loop for y of-type fixnum from y0 below (+ y0 tile)
                    do (loop for x of-type fixnum from x0 below (+ x0 tile)
                             do (let* ((old (aref was (+ (* y width) x)))
                                       (new (if (or inside (and (< -1 (+ x dx) width) (< -1 (+ y dy) height)))
                                                (aref grey (+ (* (+ y dy) width) x dx))
                                                old))
                                       (d (- new old)))
                                  (declare (type fixnum old new d))
                                  (incf sum (* d d)) (incf total new) (incf squares (* new new))
                                  (incf was-total old) (incf was-squares (* old old)) (incf products (* old new)))))
              (let ((k (+ (* ty across) tx)))
                (setf (aref apart k) (float sum 1d0)
                      (aref spreads k) (spread total squares)
                      (aref was-spreads k) (spread was-total was-squares)
                      (aref together k) (/ (- (* area products) (* total was-total)) (float (* area area) 1d0))))))))
      (values apart spreads was-spreads across together))))

(defun picture-regions (grey was width height)
  "The regions in which GREY, a page's picture written again (WIDTH by
HEIGHT), lies further from WAS, a picture of the same size the page drew
before, than a save's rounding takes it: TRACE-REGIONs of kind :REWRITTEN,
the furthest first. GREY is first laid back over WAS where a save moved it
\(PICTURE-SHIFT). The tiles (TILES-APART) are parted into kinds by how far
the pixels stray in them, in whichever of the two they stray further
\(*REWRITTEN-SPREADS*). How far apart the tiles of a kind typically lie is
the distance nine tenths of its steady tiles lie nearer than, those within
a step of that kind in both pictures, *REWRITTEN-LEAST* at least, so that
tiles a save turned from paper into ink or back do not say what is typical
of ink; a kind of fewer than *REWRITTEN-ALIKE-LEAST* such tiles is taken
together with the kinds next to it, ink (*REWRITTEN-INK-SPREAD*) with ink
and paper with paper, and is not judged where those hold fewer too. A tile
*REWRITTEN-TIMES* as far apart as is typical of its kind, or more, is
changed, and changed tiles are joined (TRACE-REGIONS). A region's SCORE is
how many times as far apart as typical its tiles lie, OWN the mean square
of that, USUAL 1. Regions nearer than *REWRITTEN-WEAK-TIMES* are left out
where there are more than *REWRITTEN-WEAK-MOST* of them, those of one tile
and the wider ones counted apart. Six values: the regions; true for two
pictures that cannot be set side by side, with no region, where the shift
lies at the end of its reach or fewer than *REWRITTEN-AGREE-LEAST* of the
tiles sampled lie nearest at it; the shift taken, (ACROSS DOWN); how many
tiles of ink were not judged; true for another capture of the sheet, scanned
again; and the regions left out. Another capture is one whose ink was
moved by the save (a shift other than none), a second scan never lying
where the first did, and whose grain is its own: over
*REWRITTEN-ALIKE-LEAST* tiles of bare paper or more (straying
*REWRITTEN-LEAST* or more and no further than half again the middle of the
page's tiles under half *REWRITTEN-INK-SPREAD*, and half of those tiles or
more), neither grain keeps *REWRITTEN-GRAIN-KEPT* of the other, and the
later is no fainter than half the earlier. Grain alone is in an editor's
hands: with the ink where it was, the regions stay. One pass over the
pixels of both, a second where the picture was moved, then a step for each
tile."
  (multiple-value-bind (apart moved spreads across together) (tiles-apart grey was width height 0 0)
    (multiple-value-bind (dx dy share) (picture-shift grey was width spreads across)
      (if (and dx (or (= (max (abs dx) (abs dy)) *rewritten-reach*)
                      (and share (< share *rewritten-agree-least*))))
          (values '() t)
          (progn
            ;; a picture the save moved is set beside the earlier one again where it lies
            (when (and dx (not (and (zerop dx) (zerop dy))))
              (multiple-value-setq (apart moved spreads across together)
                (tiles-apart grey was width height dx dy)))
            (let* ((n (length apart)) (area (* *trace-tile* *trace-tile*)) (edges *rewritten-spreads*)
                   (kinds (1+ (length edges))) (members (make-array kinds :initial-element '()))
                   (steady (make-array kinds :initial-element '()))
                   (ink (or (position-if (lambda (edge) (< *rewritten-ink-spread* edge)) edges) (length edges)))
                   (unjudged 0))
              (flet ((weak-p (region) (< (trace-region-score region) *rewritten-weak-times*))
                     (kind-of (spread) (or (position-if (lambda (edge) (< spread edge)) edges) (length edges)))
                     (typical (kind)
                       ;; how far apart the steady tiles of KIND typically lie, the kinds next to it on its side
                       ;; of ink and paper taken in until enough tiles are held; NIL when they never are
                       (let* ((floor (if (>= kind ink) ink 0)) (top (if (>= kind ink) (1- kinds) (1- ink)))
                              (low kind) (high kind) (count (length (svref steady kind))))
                         (loop while (and (< count *rewritten-alike-least*) (or (> low floor) (< high top)))
                               do (when (> low floor)
                                    (decf low)
                                    (incf count (length (svref steady low))))
                                  (when (and (< count *rewritten-alike-least*) (< high top))
                                    (incf high)
                                    (incf count (length (svref steady high)))))
                         (when (>= count *rewritten-alike-least*)
                           (let ((values (make-array count :element-type 'double-float)) (i 0))
                             (loop for j from low to high
                                   do (dolist (k (svref steady j)) (setf (aref values i) (aref apart k)) (incf i)))
                             (max *rewritten-least*
                                  (sqrt (/ (nth-least values count (floor (* 9 count) 10)) area))))))))
                ;; a tile is judged by the kind of the picture in which its pixels stray further; what is
                ;; typical of a kind is told by the tiles that stayed within a step of their kind
                (dotimes (k n)
                  (let* ((was-kind (kind-of (aref spreads k))) (now-kind (kind-of (aref moved k)))
                         (kind (max was-kind now-kind)))
                    (push k (svref members kind))
                    (when (<= (abs (- was-kind now-kind)) 1) (push k (svref steady kind)))))
                ;; each tile's distance in units of what is typical of its kind, every kind's typical worked
                ;; out before any distance is rescaled; a kind not judged lies nowhere
                (loop for kind below kinds
                      for typical in (loop for kind below kinds collect (and (svref members kind) (typical kind)))
                      do (when (and (null typical) (>= kind ink)) (incf unjudged (length (svref members kind))))
                         (dolist (k (svref members kind))
                           (setf (aref apart k) (if typical (/ (aref apart k) (* typical typical)) 0d0))))
                (let* ((regions (trace-regions (make-array n :element-type 'fixnum :initial-element area) apart
                                               (lambda (rate count sum)
                                                 (declare (ignore rate))
                                                 (float (sqrt (/ sum count)) 1d0))
                                               across 0 0 :rewritten :rate 1d0 :least *rewritten-times*))
                       ;; regions just over the bar: lone tiles and wider regions are counted apart, so that a
                       ;; few lone tiles do not take the wider ones with them
                       (lone (count-if (lambda (r) (and (weak-p r) (= (trace-region-tiles r) 1))) regions))
                       (wider (count-if (lambda (r) (and (weak-p r) (> (trace-region-tiles r) 1))) regions))
                       (kept (remove-if (lambda (r)
                                          (and (weak-p r)
                                               (> (if (= (trace-region-tiles r) 1) lone wider) *rewritten-weak-most*)))
                                        regions)))
                  (values kept nil (list (or dx 0) (or dy 0)) unjudged
                          ;; another capture: over the tiles of bare paper, straying no further than half
                          ;; again the middle of the page's grainy tiles, the later grain follows the earlier by
                          ;; next to nothing and is no fainter than half of it
                          (let* ((under (loop for k below n
                                              when (< (aref spreads k) (/ *rewritten-ink-spread* 2))
                                                collect (aref spreads k)))
                                 (most (and under (* 3/2 (median-of under))))
                                 (paper 0) (old 0d0) (new 0d0) (both 0d0))
                            (when most
                              (dotimes (k n)
                                (when (<= *rewritten-least* (aref spreads k) most)
                                  (incf paper)
                                  (incf old (expt (aref spreads k) 2)) (incf new (expt (aref moved k) 2))
                                  (incf both (aref together k)))))
                            ;; the ink was moved, the page's paper is grainy as a whole, and neither grain
                            ;; follows the other
                            (and dx (not (and (zerop dx) (zerop dy)))
                                 (>= paper *rewritten-alike-least*) (>= (* 2 paper) (length under))
                                 (< (abs both) (* *rewritten-grain-kept* old))
                                 (< (abs both) (* *rewritten-grain-kept* new))
                                 (>= (* 4 new) old)))
                          (remove-if (lambda (r) (member r kept :test #'eq)) regions))))))))))

(defun fitted-greys (colours grey width height)
  "The picture in COLOURS, (OCTETS . CHANNELS) as PICTURE-GREY gives them
\(WIDTH by HEIGHT), as the grey levels a later save made of it: the mix of
its red, green and blue, and a level added, that lies nearest GREY, the
later picture of its size, by least squares over every fourth pixel of
every fourth row. A page in colours written again in greys is so set
beside the greys its own colours give by the later save's rule, whichever
it was: one channel, their mean, a weighted sum. NIL where no mix can be
told (a picture of one colour throughout)."
  (declare (type grey-pixels grey) (type fixnum width height))
  (destructuring-bind (octets . channels) colours
    (declare (type grey-pixels octets) (type fixnum channels))
    (let ((sums (make-array '(4 5) :element-type 'double-float :initial-element 0d0))
          (row (make-array 5 :element-type 'double-float :initial-element 1d0)))
      ;; the normal equations of red, green, blue and one against the later grey
      (loop for y from 0 below height by 4
            do (loop for x from 0 below width by 4
                     do (let ((at (* channels (+ (* y width) x))))
                          (dotimes (c 3) (setf (aref row c) (float (aref octets (+ at c)) 1d0)))
                          (setf (aref row 4) (float (aref grey (+ (* y width) x)) 1d0))
                          (dotimes (i 4) (dotimes (j 5) (incf (aref sums i j) (* (aref row i) (aref row j))))))))
      ;; solved by elimination, the largest left first; a pivot next to nothing beside the sums tells no mix
      (dotimes (i 4)
        (let ((pivot (loop with best = i for k from i below 4
                           when (> (abs (aref sums k i)) (abs (aref sums best i))) do (setf best k)
                           finally (return best))))
          (when (< (abs (aref sums pivot i)) (* 1d-9 (max 1d0 (aref sums 3 3) (aref sums 0 0))))
            (return-from fitted-greys nil))
          (dotimes (j 5) (rotatef (aref sums i j) (aref sums pivot j)))
          (dotimes (k 4)
            (unless (= k i)
              (let ((factor (/ (aref sums k i) (aref sums i i))))
                (dotimes (j 5) (decf (aref sums k j) (* factor (aref sums i j)))))))))
      ;; the mix in whole numbers, 65,536 to one, so that each pixel takes three multiplications and a shift
      (let ((out (make-array (* width height) :element-type '(unsigned-byte 8))))
        (destructuring-bind (red green blue level)
            (loop for i below 4 collect (round (* 65536 (/ (aref sums i 4) (aref sums i i)))))
          (declare (type fixnum red green blue level))
          (dotimes (k (* width height) out)
            (let ((at (* channels k)))
              (declare (type fixnum at))
              (setf (aref out k)
                    (max 0 (min 255 (ash (+ (* red (aref octets at)) (* green (aref octets (+ at 1)))
                                            (* blue (aref octets (+ at 2))) level 32768)
                                         -16)))))))))))

(defun picture-changes (pdf revision mark page grey width height)
  "The picture MARK draws on PAGE of REVISION, its pixels GREY (WIDTH by
HEIGHT), set beside each picture the page drew before the save that wrote
it (PICTURES-BEFORE): a list of (BEFORE OLD OUTCOME DATA SHIFT UNJUDGED
BY-PLACE CAPTURE WEAK), the latest first, BEFORE the earlier revision and
OLD its picture's mark, BY-PLACE true where the page was taken by its place,
CAPTURE true where the two are two captures of the sheet and WEAK the
regions just over the bar left out (PICTURE-REGIONS).
OUTCOME is :REGIONS, DATA the regions the saves between changed
\(PICTURE-REGIONS), none for two alike, SHIFT how far the picture was laid
back, (ACROSS DOWN), and UNJUDGED how many tiles of ink were too few to
judge; :ANOTHER for another picture of the page; :SIZE, DATA the earlier
picture's (WIDTH HEIGHT), for one of another size, told from its
dictionary before it is read where that says so; :UNREAD, DATA why in
words, for one that cannot be read. An earlier picture in colours is taken
through the mix of its colours nearest the later greys (FITTED-GREYS). NIL
when the page drew no picture before."
  (loop for (old before by-place) in (pictures-before pdf revision mark page width height)
        collect (let ((said (list (pdf-get (mark-dict old) "/Width") (pdf-get (mark-dict old) "/Height"))))
                  (if (and (every #'integerp said) (not (equal said (list width height))))
                      (list before old :size said nil nil by-place)
                      (multiple-value-bind (was was-width was-height colours) (mark-grey pdf before old)
                        (cond ((null was) (list before old :unread was-width nil nil by-place))
                              ((not (and (eql was-width width) (eql was-height height)))
                               (list before old :size (list was-width was-height) nil nil by-place))
                              (t (multiple-value-bind (regions another shift unjudged capture weak)
                                     (picture-regions grey (or (and colours (fitted-greys colours grey width height))
                                                               was)
                                                      width height)
                                   (if another
                                       (list before old :another nil nil nil by-place)
                                       (list before old :regions regions shift unjudged by-place capture
                                             weak))))))))))

(defun rewritten-at-p (scans glyph)
  "True when the character GLYPH lies at a region a later save changed
\(PICTURE-CHANGES) of its picture among SCANS, SCAN-PICTUREs, the regions
by which two captures of a sheet differ left out."
  (some (lambda (scan)
          (and (eql (glyph-page glyph) (page-index (scan-picture-page scan)))
               (eql (glyph-picture glyph) (mark-object (scan-picture-mark scan)))
               (let ((compared (cdr (assoc :rewritten (scan-picture-traces scan)))))
                 (and (listp compared)
                      (loop for (nil nil outcome regions nil nil nil capture) in compared
                            thereis (and (eq outcome :regions) (not capture)
                                         (some (lambda (region)
                                                 (box-at-region-p region (glyph-x0 glyph) (glyph-y0 glyph)
                                                                  (glyph-x1 glyph) (glyph-y1 glyph)))
                                               regions)))))))
        scans))

(defun rewritten-findings (pdf revision scan compared)
  "The findings of SCAN, a scanned page of REVISION whose picture a later
save wrote again, COMPARED with the pictures the page drew before as
PICTURE-CHANGES gives it. Worth a look, the regions the saves changed, each
once, against the latest picture it differs from, all counted and the
furthest *TRACE-REGIONS-MOST* listed, with both pictures in the evidence.
For the record, each earlier picture it could not be set beside, and why,
each beside which its ink was too little to judge, and each that is another
capture of the sheet, scanned again, with the regions by which the two
captures differ: what one scan holds and the other lacks is no edit."
  (let* ((m (scan-picture-mark scan)) (page (1+ (page-index (scan-picture-page scan))))
         (width (scan-picture-width scan)) (height (scan-picture-height scan))
         (written (written-in pdf revision (mark-object m)))
         (named (format nil "On page ~d, ~a, written again in ~a," page (scan-named m) (revision-name written)))
         (rule (third (assoc :rewritten *trace-region-words*)))
         (kept '()) (out '()))
    (loop for (before old outcome data shift unjudged by-place capture weak) in compared
          for earlier = (format nil "the picture ~a drew~:[~; on the page then at its place, taken out by the ~
                                     later save~] (object ~d)"
                                (revision-name before) by-place (mark-object old))
          do (flet ((record (words &optional details)
                      (push (found :record (format nil "~a ~a" named words)
                                   :rule rule :revision (revision-index written) :page page
                                   :objects (list (mark-object m) (mark-object old))
                                   :details details
                                   :evidence (append (pictures-evidence pdf revision (list (mark-object m)))
                                                     (object-evidence pdf before (mark-object old))))
                            out)))
               (when (and (eq outcome :regions) capture)
                 ;; two captures: what they differ by is told, for the record, and is not named as an edit
                 (record (format nil "is another capture than ~a, as the same sheet scanned again, another sheet of ~
                                      its form or a picture that no longer reads whole is: its ink lies moved and the ~
                                      paper's grain is its own in each. ~[Beyond that the two differ nowhere~:;They ~
                                      differ in ~:*~d region~:p beyond that, as a speck, the shadow of a fold or of ~
                                      the sheet's edge, or a mark made between the scans leaves; an edit moved and ~
                                      given new grain reads the same~]: for the record."
                                 earlier (length data))
                         (loop for r in (subseq data 0 (min (length data) *trace-regions-most*))
                               collect (trace-region-detail m r width height (format nil "beside ~a" earlier))))
                 (setf data '()))
               (ecase outcome
                 ;; a region already told against a later picture is the same change seen again
                 (:regions
                  (dolist (r data)
                    (unless (some (lambda (entry)
                                    (box-at-region-p (car entry) (trace-region-x0 r) (trace-region-y0 r)
                                                     (trace-region-x1 r) (trace-region-y1 r)))
                                  kept)
                      (push (list r (if (equal shift '(0 0))
                                        earlier
                                        (format nil "~a, laid back ~{~d across and ~d down~}" earlier shift)))
                            kept)))
                  (when weak
                    (record (format nil "holds ~d region~:p only just over what is typical of ~:[its~;their~] kind, ~
                                         scattered over it beside ~a, as a coarse save or another exposure leaves; ~
                                         marks laid on by hand read the same: not named, for the record."
                                    (length weak) (rest weak) earlier)
                            (loop for r in (subseq weak 0 (min (length weak) *trace-regions-most*))
                                  collect (trace-region-detail m r width height (format nil "beside ~a" earlier)))))
                  (when (plusp unjudged)
                    (record (format nil "holds ~d tile~:p of ink, too few to tell what a save moved there: its ink ~
                                         was not set beside ~a, its paper was."
                                    unjudged earlier))))
                 (:another (record (format nil "was not set beside ~a: its ink does not lie where that one's does, ~
                                                as a page scanned again, moved far, turned or drawn anew does, or ~
                                                a picture that no longer reads whole, and the two tell of no place."
                                           earlier)))
                 (:size (record (format nil "was not set beside ~a: that one is ~{~a by ~a~} pixels, this one ~d by ~d."
                                        earlier data width height)))
                 (:unread (record (format nil "was not set beside ~a: that one ~a." earlier data))))))
    (when kept
      (let* ((kept (sort kept #'> :key (lambda (entry) (trace-region-score (first entry)))))
             (listed (subseq kept 0 (min (length kept) *trace-regions-most*)))
             (olds (loop for (before old outcome) in compared when (eq outcome :regions) collect (list before old))))
        (push (found :look
                     (format nil "~a differs from the picture~p the page drew before in ~d region~:p~@[, the ~d ~
                                  furthest apart listed~]: changed between the saves there, as an edit made in a ~
                                  picture editor and saved over the page changes it."
                             named (length (remove-duplicates (mapcar #'second listed) :test #'string=))
                             (length kept) (and (rest (nthcdr (1- (length listed)) kept)) (length listed)))
                     :rule rule :revision (revision-index written) :page page
                     :objects (cons (mark-object m) (mapcar (lambda (o) (mark-object (second o))) olds))
                     :tally (list (length kept) "region")
                     :details (loop for (r beside) in listed
                                    collect (trace-region-detail m r width height (format nil "beside ~a" beside)))
                     :evidence (append (pictures-evidence pdf revision (list (mark-object m)))
                                       (loop for (before old) in olds
                                             append (object-evidence pdf before (mark-object old))))
                     :method (fifth (assoc :rewritten *trace-region-words*)) :kind :picture-rewritten)
              out)))
    out))

(defparameter *trace-backing-reach* 12
  "How many pixels from a region whose traces of a JPEG save fall short
another sign may lie and still stand at it (TRACE-BACKING): the regions are
told in tiles of 16 pixels, and a character at the edge of one may have
most of its ink in the next.")

(defun box-at-region-p (region x0 y0 x1 y1)
  "True when the box X0 Y0 X1 Y1 lies within *TRACE-BACKING-REACH* pixels of
REGION, a TRACE-REGION of its picture."
  (let ((reach *trace-backing-reach*))
    (and (< x0 (+ (trace-region-x1 region) reach)) (< (trace-region-x0 region) (+ x1 reach))
         (< y0 (+ (trace-region-y1 region) reach)) (< (trace-region-y0 region) (+ y1 reach)))))

(defun trace-backing (region regions scan copies)
  "What else tells that REGION was laid in, one of the REGIONS of SCAN whose
traces of a JPEG save fall short of the page's: :COPY when a character at
it is one of a group of COPIES (COPIED-GLYPHS) with another character of
SCAN's picture away from every one of REGIONS and off REGION's rows, both
with grain of their own, as a figure copied from the scanned text to
another place has its source; :CHARACTER when a word at it holds a
character off its line no further than a pasted one lies
\(NEAR-CHARACTER-WAY-P); else NIL. A stamp, a page
number or a fax header that software drew on the page after it was saved
lacks the traces too, and repeats its figures alike: but its twins stand
in the stamp, within the regions or on their rows, and its characters
stand on one line as they were drawn. Copies laid on the pages by
software, stamps, light inks, prints a page's steps make alike, and strokes
told a copy only by a region a later save changed (NEAREST-COPY-P) are no
backing."
  (let ((page (page-index (scan-picture-page scan))) (picture (mark-object (scan-picture-mark scan))))
    (flet ((here-p (g) (and (eql (glyph-page g) page) (eql (glyph-picture g) picture) (not (glyph-bare g))))
           (at-p (g r) (box-at-region-p r (glyph-x0 g) (glyph-y0 g) (glyph-x1 g) (glyph-y1 g))))
      (cond ((loop for (group nil nil nil nil why laid) in copies
                   thereis (and (not laid)
                                (not (member why '(:stamp :light :faint :stepped :flat :uneven :rewritten
                                                   :doubled :near :many)))
                                (some (lambda (g) (and (here-p g) (at-p g region))) group)
                                (some (lambda (g)
                                        (and (here-p g)
                                             (notany (lambda (r) (at-p g r)) regions)
                                             (or (<= (+ (glyph-y1 g) *trace-backing-reach*) (trace-region-y0 region))
                                                 (>= (glyph-y0 g) (+ (trace-region-y1 region) *trace-backing-reach*)))))
                                      group)))
             :copy)
            ((some (lambda (odd)
                     (let ((word (car odd)))
                       (and (find-if #'near-character-way-p (cdr odd))
                            (box-at-region-p region (word-box-x0 word) (word-box-y0 word)
                                             (word-box-x1 word) (word-box-y1 word)))))
                   (scan-picture-odd scan))
             :character)))))

(defparameter *trace-backing-words*
  '((:copy . "a character at it is a copy of one elsewhere on the page")
    (:character . "a word at it holds a character off its line"))
  "What backs a region whose traces of a JPEG save fall short (TRACE-BACKING),
in words.")

(defparameter *trace-backed-rule*
  (concatenate 'string " Here another sign stands at the same place: a character there is nearer a character "
               "elsewhere on the page than prints of one character are, its twin away from every such region and off "
               "its rows, both with the grain of the scan, as a figure copied from the scanned text has its source; or "
               "a word there holds a character a few pixels off its line, as a pasted one lies. A stamp, a page "
               "number or a fax header drawn by software repeats its figures within itself and sets them on one line, "
               "and drew neither on the honest pages stamped so that were measured. Two measures apart from each other "
               "agree on the place: a strong sign.")
  "What the rule of a region's finding says more when another sign backs it
\(TRACE-BACKING).")

(defun regions-objects (mark regions)
  "The object numbers of the pictures holding REGIONS, TRACE-REGIONs of the
picture MARK draws (OBJECTS-AT)."
  (objects-at mark (mapcar (lambda (r) (cons (trace-region-y0 r) (trace-region-y1 r))) regions)))

(defun check-local-traces (pdf revision)
  "Regions of the scanned pages lacking the traces of a JPEG save the rest of
their page carries, or painted over (LOCAL-TRACES), worth a look, one finding
for each page and kind, the regions named with their measures; a strong sign, in
a finding of their own, the regions lacking a save's traces that a copied
character or a character off its line backs (TRACE-BACKING); for a page whose
measuring of either failed, that it could not finish; and, for the record, a
page whose smooth paper lies all over it, not judged for paint. With them, the
regions a later save changed in a page's picture written again, and what it
could not be set beside (REWRITTEN-FINDINGS): never strong, and backing nothing.
Before them, the strips of a page joined from JPEG strips saved with other
tables than the rest (STRIP-TABLE-FINDINGS)."
  (let ((out (reverse (strip-table-findings pdf revision))) (reading (scans-read pdf revision)))
    (dolist (scan (remove-if #'scan-picture-twin (scan-reading-scans reading)) (nreverse out))
      (let ((page (1+ (page-index (scan-picture-page scan)))) (traces '()))
        (loop for (kind . result) in (scan-picture-traces scan)
              do (cond ((typep result 'condition)
                        (push (unfinished (format nil (ecase kind
                                                        (:flat "the paper's grain of page ~d")
                                                        (:jpeg "the JPEG traces of page ~d")
                                                        (:rewritten "the picture of page ~d beside those it replaced"))
                                                  page)
                                          result)
                              out))
                       ((eq kind :rewritten)
                        (dolist (finding (rewritten-findings pdf revision scan result)) (push finding out)))
                       ((eq result :crowded)
                        (push (found :record (format nil "Page ~d was not judged for paper painted over: its smooth ~
                                                          paper lies in many pieces all over it, as a JPEG whose ~
                                                          steps rounded the paper's grain away leaves it."
                                                     page)
                                     :rule (concatenate 'string "Paper painted over in one colour keeps less of "
                                                        "the scanner's grain than the paper about it; where smooth "
                                                        "paper lies in pieces all over a page, as a JPEG's rounding "
                                                        "leaves it, no piece stands out, and the page is not judged.")
                                     :revision (revision-index revision) :page page)
                              out))
                       (t (setf traces (append traces result)))))
        (let ((m (scan-picture-mark scan)) (width (scan-picture-width scan)) (height (scan-picture-height scan)))
          (dolist (kind '(:lattice :requantised :flat))
            (let* ((regions (remove kind traces :key #'trace-region-kind :test-not #'eq))
                   (lacking (remove :flat traces :key #'trace-region-kind))
                   (backing (mapcar (lambda (r)
                                      (and (not (eq kind :flat))
                                           (trace-backing r lacking scan (scan-reading-copies reading))))
                                    regions)))
              (dolist (strength '(:strong :look))
                (let ((regions (loop for r in regions for b in backing
                                     when (eq (and b t) (eq strength :strong)) collect (cons r b))))
                  (when regions
                    (destructuring-bind ((shows show) rule detail method) (rest (assoc kind *trace-region-words*))
                      (declare (ignore detail))
                      (flet ((at (r)
                               (pixels-place m (trace-region-x0 r) (trace-region-y0 r) (trace-region-x1 r)
                                             (trace-region-y1 r) width height)))
                        (let ((first (car (first regions))) (only (mapcar #'car regions)))
                          (push (found strength
                                       (format nil "~a~:[~;, and another sign stands at the same place~:*~p~]."
                                               (if (rest regions)
                                                   (format nil "~d regions of page ~d, in ~a, ~a" (length regions) page
                                                           (scan-named m) show)
                                                   (format nil "A region of page ~d, about ~d by ~d pixels ~a, ~
                                                                in ~a, ~a"
                                                           page (- (trace-region-x1 first) (trace-region-x0 first))
                                                           (- (trace-region-y1 first) (trace-region-y0 first))
                                                           (let ((place (at first)))
                                                             (string-right-trim " " (subseq place 0
                                                                                            (position #\( place))))
                                                           (scan-named m :short t) shows))
                                               (and (eq strength :strong) (length regions)))
                                       :rule (if (eq strength :strong)
                                                 (concatenate 'string rule *trace-backed-rule*)
                                                 rule)
                                       :revision (revision-index revision) :page page :objects (regions-objects m only)
                                       :tally (list (length regions) "region")
                                       :details (loop for (r . b) in regions
                                                      collect (trace-region-detail
                                                               m r width height (cdr (assoc b *trace-backing-words*))))
                                       :evidence (pictures-evidence pdf revision (regions-objects m only))
                                       :method method)
                                out))))))))))))))
