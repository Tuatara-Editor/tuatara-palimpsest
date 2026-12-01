;;;; turned.lisp --- A signature, a stamp or a seal copied at another size or turned.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A mark copied and then made larger or smaller, or turned, is no longer
;;;; the same pixel for pixel as its source, but it keeps the grain of the
;;;; paper it was lifted with. Each mark's ink is summed up by how it lies
;;;; about its middle, in a way a turn and a change of size leave alone; only
;;;; the marks nearest one another so are fitted, the larger laid over the
;;;; smaller at the size and turn that suit them best, and only a pair whose
;;;; shapes then fit is asked whether its grain is shared. One sheet in the
;;;; file twice is told apart from a copy by the rest of its page.

(in-package #:palimpsest)

;;; How a mark's ink lies about its middle

(defparameter *form-rings* 6
  "How many rings about its middle the ink of a mark is counted in (MARK-FORM-OF).")

(defparameter *form-reach* 2.4
  "How far from a mark's middle its rings reach, in times the typical distance
of its ink from its middle (MARK-FORM-OF).")

(defparameter *form-sectors* 64
  "How many sectors each ring about a mark's middle is cut into (MARK-FORM-OF).")

(defparameter *form-waves* 8
  "How many waves round each ring the ink of a mark is summed up by
\(MARK-FORM-OF), the first being the ring's share of the ink.")

(defparameter *fit-coarse-across* 64
  "The most pixels across or down the coarsest layer of a mark holds, on which
its size and turn against another are first sought (FORM-LAYERS).")

(defparameter *fit-share-worth* 0.35
  "The least share of their ink two marks must share on layers half as fine as
their finest for their fit to be followed to the finest (MARKS-FITTED).")

(defstruct (ink-layer (:copier nil) (:predicate nil))
  "The grey levels of a mark at one coarseness (FORM-LAYERS): PIXELS, ACROSS by
DOWN of them, each STEP pixels of the mark square."
  pixels (across 0) (down 0) (step 1))

(defstruct (mark-form (:copier nil) (:predicate nil))
  "How the ink of MARK lies about its middle (MARK-FORM-OF): RADIUS the
typical distance of its ink from its middle (the root of the mean square),
RINGS how much of its ink lies in each sector of each ring about the middle,
WAVES the size of each wave round each ring, the same however the mark is
turned, DARKNESS how far its pixels lie under its level of ink, summed, and
LAYERS its grey levels from fine to coarse, made when first asked for
\(FORM-LAYERS)."
  mark (radius 1.0) rings waves (darkness 0d0) layers)

(defun mark-form-of (mark)
  "The MARK-FORM of MARK, an INK-MARK: its ink counted in *FORM-RINGS* rings
of *FORM-SECTORS* sectors about its middle, as far as *FORM-REACH* times its
radius, and each ring summed up by the sizes of its first *FORM-WAVES* waves.
The time grows with the pixels of the mark."
  (let* ((pixels (ink-mark-pixels mark)) (across (ink-mark-across mark)) (down (floor (length pixels) across))
         (level (ink-mark-level mark)) (mx (float (car (ink-mark-middle mark)) 1.0))
         (my (float (cdr (ink-mark-middle mark)) 1.0)) (rings *form-rings*) (sectors *form-sectors*)
         (table (make-array (* rings sectors) :element-type 'single-float :initial-element 0.0))
         (squares 0d0) (darkness 0d0) (ink 0))
    (declare (type grey-pixels pixels) (type fixnum across down level rings sectors ink)
             (type single-float mx my) (type double-float squares darkness))
    (dotimes (j down)
      (dotimes (i across)
        (let ((g (aref pixels (+ (* j across) i))))
          (when (< g level)
            (incf ink)
            (incf darkness (- level g))
            (incf squares (+ (expt (- i mx) 2) (expt (- j my) 2)))))))
    (let* ((radius (if (plusp ink) (max 1.0 (float (sqrt (/ squares ink)) 1.0)) 1.0))
           (ring-width (/ (* *form-reach* radius) rings)) (two-pi (float (* 2 pi) 1.0)))
      (dotimes (j down)
        (dotimes (i across)
          (when (< (aref pixels (+ (* j across) i)) level)
            (let* ((dx (- i mx)) (dy (- j my)) (ring (floor (sqrt (+ (* dx dx) (* dy dy))) ring-width)))
              (when (< ring rings)
                (let ((sector (min (1- sectors)
                                   (floor (* sectors (/ (+ (float pi 1.0) (atan dy dx)) two-pi))))))
                  (incf (aref table (+ (* ring sectors) sector)) 1.0)))))))
      (let ((waves (make-array (* rings *form-waves*) :element-type 'single-float)) (all (float (max 1 ink) 1.0)))
        (dotimes (k (length table)) (setf (aref table k) (/ (aref table k) all)))
        (dotimes (ring rings)
          (dotimes (wave *form-waves*)
            (let ((re 0.0) (im 0.0))
              (dotimes (s sectors)
                (let ((angle (/ (* two-pi wave s) sectors)) (v (aref table (+ (* ring sectors) s))))
                  (incf re (* v (cos angle)))
                  (incf im (* v (sin angle)))))
              (setf (aref waves (+ (* ring *form-waves*) wave)) (sqrt (+ (* re re) (* im im)))))))
        (make-mark-form :mark mark :radius radius :rings table :waves waves :darkness darkness)))))

(defun form-distance (a b)
  "How far apart the MARK-FORMs A and B are, whatever their size and turn:
the differences of their waves summed, 0 for one shape, 2 between two shapes
whose ink lies in other rings and 16 at most."
  (let ((wa (mark-form-waves a)) (wb (mark-form-waves b)) (sum 0.0))
    (declare (type (simple-array single-float (*)) wa wb) (type single-float sum))
    (dotimes (k (length wa) sum) (incf sum (abs (- (aref wa k) (aref wb k)))))))

(defun form-turns (a b)
  "The two turns, in radians, that lay the rings of the MARK-FORM B best on
those of A, the better first, to a sector: B is A turned so. A shape alike
after part of a turn, as a round stamp is, has more than one."
  (let* ((ra (mark-form-rings a)) (rb (mark-form-rings b)) (rings *form-rings*) (sectors *form-sectors*)
         (scores (make-array sectors :element-type 'single-float :initial-element 0.0)))
    (declare (type (simple-array single-float (*)) ra rb scores) (type fixnum rings sectors))
    (dotimes (shift sectors)
      (let ((sum 0.0))
        (declare (type single-float sum))
        (dotimes (ring rings)
          (dotimes (s sectors)
            (incf sum (* (aref ra (+ (* ring sectors) s)) (aref rb (+ (* ring sectors) (mod (+ s shift) sectors)))))))
        (setf (aref scores shift) sum)))
    (let* ((first (loop with best = 0 for s from 1 below sectors
                        do (when (> (aref scores s) (aref scores best)) (setf best s))
                        finally (return best)))
           (second (loop with best = nil for s below sectors
                         do (when (and (> (min (mod (- s first) sectors) (mod (- first s) sectors)) 2)
                                       (or (null best) (> (aref scores s) (aref scores best))))
                              (setf best s))
                         finally (return best))))
      (flet ((turn (shift)
               (let ((angle (/ (* 2 pi shift) sectors))) (float (if (> angle pi) (- angle (* 2 pi)) angle) 1d0))))
        (list (turn first) (turn second))))))

(defun form-layers (form)
  "The grey levels of the MARK-FORM's mark as INK-LAYERs, the finest first:
the mark's own pixels, then each half as fine as the one before, the last no
more than *FIT-COARSE-ACROSS* pixels across and down. A coarser pixel lies as
far under the mark's level of ink as the four it stands for do in the mean.
Made once and kept with FORM; the time grows with the pixels of the mark."
  (or (mark-form-layers form)
      (setf (mark-form-layers form)
            (let* ((mark (mark-form-mark form)) (across (ink-mark-across mark)) (level (ink-mark-level mark))
                   (layers (list (make-ink-layer :pixels (ink-mark-pixels mark) :across across
                                                 :down (floor (length (ink-mark-pixels mark)) across)))))
              (declare (type fixnum level))
              (loop for fine = (first layers)
                    while (> (max (ink-layer-across fine) (ink-layer-down fine)) *fit-coarse-across*)
                    do (let* ((fa (ink-layer-across fine)) (fd (ink-layer-down fine)) (from (ink-layer-pixels fine))
                              (ca (ceiling fa 2)) (cd (ceiling fd 2))
                              (sums (make-array (* ca cd) :element-type 'fixnum :initial-element 0))
                              (to (make-array (* ca cd) :element-type '(unsigned-byte 8))))
                         (declare (type fixnum fa fd ca cd) (type grey-pixels from to))
                         (dotimes (j fd)
                           (dotimes (i fa)
                             (incf (aref sums (+ (* (ash j -1) ca) (ash i -1)))
                                   (max 0 (- level (aref from (+ (* j fa) i)))))))
                         (dotimes (k (* ca cd)) (setf (aref to k) (max 0 (- level (round (aref sums k) 4)))))
                         (push (make-ink-layer :pixels to :across ca :down cd :step (* 2 (ink-layer-step fine)))
                               layers)))
              (nreverse layers)))))

;;; One mark laid over another at a size and a turn

(defvar *pixels-read* 0
  "How many pixels the search at hand has read laying marks over one another
\(LAYERS-SHARE, FIT-GRAIN), for TURNED-MARKS to bound its work by.")

(defun layers-share (la lb level-a level-b darkness-b ax ay bx by scale turn dx dy)
  "How much of their ink the layers LA and LB of two marks share, 0 to 1,
when the second mark is laid over the first: the pixel of the first mark U, V
from its middle AX, AY set beside the place of the second SCALE times as far
from its middle BX, BY, turned TURN radians, and DX, DY further, read between
its pixels (CUT-GREY-AT). How far both lie under their marks' levels of ink
\(LEVEL-A, LEVEL-B) at each pixel is summed and divided by the further of the
two summed, the ink of the second that falls off the first (of DARKNESS-B in
all) counted against them. Both layers are of one coarseness. The time grows
with the pixels of LA."
  (declare (type double-float ax ay bx by scale turn dx dy darkness-b) (type fixnum level-a level-b))
  (let* ((pa (ink-layer-pixels la)) (pb (ink-layer-pixels lb)) (aa (ink-layer-across la)) (ad (ink-layer-down la))
         (ba (ink-layer-across lb)) (bd (ink-layer-down lb)) (step (float (ink-layer-step la) 1d0))
         (c (* scale (cos turn))) (s (* scale (sin turn))) (least 0d0) (most 0d0) (laid 0d0))
    (declare (type grey-pixels pa pb) (type fixnum aa ad ba bd) (type double-float step c s least most laid)
             (optimize speed))
    (incf *pixels-read* (* aa ad))
    (dotimes (j ad)
      (let ((v (- (- (* (+ j 0.5d0) step) 0.5d0) ay)))
        (dotimes (i aa)
          (let* ((u (- (- (* (+ i 0.5d0) step) 0.5d0) ax))
                 (x (+ bx dx (- (* c u) (* s v)))) (y (+ by dy (* s u) (* c v)))
                 (a (float (max 0 (- level-a (aref pa (+ (* j aa) i)))) 1d0))
                 (g (cut-grey-at pb ba bd (/ (+ x 0.5d0) step) (/ (+ y 0.5d0) step)))
                 (b (if (< g 0d0) 0d0 (max 0d0 (- level-b g)))))
            (declare (type double-float u x y a g b))
            (incf laid b)
            (incf least (min a b))
            (incf most (max a b))))))
    (let ((off (max 0d0 (- (/ darkness-b (* scale scale step step)) laid))))
      (if (plusp (+ most off)) (/ least (+ most off)) 0d0))))

(defstruct (mark-fit (:copier nil) (:predicate nil))
  "Mark B laid over mark A, the smaller, at the size and turn that suit them
best (MARKS-FITTED): SHARE of their ink is then shared; B is TIMES as large as
A and turned TURN radians; DX, DY is how far across and down B's middle then
lies from where the middles of their ink meet. PIXELS, FOLLOWS and CHANCE are
how the grain of the paper within them agrees (FIT-GRAIN), NIL until asked:
how many pixels were asked, how closely the grain of the two follows there
\(1 the same grain, 0 none of it) and how closely it follows where none can
be shared. FEW is true when the pages about the marks hold a few words, and
those do not lie over each other as the marks do (FIT-ONE-SHEET-P)."
  a b (share 0d0) (times 1d0) (turn 0d0) (dx 0d0) (dy 0d0) pixels follows chance few)

(defun marks-fitted (first second)
  "The MARK-FIT of the marks of the MARK-FORMs FIRST and SECOND, the one of the
larger radius laid over the other. Sought on the coarsest layers first
\(FORM-LAYERS), from the size their radii give and each turn their rings give
\(FORM-TURNS): 5 sizes 4% apart, 5 turns 1.5 degrees apart about each and 9
shifts a coarse pixel apart; on the next layer 9 turns 1.5 degrees apart
again; then followed layer by layer to the finest, size, turn and shift each
moved a step either way while that betters the share (LAYERS-SHARE), the
steps halved to a quarter of a pixel at the mark's edge. A pair sharing less
than *FIT-SHARE-WORTH* on the layers half as fine as the finest is left
there. The time grows with the pixels of the smaller mark, read some 100
times."
  (let* ((a (if (<= (mark-form-radius first) (mark-form-radius second)) first second))
         (b (if (eq a first) second first))
         (la (form-layers a)) (lb (form-layers b)) (depth (min (length la) (length lb)))
         (mark-a (mark-form-mark a)) (mark-b (mark-form-mark b))
         (level-a (ink-mark-level mark-a)) (level-b (ink-mark-level mark-b)) (darkness (mark-form-darkness b))
         (ax (float (car (ink-mark-middle mark-a)) 1d0)) (ay (float (cdr (ink-mark-middle mark-a)) 1d0))
         (bx (float (car (ink-mark-middle mark-b)) 1d0)) (by (float (cdr (ink-mark-middle mark-b)) 1d0))
         (reach (* 2d0 (mark-form-radius a)))
         (scale0 (float (/ (mark-form-radius b) (mark-form-radius a)) 1d0))
         (best -1d0) (scale scale0) (turn 0d0) (dx 0d0) (dy 0d0))
    (flet ((share (k scale turn dx dy)
             (layers-share (nth k la) (nth k lb) level-a level-b darkness ax ay bx by scale turn dx dy)))
      (let* ((k (1- depth)) (step (float (ink-layer-step (nth k la)) 1d0)))
        (dolist (turn0 (form-turns a b))
          (loop for dt from -2 to 2
                do (loop for ds from -2 to 2
                         do (loop for i from -1 to 1
                                  do (loop for j from -1 to 1
                                           do (let* ((sc (* scale0 (+ 1 (* 0.04d0 ds))))
                                                     (tu (+ turn0 (* dt 0.026d0)))
                                                     (x (* i step)) (y (* j step)) (got (share k sc tu x y)))
                                                (when (> got best)
                                                  (setf best got scale sc turn tu dx x dy y))))))))
        (job-check-stop)
        (loop for k from (1- depth) downto 0
              for step = (float (ink-layer-step (nth k la)) 1d0)
              do (when (and (zerop k) (> depth 1) (< best *fit-share-worth*))
                   (return))
                 (setf best (share k scale turn dx dy))
                 (when (= k (- depth 2))
                   ;; the letters of a round stamp first show here: the turns a sector either way
                   (loop with from = turn
                         for dt from -4 to 4
                         do (let ((got (share k scale (+ from (* dt 0.026d0)) dx dy)))
                              (when (> got best) (setf best got turn (+ from (* dt 0.026d0)))))))
                 (loop for move in (if (zerop k) '(0.5d0 0.25d0) '(0.5d0))
                       for pixels = (* move step)
                       do (loop repeat 4
                                do (let ((better nil))
                                     (macrolet ((try (place by)
                                                  `(dolist (sign '(1 -1))
                                                     (let ((old ,place))
                                                       (setf ,place (+ old (* sign ,by)))
                                                       (let ((got (share k scale turn dx dy)))
                                                         (if (> got best)
                                                             (setf best got better t)
                                                             (setf ,place old)))))))
                                       (try turn (/ pixels reach))
                                       (try scale (* scale (/ pixels reach)))
                                       (try dx pixels)
                                       (try dy pixels))
                                     (unless better (return)))))
                 (job-check-stop))))
    (make-mark-fit :a mark-a :b mark-b :share best :times scale :turn turn :dx dx :dy dy)))

;;; The grain two marks share

(defparameter *grain-clear* '(4 . 8)
  "How many pixels clear of ink, in the smaller mark of a pair, a pixel of
paper must lie to be asked for its grain (FIT-GRAIN), as
\(KEPT-WITHOUT-LOSS . AFTER-A-JPEG): a JPEG rings as far as its blocks of 8
pixels reach from an edge.")

(defparameter *grain-faint* '(4 . 8)
  "How far under the paper of a mark a pixel counts as ink when its grain is
asked (PAPER-FAINT-LEVEL), as (SPREADS . LEAST): so many times the spread of
the paper, LEAST grey levels at least.")

(defparameter *grain-decoys* '(5 7 11 13 17 19 23 29 31 37 41 43 47 53 59 61
                               1/23 1/19 1/17 1/13 1/11 1/7 1/5 2/7 1/3 2/5 3/7 1/2 4/7 3/5 2/3 5/7)
  "Where the grain of two marks is set beside each other so that none can be
shared, to learn how closely grain follows by chance on those very pixels
\(FIT-GRAIN): each pixel of the one beside the pixel of the other so many
asked pixels further on, a whole number, or that share of all of them.")

(defun paper-faint-level (mark)
  "The grey level under which a pixel of MARK is ink or faint ink, not paper:
the middle grey of its pixels lighter than its level of ink and not clipped
white (PAPER-GREY), less *GRAIN-FAINT* times their spread (the middle
distance from that middle). The mark's level of ink when it holds no such
pixel. The time grows with the pixels of the mark."
  (let ((counts (grey-histogram (ink-mark-pixels mark))) (level (ink-mark-level mark))
        (away (make-array 256 :element-type 'fixnum :initial-element 0)))
    (setf (aref counts 255) 0)
    (let ((paper (paper-grey counts level)))
      (loop for g from level below 256 do (incf (aref away (abs (- g paper))) (aref counts g)))
      (let ((spread (counted-middle away)))
        (if spread
            (destructuring-bind (spreads . least) *grain-faint*
              (max level (- paper (max least (* spreads spread)))))
            level)))))

(defparameter *grain-pixels-least* 64
  "The least pixels of paper two marks must hold between them for their grain
to be measured at all (FIT-GRAIN).")

(defun fit-grain (fit)
  "FIT, a MARK-FIT, asked how the grain of the paper within its two marks
agrees: its PIXELS, FOLLOWS and CHANCE set, FIT returned. Asked are the
pixels of paper of the smaller mark *GRAIN-CLEAR* clear of its ink (further
when either mark is or was kept as a JPEG), of its faint ink
\(PAPER-FAINT-LEVEL) and of paper clipped white, that fall on such
paper of the larger laid over it (CUT-GRAIN): how far each lies from the
middle grey of its 9, in the one and in the other. FOLLOWS is their
correlation (CLIPPED-GRAIN-CORRELATIONS). CHANCE is the root of the mean
square of the same with each pixel of the one set beside another pixel of
the other (*GRAIN-DECOYS*), every pixel asked counted each time, and no less
than 1 over the root of the pixels that are free. Under
*GRAIN-PIXELS-LEAST* pixels, or with no grain in them, PIXELS is 0. The time
grows with the pixels of the smaller mark."
  (let* ((a (mark-fit-a fit)) (b (mark-fit-b fit)) (margin *mark-margin*)
         (w (- (ink-mark-x1 a) (ink-mark-x0 a))) (h (- (ink-mark-y1 a) (ink-mark-y0 a)))
         (across (ink-mark-across b)) (pb (ink-mark-pixels b))
         (c (* (mark-fit-times fit) (cos (mark-fit-turn fit))))
         (s (* (mark-fit-times fit) (sin (mark-fit-turn fit))))
         ;; the middle of A's box, as far from the middle of its ink
         (u0 (- (+ margin (/ w 2d0) -0.5d0) (car (ink-mark-middle a))))
         (v0 (- (+ margin (/ h 2d0) -0.5d0) (cdr (ink-mark-middle a)))))
    (incf *pixels-read* (* 50 w h))
    (multiple-value-bind (own theirs free)
        (cut-grain (ink-mark-pixels a) (ink-mark-across a) w h (1- (paper-faint-level a))
                   pb across (floor (length pb) across) (float (1- (paper-faint-level b)) 1d0)
                   (+ (car (ink-mark-middle b)) (mark-fit-dx fit) 0.5d0 (- (* c u0) (* s v0)))
                   (+ (cdr (ink-mark-middle b)) (mark-fit-dy fit) 0.5d0 (+ (* s u0) (* c v0)))
                   c (- s) :margin margin :white 255
                   :clear (if (or (ink-mark-lossy a) (ink-mark-lossy b)) (cdr *grain-clear*) (car *grain-clear*)))
      (let* ((n (length own))
             (all (and (>= n *grain-pixels-least*) (plusp free)
                       (clipped-grain-correlations
                        own theirs (cons 0 (remove-duplicates
                                            (loop for d in *grain-decoys*
                                                  for apart = (if (integerp d) d (floor (* d n)))
                                                  when (< 0 apart n) collect apart)))))))
        (if (and all (rest all))
            (setf (mark-fit-pixels fit) n
                  (mark-fit-follows fit) (first all)
                  (mark-fit-chance fit) (max (/ 1 (sqrt free))
                                             (sqrt (/ (loop for r in (rest all) sum (* r r)) (length (rest all))))))
            (setf (mark-fit-pixels fit) 0 (mark-fit-follows fit) 0d0 (mark-fit-chance fit) 1d0))
        fit))))

;;; One sheet twice

(defparameter *one-sheet-least* '(0.55 200 8 1)
  "When two pictures are one sheet in the file twice (FIT-ONE-SHEET-P), as
\(FOLLOWS CELLS REACH NEAR): the words and rules of the one's page about its
mark, laid over the other's as their marks fit, follow them FOLLOWS or closer
\(1 the same page, 0 another) over CELLS cells or more that hold ink in
either, within REACH times the mark's size of the mark and further than NEAR
times its size from it.")

(defparameter *one-sheet-held* '(0.8 0.3)
  "When two pictures are one sheet of which one copy was written on after
\(FIT-ONE-SHEET-P), as (HELD FOLLOWS): cell by cell the page with more ink
about the mark holds HELD or more of the ink of the page with less, and the
pages follow each other FOLLOWS or closer, over the cells *ONE-SHEET-LEAST*
asks.")

(defparameter *one-sheet-slack* '(0.4 0.006 2)
  "How far from the fit of two marks the fit of their pages is sought
\(FIT-SHEETS-FOLLOW), as (DEGREES SIZE STEPS): as far as DEGREES of turn and
SIZE of the size either way, in STEPS steps each way.")

(defun fit-places (fit)
  "Where the middles of the ink of the two marks of FIT, a MARK-FIT, lie on
their pages, as four values: across and down for the smaller mark, across
and down for the larger with the shift of the fit."
  (let ((a (mark-fit-a fit)) (b (mark-fit-b fit)) (margin *mark-margin*))
    (values (+ (- (ink-mark-x0 a) margin) (car (ink-mark-middle a)))
            (+ (- (ink-mark-y0 a) margin) (cdr (ink-mark-middle a)))
            (+ (- (ink-mark-x0 b) margin) (car (ink-mark-middle b)) (mark-fit-dx fit))
            (+ (- (ink-mark-y0 b) margin) (cdr (ink-mark-middle b)) (mark-fit-dy fit)))))

(defun page-marks-cells (sheet marks)
  "A bit for each cell of SHEET, a PAGE-INK, 1 where the cell lies in the box
of one of MARKS, the INK-MARKs of its picture, or one cell from it."
  (let* ((across (page-ink-across sheet)) (down (page-ink-down sheet)) (cell (page-ink-cell sheet))
         (in (make-array (* across down) :element-type 'bit :initial-element 0)))
    (dolist (mark marks in)
      (loop for j from (max 0 (1- (floor (ink-mark-y0 mark) cell)))
              to (min (1- down) (1+ (floor (ink-mark-y1 mark) cell)))
            do (loop for i from (max 0 (1- (floor (ink-mark-x0 mark) cell)))
                       to (min (1- across) (1+ (floor (ink-mark-x1 mark) cell)))
                     do (setf (sbit in (+ (* j across) i)) 1))))))

(defun fit-sheets-follow (fit marks)
  "How closely the ink of the page of the smaller mark of FIT, a MARK-FIT,
follows the ink of the larger mark's page when the one page is laid over the
other as the marks fit, as three values: the correlation of how much of each
cell is ink (PAGE-INK) in the one and where it falls in the other, over the
cells that hold ink in either; how many those are; and how much of the ink
of the page with less of it the other page holds, cell by cell, from 0 to 1.
Set beside each other are the cells within *ONE-SHEET-LEAST* of the mark and
not near it, on either page, that lie in no mark of MARKS, the INK-MARKs of
the search (PAGE-MARKS-CELLS), and do not fall off the other page: the words
and rules of the pages, less those a copied block would bring with it. The
closest of the turns and sizes within *ONE-SHEET-SLACK* of the marks' fit is
given. NIL when either mark keeps no page's ink or both are of one picture.
The time grows with the cells about the mark, those of a page at most, 25
times over."
  (let* ((a (mark-fit-a fit)) (b (mark-fit-b fit)) (sa (ink-mark-sheet a)) (sb (ink-mark-sheet b)))
    (when (and sa sb (not (eq sa sb)))
      (multiple-value-bind (ax ay bx by) (fit-places fit)
        (let* ((cell-a (float (page-ink-cell sa) 1d0)) (cell-b (float (page-ink-cell sb) 1d0))
               (across-a (page-ink-across sa)) (down-a (page-ink-down sa))
               (across-b (page-ink-across sb)) (down-b (page-ink-down sb))
               (ax (float ax 1d0)) (ay (float ay 1d0)) (bx (float bx 1d0)) (by (float by 1d0))
               (times (float (mark-fit-times fit) 1d0)) (turn (float (mark-fit-turn fit) 1d0))
               (size-a (max 100 (- (ink-mark-x1 a) (ink-mark-x0 a)) (- (ink-mark-y1 a) (ink-mark-y0 a))))
               (size-b (max 100 (- (ink-mark-x1 b) (ink-mark-x0 b)) (- (ink-mark-y1 b) (ink-mark-y0 b))))
               (reach (float (* (third *one-sheet-least*) size-a) 1d0))
               (near-a (float (* (fourth *one-sheet-least*) size-a) 1d0))
               (near-b (float (* (fourth *one-sheet-least*) size-b) 1d0))
               ;; the boxes of the two marks, each grown by what is near it
               (a0 (- (ink-mark-x0 a) near-a)) (a1 (+ (ink-mark-x1 a) near-a))
               (a2 (- (ink-mark-y0 a) near-a)) (a3 (+ (ink-mark-y1 a) near-a))
               (b0 (- (ink-mark-x0 b) near-b)) (b1 (+ (ink-mark-x1 b) near-b))
               (b2 (- (ink-mark-y0 b) near-b)) (b3 (+ (ink-mark-y1 b) near-b))
               (cells-a (page-ink-cells sa)) (cells-b (page-ink-cells sb))
               (in-a (page-marks-cells sa (remove sa marks :key #'ink-mark-sheet :test-not #'eq)))
               (in-b (page-marks-cells sb (remove sb marks :key #'ink-mark-sheet :test-not #'eq)))
               (j0 (max 0 (floor (- ay reach) cell-a))) (j1 (min down-a (ceiling (+ ay reach) cell-a)))
               (i0 (max 0 (floor (- ax reach) cell-a))) (i1 (min across-a (ceiling (+ ax reach) cell-a)))
               (best 0d0) (best-cells 0) (best-held 0d0))
          (declare (type grey-pixels cells-a cells-b) (type simple-bit-vector in-a in-b)
                   (type fixnum across-a down-a across-b down-b j0 j1 i0 i1 best-cells)
                   (type double-float cell-a cell-b ax ay bx by times turn a0 a1 a2 a3 b0 b1 b2 b3 best best-held))
          (flet ((follow (size turn)
                   ;; the page laid SIZE times as large, turned TURN
                   (declare (type double-float size turn))
                   (let ((xx (* size (cos turn))) (xy (- (* size (sin turn))))
                         (yx (* size (sin turn))) (yy (* size (cos turn)))
                         (n 0) (sum-a 0d0) (sum-b 0d0) (aa 0d0) (bb 0d0) (ab 0d0) (both 0d0))
                     (declare (type fixnum n) (type double-float xx xy yx yy sum-a sum-b aa bb ab both)
                              (optimize speed))
                     (loop for j of-type fixnum from j0 below j1
                           do (loop for i of-type fixnum from i0 below i1
                                    do (let ((x (* (+ i 0.5d0) cell-a)) (y (* (+ j 0.5d0) cell-a)))
                                         (declare (type double-float x y))
                                         (when (and (zerop (sbit in-a (+ (* j across-a) i)))
                                                    (not (and (< a0 x a1) (< a2 y a3))))
                                           (let* ((u (- x 0.5d0 ax)) (v (- y 0.5d0 ay))
                                                  (px (+ bx (* xx u) (* xy v) 0.5d0))
                                                  (py (+ by (* yx u) (* yy v) 0.5d0))
                                                  (tx (/ px cell-b)) (ty (/ py cell-b))
                                                  (there (cut-grey-at cells-b across-b down-b tx ty))
                                                  (here (float (aref cells-a (+ (* j across-a) i)) 1d0)))
                                             (declare (type double-float u v px py tx ty there here))
                                             (when (and (>= there 0d0) (or (>= here 8d0) (>= there 8d0))
                                                        (not (and (< b0 px b1) (< b2 py b3)))
                                                        (zerop (sbit in-b
                                                                     (+ (* (the fixnum
                                                                                (truncate (the (double-float 0d0 1d9)
                                                                                               ty)))
                                                                           across-b)
                                                                        (the fixnum
                                                                             (truncate (the (double-float 0d0 1d9)
                                                                                            tx)))))))
                                               (incf n)
                                               (incf sum-a here) (incf sum-b there)
                                               (incf aa (* here here)) (incf bb (* there there))
                                               (incf ab (* here there))
                                               (incf both (min here there))))))))
                     (let ((va (if (plusp n) (- aa (/ (* sum-a sum-a) n)) 0d0))
                           (vb (if (plusp n) (- bb (/ (* sum-b sum-b) n)) 0d0)))
                       (declare (type double-float va vb))
                       (values (if (and (plusp va) (plusp vb)) (/ (- ab (/ (* sum-a sum-b) n)) (sqrt (* va vb))) 0d0)
                               n
                               (let ((less (min sum-a sum-b))) (if (plusp less) (/ both less) 0d0)))))))
            (destructuring-bind (degrees size steps) *one-sheet-slack*
              (loop for dt from (- steps) to steps
                    do (loop for ds from (- steps) to steps
                             do (multiple-value-bind (follows cells held)
                                    (follow (* times (float (+ 1 (* ds (/ size steps))) 1d0))
                                            (+ turn (float (* dt (/ degrees steps) (/ pi 180)) 1d0)))
                                  (when (or (> follows best) (zerop best-cells))
                                    (setf best follows best-cells cells best-held held))))))
            (values best best-cells best-held)))))))

(defparameter *one-sheet-marks* '(6 0.01 0.01 1/4)
  "When two pairs of marks of the same two pictures move together, as the
marks of one sheet do (FITS-TOGETHER-P, FIT-ONE-SHEET-P), as (PIXELS SHARE
SIZE GAP): the one fit carries the other pair's first mark to its second
within PIXELS pixels and SHARE of how far the two pairs lie apart; the two
fits agree in size within SIZE (their turns are not asked: a round mark
fits at many); and the two marks lie GAP of the smaller one's size or more
from each other, so that neither is a piece of the other.")

(defun fits-together-p (fit other)
  "True when OTHER, a MARK-FIT, is another pair of marks of the same two
pictures as FIT that moves with it, as the marks of one sheet do
\(*ONE-SHEET-MARKS*); false when it does not, or is FIT itself or of other
pictures."
  (let ((sa (ink-mark-sheet (mark-fit-a fit))) (sb (ink-mark-sheet (mark-fit-b fit)))
        (oa (ink-mark-sheet (mark-fit-a other))) (ob (ink-mark-sheet (mark-fit-b other))))
    (when (and sa sb (not (eq sa sb)) (not (eq fit other))
               (not (eq (mark-fit-a fit) (mark-fit-a other))) (not (eq (mark-fit-b fit) (mark-fit-b other)))
               (or (and (eq sa oa) (eq sb ob)) (and (eq sa ob) (eq sb oa))))
      (destructuring-bind (pixels share size gap) *one-sheet-marks*
        (multiple-value-bind (ax ay bx by) (fit-places fit)
          (multiple-value-bind (ox oy px py) (fit-places other)
            (let* ((same-way (eq sa oa))
                   ;; OTHER's marks on FIT's first page and on its second, its size FIT's way
                   (fx (if same-way ox px)) (fy (if same-way oy py)) (tx (if same-way px ox)) (ty (if same-way py oy))
                   (times (if same-way (mark-fit-times other) (/ 1 (mark-fit-times other))))
                   (c (* (mark-fit-times fit) (cos (mark-fit-turn fit))))
                   (s (* (mark-fit-times fit) (sin (mark-fit-turn fit))))
                   (u (- fx ax)) (v (- fy ay))
                   (off (sqrt (+ (expt (- (+ bx (- (* c u) (* s v))) tx) 2)
                                 (expt (- (+ by (* s u) (* c v)) ty) 2))))
                   (mine (mark-fit-a fit)) (theirs (if same-way (mark-fit-a other) (mark-fit-b other)))
                   ;; how far apart the boxes of the two marks of FIT's first page lie
                   (apart (max (- (ink-mark-x0 theirs) (ink-mark-x1 mine))
                               (- (ink-mark-x0 mine) (ink-mark-x1 theirs))
                               (- (ink-mark-y0 theirs) (ink-mark-y1 mine))
                               (- (ink-mark-y0 mine) (ink-mark-y1 theirs)))))
              (and (<= off (+ pixels (* share (sqrt (+ (* u u) (* v v))))))
                   (>= apart (* gap (min (max (- (ink-mark-x1 mine) (ink-mark-x0 mine))
                                              (- (ink-mark-y1 mine) (ink-mark-y0 mine)))
                                         (max (- (ink-mark-x1 theirs) (ink-mark-x0 theirs))
                                              (- (ink-mark-y1 theirs) (ink-mark-y0 theirs))))))
                   (<= (abs (- (/ times (mark-fit-times fit)) 1)) size)))))))))

(defun fit-carried-marks (fit marks)
  "The marks of MARKS, INK-MARKs, that FIT, a MARK-FIT, carries from its first
page onto a mark of its second, each as (FROM . TO): a mark of the first
page other than FIT's own, with the mark of the second page whose middle
lies nearest where FIT lays the first's, within what *ONE-SHEET-MARKS*
allows two pairs of one sheet. The time grows with the marks of the one page
times those of the other."
  (let ((sa (ink-mark-sheet (mark-fit-a fit))) (sb (ink-mark-sheet (mark-fit-b fit))) (margin *mark-margin*)
        (c (* (mark-fit-times fit) (cos (mark-fit-turn fit)))) (s (* (mark-fit-times fit) (sin (mark-fit-turn fit)))))
    (flet ((place (mark)
             (cons (+ (- (ink-mark-x0 mark) margin) (car (ink-mark-middle mark)))
                   (+ (- (ink-mark-y0 mark) margin) (cdr (ink-mark-middle mark))))))
      (multiple-value-bind (ax ay bx by) (fit-places fit)
        (destructuring-bind (pixels share &rest more) *one-sheet-marks*
          (declare (ignore more))
          (loop for from in marks
                when (and (eq (ink-mark-sheet from) sa) (not (eq from (mark-fit-a fit))))
                  append (let* ((at (place from)) (u (- (car at) ax)) (v (- (cdr at) ay))
                                (x (+ bx (- (* c u) (* s v)))) (y (+ by (* s u) (* c v)))
                                (best nil) (least (+ pixels (* share (sqrt (+ (* u u) (* v v)))))))
                           (dolist (to marks)
                             (when (and (eq (ink-mark-sheet to) sb) (not (eq to (mark-fit-b fit))))
                               (let* ((there (place to))
                                      (off (sqrt (+ (expt (- (car there) x) 2) (expt (- (cdr there) y) 2)))))
                                 (when (<= off least) (setf best to least off)))))
                           (and best (list (cons from best))))))))))

(defun fit-one-sheet-p (fit marks fits &optional (fitted (constantly nil)))
  "True when the two marks of FIT, a MARK-FIT, are one mark of one sheet that
is in the file twice, or in two files: kept twice, scanned twice, at any
size, turn or crop. The words and rules of the one page lie over those of
the other as the marks do (FIT-SHEETS-FOLLOW among MARKS, the marks of the
search): they follow each other as *ONE-SHEET-LEAST* asks, or the one page
holds the ink of the other and more, as a copy written on after does
\(*ONE-SHEET-HELD*). Where the pages hold too few words to tell by, they are
one sheet when another pair of their marks moves with this one
\(FITS-TOGETHER-P): a pair of FITS, the pairs of the search whose shapes fit,
or another mark of the page fitted to the one FIT carries it onto
\(FIT-CARRIED-MARKS), FITTED called with two marks giving their MARK-FIT or
NIL. The few words there are, when any, must follow as closely as
*ONE-SHEET-LEAST* asks of a page's words as well; when they do not, the
second value is true."
  (destructuring-bind (least cells-least &rest where) *one-sheet-least*
    (declare (ignore where))
    (destructuring-bind (held-least held-follows) *one-sheet-held*
      (flet ((one-p (follows cells held)
               (and follows (>= cells cells-least)
                    (or (>= follows least) (and (>= held held-least) (>= follows held-follows))))))
        (multiple-value-bind (follows cells held) (fit-sheets-follow fit marks)
          (cond ((null follows) nil)
                ((one-p follows cells held) t)
                ((>= cells cells-least) nil)
                ((and (plusp cells) (< follows least)) (values nil t))
                ((some (lambda (other) (fits-together-p fit other)) fits) t)
                (t (loop for (from . to) in (fit-carried-marks fit marks)
                         thereis (let ((other (funcall fitted from to)))
                                   (and other (>= (mark-fit-share other) *turned-share-least*)
                                        (fits-together-p fit other)))))))))))

;;; The search

(defparameter *turned-form-most* 0.8
  "The most the forms of two marks may differ (FORM-DISTANCE) for them to be
fitted at another size and turn (TURNED-MARKS).")

(defparameter *turned-tries-each* 2
  "How many marks, the nearest in their forms, each mark is fitted to at
another size and turn at most (TURNED-MARKS).")

(defparameter *turned-marks-most* 1500
  "The most marks of one search set beside one another by their forms
\(TURNED-MARKS), every one with every other; the marks past it are counted
as not tried.")

(defparameter *turned-pixels-read-most* (* 1000 1000 1000)
  "The most pixels the fits of one search may read among them (TURNED-MARKS,
*PIXELS-READ*); the pairs past it are counted as not tried. See
doc/measures.org for the time it stands for.")

(defparameter *turned-ink-least* 300
  "The least pixels of ink a mark must hold to be sought at another size and
turn (TURNED-MARKS).")

(defparameter *turned-size-most* 2.0
  "How many times as large as the other, at most, one mark of a pair may be
for the two to be fitted (TURNED-MARKS), by the radii of their forms.")

(defparameter *turned-share-least* 0.6
  "The least share of their ink two marks must share, one laid over the other
at the size and turn that suit them best (MARKS-FITTED), for their shapes to
fit and their grain to be asked (TURNED-MARKS). See doc/measures.org.")

(defparameter *turned-grain-least* '(0.1 3.5 0.6 1000)
  "When the grain of the paper within two marks whose shapes fit is shared
\(TURNED-MARKS, FIT-GRAIN), as (FOLLOWS ABOVE MORE PIXELS): it follows
FOLLOWS or closer, over PIXELS pixels of paper or more, and ABOVE times as
closely as by chance on those pixels, MORE times more for each tenfold of
the pairs whose grain the search asks. See doc/measures.org.")

(defparameter *turned-lossy-least* '(0.05 6)
  "When grain weakened by a JPEG is shared (FIT-SHARED-P), as (FOLLOWS ABOVE):
within two marks of which either is of a picture kept as a JPEG, the grain
need follow only FOLLOWS when it does so ABOVE times as closely as by chance
on those pixels, in place of the two first of *TURNED-GRAIN-LEAST*. The
rings a JPEG lays about ink follow each other by chance as closely as they
follow between two marks of one shape; grain from one place does not.")

(defparameter *turned-same-most* '(0.02 0.3)
  "How near in size and turn two marks are left to the search for marks the
same pixel for pixel (ALIKE-MARKS), as (SIZE DEGREES): one within SIZE of the
other's size and turned less than DEGREES is not named by TURNED-MARKS.")

(defun fit-shared-p (fit asked)
  "True when the grain of FIT, a MARK-FIT asked for it (FIT-GRAIN), is shared
by the measure of *TURNED-GRAIN-LEAST*, or on a JPEG by that of
*TURNED-LOSSY-LEAST*, ASKED pairs having been asked in its search."
  (destructuring-bind (least above more pixels) *turned-grain-least*
    (destructuring-bind (lossy-least lossy-above) *turned-lossy-least*
      (let ((follows (mark-fit-follows fit))
            (rise (* more (log (max 1 asked) 10))))
        (flet ((over-p (least above) (and (>= follows least) (>= follows (* (+ above rise) (mark-fit-chance fit))))))
          (and (>= (mark-fit-pixels fit) pixels)
               (or (over-p least above)
                   (and (or (ink-mark-lossy (mark-fit-a fit)) (ink-mark-lossy (mark-fit-b fit)))
                        (over-p lossy-least lossy-above)))))))))

(defun turned-marks (marks apart &optional named)
  "The pairs of MARKS (INK-MARKs) of which one is the other at another size
or turned and carries its grain, as MARK-FITs, APART called with two marks
true for those that may be named, NAMED the pairs already named the same
\(ALIKE-MARKS), each beginning with its two marks, left alone. The second
value is how many marks and pairs were left untried past *TURNED-MARKS-MOST*
and *TURNED-PIXELS-READ-MOST*.

Marks of *TURNED-INK-LEAST* pixels of ink or more are set beside one another
by their forms (MARK-FORM-OF, FORM-DISTANCE), and each is fitted
\(MARKS-FITTED) to the *TURNED-TRIES-EACH* nearest it may be named with,
within *TURNED-FORM-MOST* and *TURNED-SIZE-MOST*. A pair whose shapes fit
\(*TURNED-SHARE-LEAST*) is asked for its grain (FIT-GRAIN) and named when it
is shared (FIT-SHARED-P), unless it is as near in size and turn as
*TURNED-SAME-MOST* or one sheet twice, by its words or by another pair of
its marks (FIT-ONE-SHEET-P). The time grows with the square of the marks for
their forms, 48 numbers a pair, and with the pixels of each pair fitted."
  (let* ((sought (remove-if-not (lambda (m) (>= (ink-mark-ink m) *turned-ink-least*)) marks))
         (left (max 0 (- (length sought) *turned-marks-most*)))
         (forms (coerce (mapcar #'mark-form-of (subseq sought 0 (- (length sought) left))) 'vector))
         (tried (make-hash-table :test 'equal)) (fits '()) (asked '()) (*pixels-read* 0))
    (flet ((named-p (a b)
             (some (lambda (pair) (or (and (eq a (first pair)) (eq b (second pair)))
                                      (and (eq b (first pair)) (eq a (second pair)))))
                   named)))
      (dotimes (i (length forms))
        (job-check-stop)
        (let ((near '()) (fi (aref forms i)))
          (dotimes (j (length forms))
            (let ((fj (aref forms j)))
              (when (and (/= i j)
                         (<= (/ 1 *turned-size-most*) (/ (mark-form-radius fi) (mark-form-radius fj))
                             *turned-size-most*))
                (let ((distance (form-distance fi fj)))
                  (when (and (<= distance *turned-form-most*)
                             (funcall apart (mark-form-mark fi) (mark-form-mark fj))
                             (not (named-p (mark-form-mark fi) (mark-form-mark fj))))
                    (push (cons distance j) near))))))
          (loop for (nil . j) in (sort near #'< :key #'car) repeat *turned-tries-each*
                for key = (cons (min i j) (max i j))
                unless (gethash key tried)
                  do (setf (gethash key tried) t)
                     (if (> *pixels-read* *turned-pixels-read-most*)
                         (incf left)
                         (let ((fit (marks-fitted fi (aref forms j))))
                           (when (>= (mark-fit-share fit) *turned-share-least*) (push fit fits))))))))
    (setf fits (nreverse fits))
    (destructuring-bind (same-size same-degrees) *turned-same-most*
      (dolist (fit fits)
        (job-check-stop)
        (when (or (> (abs (- (mark-fit-times fit) 1)) same-size)
                  (>= (abs (mark-fit-turn fit)) (* same-degrees (/ pi 180))))
          (multiple-value-bind (one few)
              (fit-one-sheet-p fit marks fits
                               (lambda (from to)
                                 (let ((i (position from forms :key #'mark-form-mark))
                                       (j (position to forms :key #'mark-form-mark)))
                                   (and i j (<= *pixels-read* *turned-pixels-read-most*)
                                        (marks-fitted (aref forms i) (aref forms j))))))
            (unless one
              (setf (mark-fit-few fit) few)
              (push (fit-grain fit) asked))))))
    (let ((count (length asked)))
      (values (remove-if-not (lambda (fit) (fit-shared-p fit count)) (nreverse asked)) left))))
