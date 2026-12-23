;;;; page-checks.lisp --- What a PDF's pages draw: text covered, set apart, added or hidden.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:palimpsest)

;;; What the pages draw

(defun font-family (font)
  "The family of FONT: its name up to a comma or hyphen (Calibri for Calibri,Italic and Calibri-Bold)."
  (let* ((base (font-base font)) (cut (position-if (lambda (c) (find c ",-")) base)))
    (if (and cut (plusp cut)) (subseq base 0 cut) base)))

(defparameter *white-text-shows-under* 90
  "The most lightness (LIGHTNESS) a shading may have for white text on it to
be seen: a grey of 0.94, all but white, is 96; the pale red, blue and
yellow ends of the shadings that bars and banners are drawn with 60 to
96, the white labels on them seen on those of 60 to 80.")

(defun shapes-words (count colour)
  "COUNT filled shapes of COLOUR, in words: a white shape, 2 white shapes; a
shading of a colour not known, for shapes of a colour not known, as only
shadings are."
  (cond ((null colour) (format nil "~:[a shading~;~:*~d shadings~] of a colour not known" (and (> count 1) count)))
        ((> count 1) (format nil "~d ~a shapes" count (colour-words colour)))
        (t (format nil "a ~a shape" (colour-words colour)))))

(defun nearly-white-p (colour)
  "True when COLOUR is white, or nearly: red, green and blue each 0.95 or
more, so that a white written as 0.98 by a program that rounds is white."
  (and colour (every (lambda (c) (>= c 0.95)) colour)))

(defun nearly-black-p (colour)
  "True when COLOUR is black, or nearly: red, green and blue each 0.05 or less."
  (and colour (every (lambda (c) (<= c 0.05)) colour)))

(defun centre-inside-p (mark box-mark &optional (slack 0.5))
  "True when the middle of MARK lies within BOX-MARK's box, give or take
SLACK."
  (inside-box-p (mark-box box-mark) (/ (+ (mark-x0 mark) (mark-x1 mark)) 2) (/ (+ (mark-y0 mark) (mark-y1 mark)) 2)
                slack))

(defun centre-height (mark)
  "The height of the middle of MARK's box."
  (/ (+ (mark-y0 mark) (mark-y1 mark)) 2))

(defun by-centre-height (marks)
  "MARKS (a list) as a vector sorted by the heights of their middles, and a
vector of those heights, as two values, for CENTRED-WITHIN."
  (let ((sorted (sort (coerce marks 'vector) #'< :key #'centre-height)))
    (values sorted (map 'vector #'centre-height sorted))))

(defun centred-within (sorted heights box-mark)
  "The marks of SORTED (BY-CENTRE-HEIGHT, with its HEIGHTS) whose middle lies
within BOX-MARK's box, give or take half a point, as CENTRE-INSIDE-P tells;
only those at its height are looked at."
  (loop for k from (sorted-position-after heights (- (mark-y0 box-mark) 0.5) :below t)
          below (sorted-position-after heights (+ (mark-y1 box-mark) 0.5))
        for mark = (aref sorted k)
        when (centre-inside-p mark box-mark) collect mark))

(defun mark-area (mark)
  "The area of MARK's box, in square points."
  (* (max 0 (mark-width mark)) (max 0 (mark-height mark))))

(defun later-source-p (pdf revision mark)
  "True when the stream drawing MARK was written in a later save than the original."
  (let ((w (and (mark-source mark) (written-in pdf revision (mark-source mark))))) (and w (plusp (revision-index w)))))

(defun mark-characters (mark)
  "How many characters other than spaces MARK shows."
  (count #\Space (mark-text mark) :test-not #'char=))

(defun line-usual (marks key)
  "The value of KEY (a function of a mark) that most of MARKS' characters
have, and how many characters have it; values within a hundredth of each
other counted as one."
  (let ((counts '()))
    (dolist (m marks)
      (let* ((value (funcall key m))
             (entry (find-if (lambda (e) (if (and (realp value) (realp (car e)))
                                             (<= (abs (- value (car e))) 0.01)
                                             (equal value (car e))))
                             counts)))
        (if entry
            (incf (cdr entry) (mark-characters m))
            (push (cons value (mark-characters m)) counts))))
    (let ((best (reduce (lambda (a b) (if (> (cdr b) (cdr a)) b a)) counts :initial-value (cons nil 0))))
      (values (car best) (cdr best)))))

(defparameter *line-unlike-least* 3
  "The fewest letters or figures a run of text must show for it to be told
apart from the rest of its line by its size, weight, setting or ink.")

(defun dark-p (colour)
  "True when COLOUR is a black or a dark grey, as text is printed in."
  (and colour (every (lambda (c) (<= c 0.4)) colour)))

(defun render-mode-words (mode)
  "How text in render MODE is drawn, in words."
  (case mode (0 "filled") (1 "outlined") (2 "filled and outlined") (t (format nil "in render mode ~d" mode))))

(defun colour-figures (colour)
  "COLOUR, (red green blue) each 0 to 1, as figures to two places, where
COLOUR-WORDS names it: grey 0.13 when the three are one, else rgb 0.10 0.10
0.12; so that two blacks a hundredth or two apart read apart."
  (if (= (first colour) (second colour) (third colour))
      (format nil "grey ~,2f" (first colour))
      (format nil "rgb ~{~,2f~^ ~}" colour)))

(defparameter *baseline-least* 0.2
  "The least, in points, a run of text set above or below the rest of its
line, or a line set off an edge others share, is told apart by: programs set
the runs of a line on one baseline and lines on one edge to a hundredth.")

(defun line-unlike (line)
  "The runs of text in LINE set unlike the rest of it, a list of (KIND MARK
OWN USUAL). KIND is :size (its height in points), :weight (its render mode,
filled and outlined drawing bolder) or :setting (how much narrower or wider
its characters are set). KIND is :spacing (the space after each character,
in sizes), :ink (its colour, both dark) or :baseline (its baseline, in
points from the page's foot, a run as large as the line's set above or
below the rest by more than *BASELINE-LEAST*). Only a run of
*LINE-UNLIKE-LEAST* letters or figures, in the same font family as most of
the line, among at least twice as many characters set the usual way is told
apart; a run set unlike the rest by a few hundredths is not, nor a
superscript (a size under 70 % of the line's)."
  (let* ((shown (remove-if
                  (lambda (m) (or (invisible-text-p m) (null (mark-font m)) (nearly-white-p (mark-colour m))))
                  line))
         (family (line-usual shown (lambda (m) (font-family (mark-font m)))))
         (same (remove-if-not (lambda (m) (equal (font-family (mark-font m)) family)) shown))
         (out '()))
    (flet ((odd (kind key unlike-p &optional (among same))
             (multiple-value-bind (usual many) (line-usual among key)
               (dolist (m among)
                 (let ((own (funcall key m)))
                   (when (and usual (>= (count-if #'alphanumericp (mark-text m)) *line-unlike-least*)
                              (>= many (* 2 (mark-characters m)))
                              (funcall unlike-p own usual))
                     (push (list kind m own usual) out)))))))
      (odd :size #'mark-size
           (lambda (own usual) (and (plusp usual) (< 0.7 (/ own usual) 1.43) (> (abs (- (/ own usual) 1)) 0.04))))
      (odd :weight #'mark-mode (lambda (own usual) (and (member own '(0 1 2)) (member usual '(0 1 2)) (/= own usual))))
      (odd :setting #'mark-squeeze (lambda (own usual) (and (plusp usual) (> (abs (- (/ own usual) 1)) 0.03))))
      (odd :spacing #'mark-spacing (lambda (own usual) (> (abs (- own usual)) 0.03)))
      (odd :ink #'mark-colour (lambda (own usual) (and (dark-p own) (dark-p usual)
                                                         (>
                                                           (reduce #'max
                                                                   (mapcar (lambda (a b) (abs (- a b))) own usual))
                                                           0.02)))
           (remove-if-not (lambda (m) (dark-p (mark-colour m))) shown))
      ;; a superscript or subscript, smaller and moved on purpose, is not set beside the line
      (let ((size (line-usual same #'mark-size)))
        (odd :baseline #'mark-y0 (lambda (own usual) (> (abs (- own usual)) *baseline-least*))
             (remove-if-not (lambda (m) (and size (plusp size) (>= (/ (mark-size m) size) 0.85))) same))))
    (nreverse out)))

(defun lines-off-edges (lines)
  "The lines of LINES (PAGE-LINES-OF) set a little off an edge three or more
other lines of about their size share, each (SIDE LINE OWN USUAL MANY).
SIDE is :left for where it starts, :right where it ends (only when every
font of the line gives its widths, so that its end is known). OWN is its
edge, USUAL the shared one, MANY how many lines share it. Off means by more
than *BASELINE-LEAST* and less than 3 points: further is an indent. Lines
of another size (a heading, a header, a footnote) are another style, set to
their own edges, and are not set beside each other."
  (let ((out '()))
    (flet ((size-of (line) (median-of (mapcar #'mark-size line)))
           (alike (a b) (and (plusp a) (plusp b) (<= (/ (abs (- a b)) (max a b)) 0.1))))
      (flet ((edges (side edge-of usable-p)
               ;; the edges lines of a size share, to a hundredth, each (EDGE SIZE COUNT), filed by their edge in
               ;; hundredths while they are counted, then, those of three lines or more, by their edge in points
               (let ((usable (loop for line in lines
                                   when (and (funcall usable-p line)
                                             (>= (reduce #'+ line :key (lambda (m)
                                                                         (count-if #'alphanumericp (mark-text m))))
                                                 3))
                                     collect (list line (funcall edge-of line) (size-of line))))
                     (counted (make-hash-table)) (shared (make-hash-table)))
                 (flet ((entry-near (table at reach test)
                          (loop for k from (- at reach) to (+ at reach)
                                  thereis (find-if test (gethash k table)))))
                   (loop for (nil edge size) in usable for k from 0
                         do (when (zerop (mod k 1024)) (job-check-stop))
                            (let* ((at (round edge 0.01))
                                   (entry (entry-near counted at 1
                                                      (lambda (e) (and (<= (abs (- (first e) edge)) 0.01)
                                                                       (alike (second e) size))))))
                              (if entry (incf (third entry)) (push (list edge size 1) (gethash at counted)))))
                   (loop for entries being the hash-values of counted
                         do (dolist (e entries)
                              (when (>= (third e) 3) (push e (gethash (round (first e)) shared)))))
                   (loop for (line edge size) in usable for k from 0
                         do (when (zerop (mod k 1024)) (job-check-stop))
                            (let ((near (entry-near shared (round edge) 4
                                                    (lambda (e)
                                                      (and (alike (second e) size)
                                                           (< *baseline-least* (abs (- (first e) edge)) 3))))))
                              (when (and near
                                         (not (entry-near shared (round edge) 1
                                                          (lambda (e) (and (alike (second e) size)
                                                                           (<= (abs (- (first e) edge)) 0.01))))))
                                (push (list side line edge (first near) (third near)) out))))))))
        (edges :left (lambda (line) (mark-x0 (first line))) (constantly t))
        (edges :right (lambda (line) (mark-x1 (car (last line))))
               (lambda (line)
                 (every (lambda (m) (and (mark-font m) (plusp (hash-table-count (font-widths (mark-font m))))))
                        line)))))
    (nreverse out)))

(defstruct (page-check (:constructor make-page-check (pdf revision page marks texts number scan)) (:copier nil)
                       (:predicate nil))
  "What the checks of one page's content read and what they find: the PDF
and REVISION, the PAGE, the MARKS it draws and the TEXTS among them, its
NUMBER counting from 1, the picture SCAN covering most of it or NIL, and
the FINDINGS so far, the latest first, the STROKES, the outlines it draws
and does not fill (PAGE-MARKS), its DRAWINGS, the DRAWN-PARTS for each
resolution it was asked for at (PAGE-DRAWN), and NEAR, a function giving the
texts those drawings leave out (TEXTS-NEAR)."
  pdf revision page marks texts number scan (findings '()) (strokes #()) (drawings '()) (near (constantly '())))

(defun page-found (check strength words rule marks-shown &rest keys)
  "Add to CHECK a finding of STRENGTH saying WORDS by RULE, of the marks
MARKS-SHOWN: the evidence of the first four of them, the steps to the
first, the objects drawing them. KEYS go to FOUND."
  (let ((pdf (page-check-pdf check)) (revision (page-check-revision check)) (page (page-check-page check)))
    (push (apply #'found strength words :rule rule :revision (revision-index revision) :page (page-check-number check)
                 :evidence (loop for m in marks-shown
                                 repeat 4
                                 append (mark-evidence pdf revision m (mark-words page m)))
                 :steps (and marks-shown (nth-value 1 (mark-evidence pdf revision (first marks-shown))))
                 :objects (remove-duplicates (remove nil (mapcar #'mark-source marks-shown)))
                 keys)
          (page-check-findings check))))

(defun marks-text (marks length)
  "The text of MARKS one after another, a space between, cut to LENGTH
characters on one line."
  (shorten-string (format nil "~{~a~^ ~}" (mapcar #'mark-text marks)) length :one-line t))

(define-package-setting *palimpsest-draw-seconds* 120
  "The most seconds palimpsest draws a page, to see whether ink frames a
white shape laid over text. A page not drawn by then is left: its white
shapes that may be a drawing's are worth a look, the finding saying it was
not drawn in time, and the rest of the file is examined as ever. The parts
of a page round white shapes about to be called strong signs, drawn again
closer, have as long again together.
- a number of seconds; 120, two minutes, by default."
  :values (integer 1 *))

(define-package-setting *palimpsest-slow-page-seconds* 30
  "How many seconds palimpsest draws a page before it tells you the page is
slow (\\[view-notifications]), naming the file and page and how to skip
it (\\[palimpsest-skip-slow-page]). The drawing goes on meanwhile, up to
*PALIMPSEST-DRAW-SECONDS*.
- a number of seconds; 30 by default."
  :values (integer 0 *))

(defparameter *drawn-margin* 6
  "How many points round a white shape over text DRAWN-RING-CAUSE looks for ink
ringing it, and the farthest from it that something else of the same
drawing may lie for the shape to be judged so.")

(defparameter *ink-least* 40
  "How far below white, 255, the darkest of a drawn pixel's red, green and
blue must be for the pixel to be ink of a light colour (SEEN-INK): a 50%
grey, a yellow and a light blue are, a grey of 0.94 is not.")

(defparameter *light-ink-least-width* 0.75
  "The least width, in points, of ink only light (lighter than
*SEEN-LIGHTNESS-MOST* but *INK-LEAST* below white) that a reader sees as
part of a drawing: a light blue disc is, a light grey line is not.")

(defparameter *ink-gap-most* 1
  "The widest gap, in points, between pieces of ink that INK-RINGS-P closes,
as the eye does in a dotted ring; a wider opening lets the white through.")

(defparameter *edge-near* 11/2
  "How far out from a white shape's edge, in points, ink may lie and line the
edge there (EDGE-INKED): a frame or a seal's ring may be drawn a little way out
from its white. A frame five points out is within it wherever it falls on the
pixels.")

(defparameter *edge-along* 2
  "How far along a white shape's edge, in points, ink lines it to either side
of where the ink lies (SIDE-REACHES), as a dot of a dotted frame does.")

(defparameter *line-near* 2
  "How far below a white shape, in points, the line to write on of a form
field's box may lie (DRAWN-RING-CAUSE).")

(defparameter *figure-depth* 5/2
  "How far in from a white shape's edge, in points, ink must run for it to be
drawn on the shape, as new figures are, and no part of its frame; on a small
shape a quarter of its lesser side is enough (FRAME-INK).")

(defparameter *edge-inked-least* 1/2
  "The least share of each side of a white shape that ink must line for it to
frame the white (EDGE-INKED), as a dotted ring or a seal's ring broken by a
label does.")

(defparameter *edge-gap-most* 1/4
  "The longest stretch of a white shape's edge, as a share of all of it,
that ink may leave bare for it to frame the white (EDGE-INKED): a line under
the white alone leaves three sides bare and frames nothing.")

(defparameter *corner-ink* 1
  "How far in from a corner of a white shape, in points, ink may reach beside a
side of it that is bare elsewhere and line none of that side (SIDE-REACHES): a
rule above or below the white that touches it, or that it overlaps a little, is
not ink at its ends.")

(defun inside-outline-p (shape x y)
  "True when the point X Y lies within the outline the filled SHAPE fills
\(OUTLINE-OF), or within its box when it has none."
  (let ((outline (mark-outline shape)))
    (if outline
        (loop for (x0 x1) on (outline-spans outline y) by #'cddr
                thereis (<= x0 x x1))
        (inside-box-p (list (mark-x0 shape) (mark-y0 shape) (mark-x1 shape) (mark-y1 shape)) x y 0))))

(defun drawing-candidate-p (check shape runs)
  "True when SHAPE, a white shape over RUNS, may be the white of a drawing:
something else the same stream or form draws after RUNS, not white and seen
\(a filled shape, an outline, a picture or text), lies within
*DRAWN-MARGIN* points of it. Only such shapes are drawn (DRAWN-RING-CAUSE)."
  (let ((first (reduce #'min runs :key #'mark-order)) (source (mark-source shape)) (margin *drawn-margin*))
    (flet ((near-p (m)
             (and (not (eq m shape)) (> (mark-order m) first) (eql (mark-source m) source) (not (mark-hidden m))
                  (if (eq (mark-kind m) :image)
                      t
                      (and (mark-colour m) (not (nearly-white-p (mark-colour m)))
                           (not (and (eq (mark-kind m) :text) (invisible-text-p m)))))
                  (< (- (mark-x0 shape) margin) (mark-x1 m)) (< (mark-x0 m) (+ (mark-x1 shape) margin))
                  (< (- (mark-y0 shape) margin) (mark-y1 m)) (< (mark-y0 m) (+ (mark-y1 shape) margin)))))
      (or (some #'near-p (page-check-marks check)) (some #'near-p (page-check-strokes check))))))

(defstruct (drawn-parts (:constructor make-drawn-parts (resolution)) (:copier nil) (:predicate nil))
  "What is drawn of a page at RESOLUTION, in pixels an inch (PAGE-DRAWN): its
PARTS, the one used last first, each a cons of the area it shows, (X0 Y0 X1
Y1) on the page, and its DRAWN-PAGE; the time SPENT drawing them, in internal
time units; and once a part could not be drawn, in words why it was REFUSED."
  resolution (parts '()) (spent 0) refused)

(defparameter *page-parts-kept-most* 4
  "The most pictures of parts of a page kept at one resolution (PAGE-DRAWN),
each of *PAGE-DRAWN-PIXELS-MOST* pixels, 27 MB, at most.")

(defun part-box (box page-box resolution)
  "The area, (X0 Y0 X1 Y1), of a page whose box is PAGE-BOX to draw at
RESOLUTION for BOX, an area within it: all of the page when that keeps within
*PAGE-DRAWN-PIXELS-MOST* pixels, else as much round BOX as does, the page's
whole width first, so that other areas near it need no drawing of their own;
BOX itself when it is larger than that."
  (destructuring-bind (left low right high) page-box
    (let ((wide (- right left)) (tall (- high low))
          ;; a little under the most, as a picture's edges are rounded out to whole pixels
          (most (* 95/100 *page-drawn-pixels-most* (expt (/ 72 resolution) 2))))
      (if (<= (* wide tall (expt (/ resolution 72) 2)) *page-drawn-pixels-most*)
          page-box
          (destructuring-bind (x0 y0 x1 y1) box
            (let* ((across (min wide (/ most (max 1 (- y1 y0))))) (down (min tall (/ most (max 1 across))))
                   (x (max left (min (- (/ (+ x0 x1) 2) (/ across 2)) (- right across))))
                   (y (max low (min (- (/ (+ y0 y1) 2) (/ down 2)) (- high down)))))
              (list (min x x0) (min y y0) (max (+ x across) x1) (max (+ y down) y1))))))))

(defun page-drawn (check box resolution)
  "CHECK's page as drawn at RESOLUTION (DRAWN-PAGE), the text near its white
shapes left out (TEXTS-NEAR), where BOX, (X0 Y0 X1 Y1) on it, lies: the whole
page, drawn once on first asking when it fits within *PAGE-DRAWN-PIXELS-MOST*
pixels, else a part of it round BOX (PART-BOX), the last *PAGE-PARTS-KEPT-MOST*
of them kept for the areas asked for next. A DRAWN-PAGE, or NIL and in words why
the page could not be drawn; once a part could not, no other is tried. All the
parts drawn at one resolution take *PALIMPSEST-DRAW-SECONDS* together at most."
  (let* ((page (page-check-page check)) (page-box (page-media page))
         (drawing (or (find resolution (page-check-drawings check) :key #'drawn-parts-resolution)
                      (first (push (make-drawn-parts resolution) (page-check-drawings check)))))
         ;; what of BOX lies on the page
         (box (destructuring-bind (left low right high) page-box
                (flet ((within (least value most) (max least (min value most))))
                  (list (within left (first box) right) (within low (second box) high)
                        (within left (third box) right) (within low (fourth box) high)))))
         (kept (find-if (lambda (part) (box-within-p box (car part))) (drawn-parts-parts drawing))))
    (flet ((keep (part)
             (let ((others (remove part (drawn-parts-parts drawing) :test #'eq)))
               (setf (drawn-parts-parts drawing)
                     (cons part (subseq others 0 (min (length others) (1- *page-parts-kept-most*))))))
             (cdr part)))
      (cond (kept (keep kept))
            ((drawn-parts-refused drawing) (values nil (drawn-parts-refused drawing)))
            (t (let* ((area (part-box box page-box resolution))
                      (began (get-internal-real-time))
                      (left (- *palimpsest-draw-seconds*
                               (floor (drawn-parts-spent drawing) internal-time-units-per-second))))
                 (multiple-value-bind (drawn why)
                     (if (plusp left)
                         (drawn-page (page-check-pdf check) (page-check-revision check) page
                                     :resolution resolution :box (and (not (equal area page-box)) area) :seconds left
                                     :without (funcall (page-check-near check)))
                         (values nil (format nil "its parts were not all drawn within ~a"
                                             (duration-words *palimpsest-draw-seconds*))))
                   (incf (drawn-parts-spent drawing) (- (get-internal-real-time) began))
                   (cond (drawn (keep (cons area drawn)))
                         (t (setf (drawn-parts-refused drawing) why)
                            (values nil why))))))))))

(defun box-within-p (inner outer)
  "True when the box INNER, (X0 Y0 X1 Y1), lies within the box OUTER."
  (and (<= (first outer) (first inner)) (<= (second outer) (second inner))
       (<= (third inner) (third outer)) (<= (fourth inner) (fourth outer))))

(defun bits-window (bits wide high from to across all)
  "A new bit array of WIDE by HIGH pixels by rows, as BITS is, each pixel 1
when the pixels of BITS from FROM to TO pixels from it, ACROSS or else down,
are all 1 (ALL) or any is; a pixel past the edge counts as 0. Takes time in
proportion to the pixels, however many lie between FROM and TO."
  (declare (type simple-bit-vector bits) (type (signed-byte 32) wide high from to))
  (let ((out (make-array (* wide high) :element-type 'bit :initial-element 0))
        (least (if all (1+ (- to from)) 1))
        (long (if across wide high)) (next (if across 1 wide)) (apart (if across wide 1)))
    (declare (type (signed-byte 32) least long next apart))
    (dotimes (line (if across high wide) out)
      (let ((start (* line apart)) (count 0))
        (declare (type fixnum start) (type (signed-byte 32) count))
        (flet ((bit-at (place)
                 (declare (type (signed-byte 33) place))
                 (if (< -1 place long) (sbit bits (+ start (the fixnum (* place next)))) 0)))
          (declare (inline bit-at))
          ;; COUNT holds the 1s of the window as it slides along the line
          (loop for place from from below to do (incf count (bit-at place)))
          (dotimes (place long)
            (incf count (bit-at (+ place to)))
            (when (>= count least) (setf (sbit out (+ start (the fixnum (* place next)))) 1))
            (decf count (bit-at (+ place from)))))))))

(defun bits-opened (bits wide high size)
  "BITS, WIDE by HIGH pixels, with only the 1s that lie in some square of
SIZE by SIZE pixels all 1: what is narrower than SIZE is gone."
  (if (<= size 1)
      bits
      (let ((shrunk (bits-window (bits-window bits wide high 0 (1- size) t t) wide high 0 (1- size) nil t)))
        (bits-window (bits-window shrunk wide high (- 1 size) 0 t nil) wide high (- 1 size) 0 nil nil))))

(defun seen-ink (drawn left top wide high)
  "The pixels of DRAWN, a DRAWN-PAGE, WIDE by HIGH from LEFT across and TOP
down, that a reader sees as ink, as a bit array by rows: dark ones, no lighter
than *SEEN-LIGHTNESS-MOST*, in a stroke at least *OUTLINE-LEAST-WIDTH* wide,
and light ones, *INK-LEAST* below white, in one at least
*LIGHT-INK-LEAST-WIDTH* wide; at eight pixels a point a line from a quarter of
a point wide is one, wherever it falls on the pixels. A hairline, a line of
dots a tenth of a point across or a thin light grey line is no ink."
  (let* ((pixels (drawn-page-pixels drawn)) (start (drawn-page-start drawn)) (width (drawn-page-width drawn))
         (scale (drawn-page-scale drawn))
         (darkest (expt (/ (+ *seen-lightness-most* 16) 116) 3))
         (linear (let ((table (make-array 256 :element-type 'single-float)))
                   (dotimes (k 256 table)
                     (let ((c (/ k 255.0)))
                       (setf (aref table k) (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4)))))))
         (dark (make-array (* wide high) :element-type 'bit :initial-element 0))
         (light (make-array (* wide high) :element-type 'bit :initial-element 0)))
    (declare (type (simple-array (unsigned-byte 8) (*)) pixels) (type fixnum start width wide high))
    (dotimes (row high)
      (dotimes (column wide)
        (let* ((at (+ start (* 3 (+ column left (* width (+ row top))))))
               (r (aref pixels at)) (g (aref pixels (+ at 1))) (b (aref pixels (+ at 2))) (k (+ column (* wide row))))
          (when (<= (+ (* 0.2126 (aref linear r)) (* 0.7152 (aref linear g)) (* 0.0722 (aref linear b))) darkest)
            (setf (sbit dark k) 1))
          (when (>= (- 255 (min r g b)) *ink-least*)
            (setf (sbit light k) 1)))))
    (bit-ior (bits-opened dark wide high
                          ;; drawn finely, a line a little wider than so many pixels may fill no more
                          (let ((least (* *outline-least-width* scale)))
                            (min (ceiling least) (max 2 (floor least)))))
             (bits-opened light wide high (ceiling (* *light-ink-least-width* scale))))))

(defstruct (drawn-area (:constructor make-drawn-area (drawn left top wide high ink))
                       (:copier nil) (:predicate nil))
  "The area round a white shape on its page as DRAWN (a DRAWN-PAGE): WIDE by
HIGH pixels from LEFT across and TOP down in it, the INK a reader sees there,
a bit array by rows (SEEN-INK)."
  drawn left top wide high ink)

(defun shape-area (check shape resolution)
  "The DRAWN-AREA round SHAPE, its box and *DRAWN-MARGIN* points round it, as
the page of CHECK is drawn at RESOLUTION (PAGE-DRAWN). NIL when it lies off the
page as drawn; :UNDRAWN and in words why, when the page could not be drawn."
  (let ((box (list (- (mark-x0 shape) *drawn-margin*) (- (mark-y0 shape) *drawn-margin*)
                   (+ (mark-x1 shape) *drawn-margin*) (+ (mark-y1 shape) *drawn-margin*))))
    (multiple-value-bind (drawn why) (page-drawn check box resolution)
      (if (null drawn)
          (values :undrawn why)
          (destructuring-bind (left top right bottom) (box-pixels drawn box)
            (setf left (max 0 left) top (max 0 top)
                  right (min (1- (drawn-page-width drawn)) right) bottom (min (1- (drawn-page-height drawn)) bottom))
            (and (<= left right) (<= top bottom)
                 (let ((wide (1+ (- right left))) (high (1+ (- bottom top))))
                   (make-drawn-area drawn left top wide high (seen-ink drawn left top wide high)))))))))

(defun area-bit (area bits x y)
  "The bit of BITS, by rows over AREA (a DRAWN-AREA), at the pixel the point
X Y on the page lies in; 0 outside the area."
  (let ((cell (drawn-cell (drawn-area-drawn area) x y)) (wide (drawn-area-wide area)))
    (if (and cell (<= 0 (- (car cell) (drawn-area-left area)) (1- wide))
             (<= 0 (- (cdr cell) (drawn-area-top area)) (1- (drawn-area-high area))))
        (sbit bits (+ (- (car cell) (drawn-area-left area)) (* wide (- (cdr cell) (drawn-area-top area)))))
        0)))

(defun box-pixels (drawn box)
  "The pixels of DRAWN, a DRAWN-PAGE, that BOX, (X0 Y0 X1 Y1) on its page,
covers, as (LEFT TOP RIGHT BOTTOM), each the first or last column or row
within it; they may lie outside what was drawn."
  (destructuring-bind (x0 y0 x1 y1) box
    (loop for (x y) in (list (list x0 y0) (list x1 y0) (list x0 y1) (list x1 y1))
          for (right low) = (multiple-value-list (shown-place (drawn-page-page drawn) x y))
          for column = (- (floor (* right (drawn-page-across drawn))) (drawn-page-left drawn))
          for row = (- (floor (* low (drawn-page-down drawn))) (drawn-page-top drawn))
          minimize column into left
          minimize row into top
          maximize column into most
          maximize row into bottom
          finally (return (list left top most bottom)))))

(defun boxes-bits (area boxes)
  "A bit array by rows over AREA, a DRAWN-AREA, 1 at the pixels within any of
BOXES, each (X0 Y0 X1 Y1) on its page."
  (let* ((wide (drawn-area-wide area)) (high (drawn-area-high area))
         (bits (make-array (* wide high) :element-type 'bit :initial-element 0)))
    (dolist (box boxes bits)
      (destructuring-bind (left top right bottom) (box-pixels (drawn-area-drawn area) box)
        (loop for row from (max 0 (- top (drawn-area-top area))) to (min (1- high) (- bottom (drawn-area-top area)))
              do (loop for column from (max 0 (- left (drawn-area-left area)))
                         to (min (1- wide) (- right (drawn-area-left area)))
                       do (setf (sbit bits (+ column (* wide row))) 1)))))))

(defun outlines-bits (area shapes)
  "A bit array by rows over AREA, a DRAWN-AREA, 1 at the pixels within the
outlines of SHAPES. Takes time in proportion to the pixels, and for each row of
them the points of the outlines."
  (let ((step (/ 1 (drawn-page-scale (drawn-area-drawn area)))))
    (boxes-bits area
                (loop for s in shapes
                      if (mark-outline s)
                        nconc (loop for y from (+ (mark-y0 s) (/ step 2)) below (mark-y1 s) by step
                                    nconc (loop for (x0 x1) on (outline-spans (mark-outline s) y) by #'cddr
                                                collect (list x0 y x1 y)))
                      else collect (mark-box s)))))

(defun bits-reached (bits from wide high &key within)
  "The 1s of BITS, WIDE by HIGH pixels by rows, that lie at a 1 of FROM or are
reached from one through 1s of BITS beside one another, as a bit array; with
WITHIN, NIL as soon as one at the edge is reached. Takes time in proportion to
the pixels."
  (declare (type simple-bit-vector bits from) (type fixnum wide high))
  (let ((seen (bit-and bits from)) (waiting (make-array 64 :adjustable t :fill-pointer 0)))
    (loop for k = (position 1 seen) then (position 1 seen :start (1+ k))
          while k do (vector-push-extend k waiting))
    (loop while (plusp (fill-pointer waiting))
          do (let ((k (vector-pop waiting)))
               (declare (type fixnum k))
               (multiple-value-bind (row column) (floor k wide)
                 (flet ((look (next)
                          (when (and (= 1 (sbit bits next)) (zerop (sbit seen next)))
                            (setf (sbit seen next) 1)
                            (vector-push-extend next waiting))))
                   (when (and within (or (= column 0) (= row 0) (= column (1- wide)) (= row (1- high))))
                     (return-from bits-reached nil))
                   (when (plusp column) (look (1- k)))
                   (when (< column (1- wide)) (look (1+ k)))
                   (when (plusp row) (look (- k wide)))
                   (when (< row (1- high)) (look (+ k wide)))))))
    seen))

(defun lesser-side (shape)
  "The lesser of how wide and how high the box of SHAPE, a mark, is, in points."
  (min (- (mark-x1 shape) (mark-x0 shape)) (- (mark-y1 shape) (mark-y0 shape))))

(defun frame-ink (area shapes)
  "The ink of AREA, a DRAWN-AREA, that may frame SHAPES, white shapes: all but
what runs on into them, further than *FIGURE-DEPTH* points from their edge, or a
quarter of the lesser side of the least of them when that is less, as new
figures drawn as shapes on a white do. Of a line that goes in from a frame, what
lies on the shapes is left out, not the frame round them. Takes time in
proportion to the pixels of AREA."
  (let* ((wide (drawn-area-wide area)) (high (drawn-area-high area)) (ink (drawn-area-ink area))
         (white (outlines-bits area shapes)) (on (bit-and ink white))
         (least (reduce #'min shapes :key #'lesser-side))
         (deep (max 1 (floor (* (min *figure-depth* (/ least 4)) (drawn-page-scale (drawn-area-drawn area)))))))
    (if (find 1 on)
        (let ((inner (bits-window (bits-window white wide high (- deep) deep t t) wide high (- deep) deep nil t)))
          (bit-andc2 ink (bits-reached on inner wide high)))
        ink)))

(defun side-reaches (area box ink near)
  "Where INK of AREA, a DRAWN-AREA, lies within NEAR points of the sides of
white shapes filling BOX, (X0 Y0 X1 Y1) on its page, and along them within
*EDGE-ALONG* points, or a sixth of the side when that is less, as a list of four
bit arrays over AREA: of ink above BOX, below it, to its right and to its left,
so that ink at one side of a small white lines no other. Ink beyond the corners
of BOX lines none of its sides, as a rule above runs on past the white and a
frame's side runs beside it; nor does ink at the ends of a side alone, within
*CORNER-INK* points of its corners, with none beside the rest of it."
  (destructuring-bind (left low right high) box
    (let* ((wide (drawn-area-wide area)) (tall (drawn-area-high area))
           (scale (drawn-page-scale (drawn-area-drawn area)))
           (away (max 1 (round (* near scale))))
           (along-x (max 1 (round (* (min *edge-along* (/ (- right left) 6)) scale))))
           (along-y (max 1 (round (* (min *edge-along* (/ (- high low) 6)) scale))))
           (out (* 2 *drawn-margin*)) (in *corner-ink*)
           (middle-x (/ (+ left right) 2)) (middle-y (/ (+ low high) 2)))
      (flet ((beside (across down grow-x grow-y x0 y0 x1 y1)
               ;; the ink in the area beside one side, when some lies away from its ends, ACROSS and DOWN how much
               ;; of it they are, grown by GROW-X and GROW-Y pixels
               (let ((bits (bit-and ink (boxes-bits area (list (list x0 y0 x1 y1)))))
                     (within (boxes-bits area (list (list (+ x0 across) (+ y0 down) (- x1 across) (- y1 down))))))
                 (if (find 1 (bit-and bits within))
                     (bits-window (bits-window bits wide tall (- grow-x) grow-x t nil)
                                  wide tall (- grow-y) grow-y nil nil)
                     (bit-xor bits bits)))))
        (list (beside in 0 along-x away left middle-y right (+ high out))
              (beside in 0 along-x away left (- low out) right middle-y)
              (beside 0 in away along-y middle-x low (+ right out) high)
              (beside 0 in away along-y (- left out) low middle-x high))))))

(defun edge-inked (shapes areas &optional (near *edge-near*))
  "True when ink frames SHAPES, white shapes taken together, each drawn in its
DRAWN-AREA of AREAS, the page drawn without the text near them (PAGE-DRAWN):
when ink lines every side of them. Their edge, the edges of each where no other
covers it and it lies on the page, is walked a pixel at a time; a point is inked
when ink lies within NEAR points of it beside the shapes, not past their
corners (SIDE-REACHES), what is drawn on the shapes left out (FRAME-INK). Ink
must line *EDGE-INKED-LEAST* of each of the four sides, the edge running across,
above and below the middle of the shapes, and running up and down, right and
left of it (an edge at 45 degrees goes by where it lies); and of the whole edge
no stretch longer than *EDGE-GAP-MOST* of it may be bare. So ink on one, two or
three sides, rules above and below a white or a line under it, is no frame. A
side of less than two points, as at the point of a triangle, is not asked. A
second value lists the share of each side that ink lines, above, below, right
and left."
  (let* ((least-side (* 2 (drawn-page-scale (drawn-area-drawn (first areas)))))
         (left (reduce #'min shapes :key #'mark-x0)) (right (reduce #'max shapes :key #'mark-x1))
         (low (reduce #'min shapes :key #'mark-y0)) (high (reduce #'max shapes :key #'mark-y1))
         (middle-x (/ (+ left right) 2)) (middle-y (/ (+ low high) 2))
         (half-wide (max 1/100 (/ (- right left) 2))) (half-high (max 1/100 (/ (- high low) 2)))
         (side-all (make-array 4 :initial-element 0)) (side-inked (make-array 4 :initial-element 0))
         (longest 0) (run 0) (opening nil))
    (flet ((visit (side inked)
             (incf (aref side-all side))
             (cond (inked (incf (aref side-inked side))
                          (unless opening (setf opening run))
                          (setf longest (max longest run) run 0))
                   (t (incf run))))
           (side-at (x y along)
             ;; 0 above, 1 below, 2 right, 3 left: by the way the edge runs there, or for one at 45 degrees by
             ;; where it lies
             (if (or (plusp along)
                     (and (zerop along) (>= (abs (/ (- y middle-y) half-high)) (abs (/ (- x middle-x) half-wide)))))
                 (if (> y middle-y) 0 1)
                 (if (> x middle-x) 2 3))))
      (loop for shape in shapes
            for area in areas
            for reaches = (side-reaches area (list left low right high) (frame-ink area shapes)
                                                         near)
            for step = (/ 1 (drawn-page-scale (drawn-area-drawn area)))
            for apart = (remove shape shapes)
            do (dolist (sub (if (mark-outline shape)
                                (rest (mark-outline shape))
                                (list (vector (mark-x0 shape) (mark-y0 shape) (mark-x1 shape) (mark-y0 shape)
                                              (mark-x1 shape) (mark-y1 shape) (mark-x0 shape) (mark-y1 shape)))))
                 (loop with n = (length sub)
                       for k from 0 below n by 2
                       for j = (if (>= (+ k 2) n) 0 (+ k 2))
                       do (let* ((x0 (aref sub k)) (y0 (aref sub (1+ k))) (wide (- (aref sub j) x0))
                                 (high (- (aref sub (1+ j)) y0))
                                 (count (max 1 (ceiling (sqrt (+ (expt wide 2) (expt high 2))) step))))
                            (dotimes (i count)
                              (let* ((x (+ x0 (* wide (/ (+ i 1/2) count)))) (y (+ y0 (* high (/ (+ i 1/2) count))))
                                     (side (side-at x y (- (abs wide) (abs high)))))
                                (when (and (drawn-cell (drawn-area-drawn area) x y)
                                           (notany (lambda (other) (inside-outline-p other x y)) apart))
                                  (visit side (= 1 (area-bit area (nth side reaches) x y))))))))
                 ;; the bare stretch at the end of a closed edge goes on into the one it began with
                 (setf longest (max longest (+ run (or opening 0))) run 0 opening nil))))
    (values (and (<= longest (* *edge-gap-most* (reduce #'+ side-all)))
                 (some #'plusp side-inked)
                 (every (lambda (all inked) (or (< all least-side) (>= inked (* *edge-inked-least* all))))
                        side-all side-inked))
            (map 'list (lambda (all inked) (if (plusp all) (/ inked all) 0)) side-all side-inked))))

(defun ink-rings-p (shape runs area)
  "True when the ink in AREA, the DRAWN-AREA round SHAPE, a white shape over
RUNS, grown to close gaps up to *INK-GAP-MOST* points wide, or an eighth of
SHAPE's lesser side when that is less, bounds the pixels that are no ink where
the runs lie under the shape's outline: filled outwards, they do not reach the
edge of the area; or where the runs were, nothing but ink shows. Takes time in
proportion to the pixels of the area."
  (let* ((wide (drawn-area-wide area)) (high (drawn-area-high area)) (ink (drawn-area-ink area))
         ;; a pixel at the least, as an edge may fall between two
         (grow (max 1 (floor (* (min *ink-gap-most* (/ (lesser-side shape) 8))
                                (drawn-page-scale (drawn-area-drawn area)))
                             2)))
         (grown (bits-window (bits-window ink wide high (- grow) grow t nil) wide high (- grow) grow nil nil)))
    (and (bits-reached (bit-not grown)
                       (bit-and (outlines-bits area (list shape)) (boxes-bits area (mapcar #'mark-box runs)))
                       wide high :within t)
         t)))

(defun drawing-ring-cause (check shapes runs)
  "The cause the page as drawn tells for SHAPES, white shapes over RUNS that
may be a drawing's white (DRAWING-CANDIDATE-P), as DRAWN-RING-CAUSE judges
it: :drawing, :field or :undrawn, the second value saying why in words, or
NIL when it tells none, the second value :SOME-SIDES when ink lines some sides
of the shapes, or one is no candidate. The page is drawn at
*PAGE-DRAWN-RESOLUTION*, and only when it tells no cause there is the area
round SHAPES drawn again at *PAGE-DRAWN-FINELY* and judged alike, so that a
ring of fine dots is seen before the shapes are called a strong sign: the
second drawing may give a cause, never take one away. Takes one run of
pdftoppm for the page, or one for each part of a very large page; and with no
cause told, one more for the part of a page SHAPES lie in, shared by the
others near them (PAGE-DRAWN)."
  (when (every (lambda (s) (and (nearly-white-p (mark-colour s)) (drawing-candidate-p check s runs))) shapes)
    (multiple-value-bind (cause why) (drawn-ring-cause check shapes runs *page-drawn-resolution*)
      (if cause
          (values cause why)
          (multiple-value-bind (cause why) (drawn-ring-cause check shapes runs *page-drawn-finely*)
            (values cause (if (stringp why)
                              (format nil "at ~d pixels an inch, as fine dots need, ~a" *page-drawn-finely* why)
                              why)))))))

(defun drawn-ring-cause (check shapes runs resolution)
  "The cause the page of CHECK drawn at RESOLUTION, in pixels an inch, tells
for SHAPES, white shapes over RUNS: :drawing when ink a reader sees, other than
text, frames them, lining their edge together (EDGE-INKED) or ringing each (INK-RINGS-P);
:field when RUNS are light (LIGHT-P), each wholly under a shape, and ink
lines the shapes' lower edge, as a form field's box on its line to write on
lies over the field's grey hint; :undrawn when the page could not be drawn
to see, a second value saying why in words; NIL when it tells none, the second
value :SOME-SIDES when ink lines a side of the shapes but not all."
  (let ((areas '()))
    (dolist (s shapes)
      (multiple-value-bind (area why) (shape-area check s resolution)
        (case area
          ((nil) (return-from drawn-ring-cause nil))
          (:undrawn (return-from drawn-ring-cause (values :undrawn why)))
          (t (push area areas)))))
    (setf areas (nreverse areas))
    (multiple-value-bind (framed shares) (edge-inked shapes areas)
      (cond ((or framed (every (lambda (s area) (ink-rings-p s runs area)) shapes areas)) :drawing)
            ((and (every (lambda (run)
                           (and (light-p (mark-colour run))
                                (some (lambda (s) (box-within-p (mark-box run) (mark-box s))) shapes)))
                         runs)
                  (>= (second (nth-value 1 (edge-inked shapes areas *line-near*))) 3/4))
             :field)
            ((some (lambda (share) (>= share *edge-inked-least*)) shares) (values nil :some-sides))))))

(defun cover-cause (check shapes runs within parts counts orders angle size)
  "The honest cause the drawing shows for SHAPES covering RUNS, text drawn
before them: :background or :turned for a panel over a watermark, told only in a
file as its maker wrote it, :outlined, :labels, :stamp, :form or :map, told in
any file, and :drawing for white shapes ink frames on the page as
drawn, the white of a drawing, :field for a form field's box on its line,
or :undrawn when the page could not be drawn
to see (DRAWING-RING-CAUSE), told in any file; NIL for none, or when the
shapes carry new text set in place of the old. A second value says, for
:undrawn, why in words, and for NIL is :SOME-SIDES when ink lines some sides of
the white shapes. WITHIN gives the marks
within a shape, PARTS the parts of the runs hidden, COUNTS how many of the
page's text runs write each text (TEXT-COUNTS) and ORDERS their RUN-ORDERS,
ANGLE and SIZE their usual turn and size."
  (let ((pdf (page-check-pdf check)) (revision (page-check-revision check)) (marks (page-check-marks check))
        (hidden-parts (or parts (mapcar (lambda (run) (list run 0 1)) runs))))
    (flet ((later-text-p (s test)
             (some (lambda (m) (and (> (mark-order m) (mark-order s)) (funcall test m))) (funcall within s))))
      (let ((why nil))
        (values
          (cond ((some (lambda (s) (later-text-p s (lambda (m) (some (lambda (h) (replacement-p m h)) hidden-parts))))
                       shapes)
                 nil)
                ;; a panel over a watermark carries text of its own, as panels in documents do; told only for a file
                ;; as its maker wrote it, as a text box drawn as made is
                ((and (file-as-written-p pdf revision)
                      (every (lambda (run) (background-run-p run angle size counts orders)) runs)
                      (every (lambda (s) (later-text-p s (lambda (m) (own-text-shows-p m s nil)))) shapes))
                 (if (every (lambda (run) (eq (background-run-p run angle size counts orders) :light)) runs)
                     :background
                     :turned))
                ((some #'outline-shows-p shapes) :outlined)
                ((every (lambda (run) (some (lambda (s) (label-p run s marks)) shapes)) runs) :labels)
                ((every (lambda (run) (every (lambda (s) (stamp-p run s marks)) shapes)) runs) :stamp)
                ((every (lambda (s) (form-field-p runs s marks)) shapes) :form)
                ((every (lambda (run) (every (lambda (s) (map-label-p run s marks counts orders)) shapes)) runs)
                 :map)
                ;; drawn last, the dearest to tell
                ((multiple-value-bind (ring words) (drawing-ring-cause check shapes runs)
                   (setf why words)
                   ring)))
          why)))))

(defparameter *cover-cause-words*
  '((:background . "; the text beneath is a watermark or a background word, light and under all the page's text, ~
                    turned, large or written again and again, under a panel with text of its own: panels lie over ~
                    such words in documents as made, as they do when a watermark is hidden")
    (:turned . "; the text beneath is drawn before all the page's text and turned ~d degrees from it, as a watermark ~
                is, under a panel with text of its own: panels lie over such words in documents as made, as they do ~
                when a watermark is hidden")
    (:outlined . "; the shape is outlined in a colour seen against the page, a callout or label meant to be seen, not ~
                  a patch the colour of the paper")
    (:labels . "; labels laid over one another as a drawing lays them, each a box with its text, the text beneath a ~
                label of its own")
    (:stamp . "; a stamp or note laid across the text, its own text turned against the line beneath, not set along it ~
               as new text in place of old is")
    (:form . "; a form field filled in, as a form flattened into its page draws one: a box with its value over the ~
              line to write on and the hint beside it")
    (:map . "; a label laid on a map, a pill round its own name over names written again and again beneath, laid ~
             down first")
    (:field . "; on the page as drawn, a form field: a white box on a line to write on, over the field's own ~
               light hint, as a form flattened into its page draws one")
    (:drawing . "; on the page as drawn, ink frames the white, as the dark of a drawing, a logo or a seal say, ~
                 frames a white of its own laid over the text")
    (:undrawn . "; the shape may be the white of a drawing, a logo or a seal say, but the page could not be drawn ~
                 to see whether ink frames it: ~a"))
  "What each honest cause COVER-CAUSE names says, after the finding's words:
format controls, the one of :turned taking the angle in degrees.")

(defun cover-rule (made cause kind)
  "The rule of a finding of shapes over text: MADE when drawn as the file was
made, CAUSE the honest cause shown, KIND :covered when the text lies wholly
under the shapes."
  (cond (made (format nil "A filled shape drawn after text, over it, hides that text from the eye but not from the ~
                           file. This one was drawn by the same content stream as the text, with text of its own on it ~
                           as a text box has, in a font kept in the file, in the file's first save, its /ID as its ~
                           maker wrote it, by a program that makes PDFs from documents and with no PDF editor named: ~
                           the document as its program printed it had the shape over the text."))
        ((eq cause :undrawn)
         (format nil "A filled shape drawn after text, over it, hides that text from the eye but not from the file; ~
                      a white one that ink frames on the page as drawn may be a drawing's own white, so one ~
                      that could not be drawn to see is worth a look, not a strong sign."))
        (cause (format nil "A filled shape drawn after text, over it, hides that text from the eye but not from the ~
                            file; how this one lies, as the finding names it, is how documents are drawn as made, so ~
                            it is worth a look, not a strong sign."))
        ((eq kind :covered) (format nil "A filled shape drawn after text, over it, hides that text from the eye but ~
                                         not from the file: every character of it lies wholly under the shape, tested ~
                                         along its own baseline."))
        (t (format nil "A filled shape drawn after text, over a part of it, hides that part from the eye but not from ~
                        the file: the way an editor changes one figure of a line."))))

(defun texts-near (marks entries)
  "The texts among MARKS, a page's, near the white shapes of ENTRIES
\(PAGE-COVERS), seen and not white themselves: what the page is drawn without,
to see what frames those shapes (PAGE-DRAWN), as neither the text a shape is laid
over nor new text set on it or beside it is its frame. Text drawn after the
shapes that holds no letter or figure is not among them: a symbol may be a
drawing's. Text whose colour is not known, as text painted with a pattern, is
among them. Near is within *RUN-BUCKET* points or so of a shape."
  (let ((found (make-hash-table :test 'eq))
        (runs (remove-if-not (lambda (m)
                               (and (eq (mark-kind m) :text) (mark-frame m) (mark-shown m) (not (mark-hidden m))
                                    (not (and (mark-colour m) (nearly-white-p (mark-colour m))))))
                             (coerce marks 'list))))
    (multiple-value-bind (table large) (run-index runs)
      (dolist (shape (remove-duplicates (remove-if-not (lambda (s) (nearly-white-p (mark-colour s)))
                                                       (mapcan (lambda (entry) (copy-list (second entry))) entries))))
        (dolist (run (runs-near table large (- (mark-x0 shape) *run-bucket*) (- (mark-y0 shape) *run-bucket*)
                                (+ (mark-x1 shape) *run-bucket*) (+ (mark-y1 shape) *run-bucket*)))
          (when (or (< (mark-order run) (mark-order shape)) (some #'alphanumericp (mark-text run)))
            (setf (gethash run found) t)))))
    (loop for run being the hash-keys of found collect run)))

(defun check-covered-text (check)
  "Add to CHECK the text its page draws that filled shapes drawn after it
cover (PAGE-COVERS), wholly or in part: a strong sign when a shape is white
and nothing the drawing shows explains it (DRAWN-AS-MADE-P, COVER-CAUSE),
else worth a look."
  (let* ((pdf (page-check-pdf check)) (revision (page-check-revision check)) (page (page-check-page check))
         (p (page-check-number check))
         (framed (remove-if-not #'mark-frame (page-check-texts check)))
         (counts (text-counts framed))
         (orders (run-orders framed counts)))
    (multiple-value-bind (entries within) (page-covers (page-check-marks check))
      (setf (page-check-near check)
            (let ((texts :unread))
              (lambda ()
                (if (eq texts :unread) (setf texts (texts-near (page-check-marks check) entries)) texts))))
      (multiple-value-bind (angle size) (page-text-usual framed)
        (loop for (kind shapes runs part hidden) in entries
              do (let* ((colour (mark-colour (first shapes)))
                        (black (nearly-black-p colour))
                        (later (some (lambda (s) (later-source-p pdf revision s)) shapes))
                        (parts (and (eq kind :partly)
                                    (let ((run (first runs)) (first (position t hidden))
                                          (last (position t hidden :from-end t)))
                                      (list (list run (aref (mark-stops run) (* 2 first))
                                                  (aref (mark-stops run) (1+ (* 2 last))))))))
                        (made (every (lambda (s) (drawn-as-made-p pdf revision s runs (funcall within s) page parts))
                                     shapes))
                        ;; an honest cause the drawing itself shows none for a shape added later
                        (told (and (not (or made later))
                                   (multiple-value-list
                                    (cover-cause check shapes runs within parts counts orders angle size))))
                        (cause (first told))
                        (strength (if (and (nearly-white-p colour) (not made) (not cause)) :strong :look))
                        (why (cond (made (format nil "; drawn with the text as the file was made: a shape over text in ~
                                                      the program the document was written in, as a text box over a ~
                                                      spreadsheet's cell is, or a change made there before the PDF was ~
                                                      made"))
                                   (cause (format nil (cdr (assoc cause *cover-cause-words*))
                                                  (case cause
                                                    (:turned
                                                     (round (reduce #'min runs
                                                                    :key (lambda (run)
                                                                           (nth-value 1 (background-run-p
                                                                                         run angle size counts
                                                                                         orders))))))
                                                    (:undrawn (second told)))))
                                   ((and (eq strength :strong) (eq (second told) :some-sides))
                                    (format nil "; ink lines some of its sides, as rules beside a patch do, but an ~
                                                 honest drawing (a flag, an open comb, a shadow box) can look like ~
                                                 this too: compare the hidden text with the page"))
                                   (t "")))
                        (rule (cover-rule made cause kind)))
                   (if (eq kind :covered)
                       (page-found check strength
                                   (format nil "Text on page ~d is covered by ~a drawn over it~:[~;, added in a later ~
                                                save~]: ~s~:[~; (blacked out: the text is still in the file)~]~a."
                                           p (shapes-words (length shapes) colour) later
                                           (marks-text runs 120) black why)
                                   rule (append shapes runs) :method :text-covered)
                       (let ((run (first runs)))
                         (page-found check strength
                                     (format nil "Text on page ~d is partly covered by ~a drawn over it~:[~;, added in ~
                                                  a later save~]: ~s of ~s~a."
                                             p (shapes-words (length shapes) colour) later part
                                             (shorten-string (mark-text run) 100 :one-line t) why)
                                     rule (append shapes runs)
                                     :details (let ((place (mark-place run)))
                                                (and place (list (format nil "the line is drawn at ~a" place))))
                                     :method :text-covered)))))))))

(defparameter *hidden-letters-least* 3
  "The fewest letters and figures text never seen must hold to be worth a
look (HIDDEN-STRENGTH). Fewer are specks of a text recognition layer, a
mark left by a program, or text of no characters at all, and are noted for
the record. See doc/measures.org.")

(defun hidden-strength (marks strength)
  "How strong a finding of the text MARKS never seen is: STRENGTH, but for
the record when it would be worth a look and MARKS hold fewer than
*HIDDEN-LETTERS-LEAST* letters and figures in all."
  (if (and (eq strength :look)
           (< (loop for m in marks sum (count-if #'alphanumericp (mark-text m))) *hidden-letters-least*))
      :record
      strength))

(defun check-unseen-text (check)
  "Add to CHECK the text its page draws that is never seen: invisible (on a
scan, the text recognition of it, for the record), clipped away, outside
the page, or in a layer that is off."
  (let* ((pdf (page-check-pdf check)) (revision (page-check-revision check)) (page (page-check-page check))
         (p (page-check-number check)) (texts (page-check-texts check))
         (invisible (remove-if-not #'invisible-text-p texts))
         (clipped (remove-if-not #'mark-clipped texts))
         (box (or (page-crop page) (page-media page)))
         (outside (remove-if (lambda (m)
                               (inside-box-p box (/ (+ (mark-x0 m) (mark-x1 m)) 2) (/ (+ (mark-y0 m) (mark-y1 m)) 2) 1))
                             texts))
         (hidden (remove-if-not #'mark-hidden texts)))
    (cond ((null invisible))
          ((page-check-scan check)
           (page-found check :record
                       (format nil "Page ~d is a picture with invisible text over it, as text recognition (OCR) ~
                                    leaves." p)
                       (format nil "Invisible text (render mode 3) over a picture of the whole page is how scanned ~
                                    pages are made searchable.")
                       (list (first invisible))))
          (t
           (page-found check (if (some (lambda (m) (later-source-p pdf revision m)) invisible)
                                 :look
                                 (hidden-strength invisible :look))
                       (format nil "Page ~d holds invisible text: ~s." p (marks-text invisible 120))
                       "Text in render mode 3 or 7 is never drawn: found by searching and copying, never seen."
                       invisible :method :hidden-text :kind :hidden)))
    (when clipped
      (page-found check (hidden-strength clipped :look)
                  (format nil "Text on page ~d lies wholly outside what the page clips to, so it is never seen: ~s."
                          p (marks-text clipped 120))
                  "Text drawn outside the clipping path is cut away." clipped :method :hidden-text :kind :hidden))
    (when outside
      (page-found check (hidden-strength outside :look)
                  (format nil "Text on page ~d lies outside the page: ~s." p (marks-text outside 120))
                  "Text drawn outside the page's crop box (else its media box) is never shown."
                  outside :method :hidden-text :kind :hidden))
    (when hidden
      (page-found check (hidden-strength hidden :look)
                  (format nil "Text on page ~d is in a layer that is off: ~s." p (marks-text hidden 120))
                  "Content tagged with an optional content group that is off as the file opens is not shown."
                  hidden :method :hidden-text :kind :hidden))))

(defun white-text-unseen (check)
  "The white text CHECK's page draws, not invisible, that nothing drawn
before it beneath shows up: no filled shape or picture not white, nor a
shading dark enough that white shows on it, in a layer that is not off."
  (let* ((white (remove-if-not (lambda (m) (and (not (invisible-text-p m)) (nearly-white-p (mark-colour m))))
                               (page-check-texts check)))
         (seen (make-hash-table :test 'eq)))
    (multiple-value-bind (white-by-height white-heights) (by-centre-height white)
      (loop for under across (page-check-marks check)
            for shading = (shading-mark-p under)
            when (and (member (mark-kind under) '(:fill :image)) (not (mark-hidden under))
                      (not (nearly-white-p (mark-colour under)))
                      ;; a shading of a colour not known, or one so light white is lost on it, shows nothing for
                      ;; certain
                      (or (not shading)
                          (and (mark-colour under) (< (lightness (mark-colour under)) *white-text-shows-under*))))
              do (dolist (m (centred-within white-by-height white-heights under))
                   (when (and (< (mark-order under) (mark-order m))
                              ;; a shading paints only where it reaches, not its whole box
                              (or (not shading) (null (mark-outline under))
                                  (covered-point-p (list (make-coverage under))
                                                   (float (/ (+ (mark-x0 m) (mark-x1 m)) 2) 1d0)
                                                   (float (/ (+ (mark-y0 m) (mark-y1 m)) 2) 1d0))))
                     (setf (gethash m seen) t)))))
    (remove-if (lambda (m) (gethash m seen)) white)))

(defun check-faint-text (check)
  "Add to CHECK the white text its page draws on white (WHITE-TEXT-UNSEEN),
and its text under a point tall."
  (let ((p (page-check-number check))
        (white (white-text-unseen check))
        (tiny (remove-if-not (lambda (m) (< (mark-size m) 1)) (page-check-texts check))))
    (when white
      (page-found check
                  (let ((pdf (page-check-pdf check)) (revision (page-check-revision check)))
                    (if (some (lambda (m) (later-source-p pdf revision m)) white) :look (hidden-strength white :look)))
                  (format nil "Page ~d holds white text on a white page, unseen: ~s." p (marks-text white 120))
                  "Text the colour of the page beneath it cannot be seen." white :method :hidden-text :kind :hidden))
    (when tiny
      (page-found check (hidden-strength tiny :look)
                  (format nil "Page ~d holds text too small to read (under 1 pt): ~s." p (marks-text tiny 120))
                  "Text smaller than a point cannot be read on the page." tiny :method :hidden-text :kind :hidden))))

(defparameter *appended-marks-listed* 6
  "How many of the things a content stream appended in a later save draws are
listed with their places in its finding (CHECK-CONTENT-STREAMS), and of the
runs of text set in a font put in later (RUNS-OF-FONT-FILE).")

(defparameter *content-streams-listed* 20
  "How many of a page's content streams are listed with their octets in the
finding that it draws from several (CHECK-CONTENT-STREAMS), those appended
in a later save first.")

(defun check-content-streams (check)
  "Add to CHECK, when its page draws from more than one content stream, a
finding saying so: worth a look when one was appended in a later save,
else for the record. The first *APPENDED-MARKS-LISTED* things an appended
stream draws, itself or through the forms it draws, are listed with the
object whose operators draw each and where it is on the page, and how many
more there are. Things drawn alike by one object are listed once, with how
many times. The octets of the first *CONTENT-STREAMS-LISTED* streams are given,
those appended first."
  (let* ((pdf (page-check-pdf check)) (revision (page-check-revision check)) (page (page-check-page check))
         (p (page-check-number check)) (contents (page-contents page)))
    (when (> (length contents) 1)
      (let* ((written (mapcar (lambda (c) (let ((w (written-in pdf revision c))) (if w (revision-index w) 0)))
                              contents))
             (late (> (reduce #'max written) (reduce #'min written))))
        (push (found (if late :look :record)
                     (format nil "Page ~d draws from ~d content streams~:[~;, one of them appended in a later save: ~
                                  something was laid over the page~]." p (length contents) late)
                     :rule (format nil "A page's /Contents may be an array of streams drawn one after another; a ~
                                        stream added in a later save draws over what was there.")
                     :revision (revision-index revision) :page p :objects contents
                     :details (and late
                                   (let* ((first (reduce #'min written))
                                          (appended (loop for w in written for stream from 0
                                                          when (> w first) collect stream))
                                          (seen (make-hash-table :test 'equal))
                                          (drawn '()))
                                     ;; each line once, with how many times it is drawn, in drawing order
                                     (loop for m across (page-check-marks check)
                                           when (member (mark-stream m) appended)
                                             do (let* ((line (format nil "object ~d draws ~a" (mark-source m)
                                                                     (mark-words page m)))
                                                       (entry (gethash line seen)))
                                                  (if entry
                                                      (incf (cdr entry))
                                                      (push (setf (gethash line seen) (cons line 1)) drawn))))
                                     (setf drawn (nreverse drawn))
                                     (let ((more (reduce #'+ (nthcdr *appended-marks-listed* drawn) :key #'cdr)))
                                       (append (loop for (line . times) in drawn repeat *appended-marks-listed*
                                                     collect (format nil "~a~@[, ~:d times~]" line
                                                                     (and (> times 1) times)))
                                               (and (plusp more) (list (format nil "and ~:d more" more)))))))
                     :evidence (let ((streams (stable-sort (mapcar #'cons contents (copy-list written)) #'>
                                                           :key #'cdr)))
                                 (append (loop for (c . w) in streams repeat *content-streams-listed*
                                               append (cons (format nil "content stream object ~d, written in ~
                                                                         revision ~d" c (1+ w))
                                                            (object-evidence pdf revision c)))
                                         (and (nthcdr *content-streams-listed* streams)
                                              (list (format nil "and ~:d streams more"
                                                            (- (length streams) *content-streams-listed*))))))
                     :method :laid-over)
              (page-check-findings check))))))

(defun font-family-counts (texts &key figures)
  "A table of the font families TEXTS are set in: how many characters each
sets; with FIGURES, T for each family setting a figure."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (m texts table)
      (when (mark-font m)
        (if figures
            (when (some #'digit-char-p (mark-text m))
              (setf (gethash (font-family (mark-font m)) table) t))
            (incf (gethash (font-family (mark-font m)) table 0) (length (mark-text m))))))))

(defparameter *style-words* '("bold" "italic" "oblique" "black" "heavy" "light" "medium" "semi" "demi" "cond" "narrow"
                              "mono" "typewriter" "ocr" "slant")
  "Words in a font's name that say it is a style of a family, set to stand
out: bold, italic, condensed, monospaced, a font for machine reading.")

(defun styled-apart-p (font usual)
  "True when FONT is a style of the family of USUAL, or a face made to stand
out beside it, as a program sets a figure on purpose: FONT's name holds a word
of *STYLE-WORDS* that USUAL's lacks, or both are Computer Modern fonts, which
name their styles in letters (CMR10, CMBX10, CMTI9, CMTT12). A figure retyped
to pass for its line's own is in a plain face that looks like the line's."
  (let ((own (string-downcase (font-base font))) (other (string-downcase (font-base usual))))
    (or (some (lambda (word) (and (search word own) (not (search word other)))) *style-words*)
        (and (uiop:string-prefix-p "cm" own) (uiop:string-prefix-p "cm" other)))))

(defun figure-passes-p (run line)
  "True when RUN, a run of text of LINE in another font than the rest of it,
is set to pass for the line's own: within 15 % of the size most of the
line's other characters have, no more than a tenth of that size off their
baseline, and in a face not styled apart from the font most of them are in
\(STYLED-APART-P). A superscript, a footnote's number or a label is smaller
or raised; a figure set off on purpose is bold, italic or monospaced."
  (let* ((others (remove run line))
         (size (and others (line-usual others #'mark-size)))
         (baseline (and others (line-usual others #'mark-y0)))
         (usual (and others (line-usual (remove nil others :key #'mark-font) #'mark-font))))
    (and size baseline usual (plusp size)
         (< 0.85 (/ (mark-size run) size) 1.18)
         (<= (abs (- (mark-y0 run) baseline)) (* 0.1 size))
         (not (styled-apart-p (mark-font run) usual)))))

(defun line-not-kept (line unkept-characters)
  "The runs of LINE, runs of text on one baseline, that hold a figure and are
set in a font not kept in the file, where the line's other text, three
characters or more, is set in fonts kept in it, and the fonts not kept set
40 characters of the page or fewer in all (UNKEPT-CHARACTERS): a number or
a date written by a program that does not embed, not a program leaving out
the same fonts everywhere."
  (flet ((kept-p (m) (and (mark-font m) (font-embedded (mark-font m)))))
    (when (and (<= unkept-characters 40)
               (>= (reduce #'+ (remove-if-not #'kept-p line) :key #'mark-characters) 3))
      (loop for m in line
            when (and (mark-font m) (not (kept-p m)) (plusp (length (font-base (mark-font m))))
                      (some #'digit-char-p (mark-text m)))
              collect m))))

(defun line-retyped (line font-characters fonts-with-figures)
  "The runs of LINE that are figures in a font of their own, each (MARK
MAIN), MAIN being the family most of the line is set in, when that family
has figures of its own on the page (FONTS-WITH-FIGURES) and the run's font
sets 40 characters of the page or fewer (FONT-CHARACTERS)."
  (let* ((counts (font-family-counts line))
         (total (loop for v being the hash-values of counts sum v))
         (main (loop with best = nil with most = 0 for k being the hash-keys of counts using (hash-value v)
                     when (or (> v most) (and (= v most) best (string< k best)))
                       do (setf best k most v)
                     finally (return best))))
    (when (and main (>= (gethash main counts) (* 0.7 total)) (gethash main fonts-with-figures)
               (>= (count-if #'alphanumericp
                             (format nil "~{~a~}" (mapcar #'mark-text
                                                          (remove main line
                                                                  :key (lambda (m)
                                                                         (and (mark-font m)
                                                                              (font-family (mark-font m))))
                                                                  :test-not #'equal))))
                   (* 0.5 (gethash main counts))))
      (loop for m in line
            for text = (string-trim " " (mark-text m))
            when (and (mark-font m) (string/= (font-family (mark-font m)) main)
                      (plusp (length text)) (<= (length text) 12)
                      (every (lambda (c) (or (digit-char-p c) (find c ".,:/$€£%()+- "))) text)
                      (>= (count-if #'digit-char-p text) (* 0.5 (length (remove #\Space text))))
                      (<= (gethash (font-family (mark-font m)) font-characters 0) 40))
              collect (list m main)))))

(defun lines-set-apart (texts lines)
  "Three values, of the LINES of a page drawing TEXTS: the lines drawn a
character at a time where the rest of the page is not, those whose
characters are spaced apart one by one where the rest is not, and the runs
that are figures retyped in a font of their own (LINE-RETYPED)."
  (let* ((shows (reduce #'+ texts :key #'mark-shows)) (singles (reduce #'+ texts :key #'mark-singles))
         (page-characters (reduce #'+ texts :key #'mark-characters))
         (page-gaps (reduce #'+ texts :key #'mark-wide))
         (font-characters (font-family-counts texts))
         (fonts-with-figures (font-family-counts texts :figures t))
         (one-by-one '()) (spaced '()) (retyped '()))
    (dolist (line lines)
      (let ((line-shows (reduce #'+ line :key #'mark-shows)) (line-singles (reduce #'+ line :key #'mark-singles))
            (line-characters (reduce #'+ line :key #'mark-characters)) (line-gaps (reduce #'+ line :key #'mark-wide)))
        (when (and (>= line-shows 5)
                   (>= line-characters 10)
                   (>= line-singles (* 0.8 line-shows))
                   (>= (- shows line-shows) 5)
                   (< (- singles line-singles) (* 0.3 (- shows line-shows))))
          (push line one-by-one))
        (when (and (>= line-characters 4)
                   (>= line-gaps (* 0.6 line-characters))
                   (>= (- page-characters line-characters) 20)
                   (< (- page-gaps line-gaps) (* 0.25 (- page-characters line-characters))))
          (push line spaced))
        (setf retyped (revappend (line-retyped line font-characters fonts-with-figures) retyped))))
    (values (nreverse one-by-one) (nreverse spaced) (nreverse retyped))))

(defparameter *unlike-run-words*
  '((:size "On page ~d, ~:d run~:p of text ~:*~[~;is~:;are~] in another size than the line around ~:*~[~;it~:;them~], ~
            in the same font: pasted, or retyped to fit."
     "A program sets a line in one size; a few words of the same font a little smaller or larger than their line were ~
      set apart from it."
     "~s at ~,1f pt, its line at ~,1f pt")
    (:weight "On page ~d, ~:d run~:p of text ~:*~[~;is~:;are~] drawn bolder or lighter than the line around ~
              ~:*~[~;it~:;them~]: made to look bold, or pasted."
     "Bold text is set in a bold font; text both filled and outlined (render mode 2) beside text only filled was drawn ~
      heavier another way."
     "~s ~a, its line ~a")
    (:setting "On page ~d, ~:d run~:p of text ~:*~[~;is~:;are~] set narrower or wider than the line around ~
               ~:*~[~;it~:;them~]: squeezed or stretched to fit a gap."
     "Characters squeezed or stretched (a horizontal scale, a text matrix narrowed) unlike the rest of their line were ~
      fitted into a space."
     "~s at ~d % of its width, its line at ~d %")
    (:spacing "On page ~d, ~:d run~:p of text ~:*~[~;has~:;have~] ~:*~[~;its~:;their~] characters spaced unlike the ~
               line around ~:*~[~;it~:;them~]: fitted into a gap."
     "Space added after each character (character spacing) in a few words of a line, not the rest, spreads or packs ~
      them to fit."
     "~s with ~,2f of its size after each character, its line ~,2f")
    (:ink "On page ~d, ~:d run~:p of text ~:*~[~;is~:;are~] in another black than the line around ~:*~[~;it~:;them~]: ~
           pasted from another document, or retyped."
     "A program sets a line's text in one colour; a black or dark grey a little unlike the rest of the line came from ~
      elsewhere."
     "~s in ~a, its line in ~a")
    (:baseline "On page ~d, ~:d run~:p of text ~:*~[~;sits~:;sit~] a little above or below the line around ~
                ~:*~[~;it~:;them~]: placed by hand."
     "A program sets the runs of a line on one baseline; a run of the same size a fraction of a point above or below ~
      it was put there apart."
     "~s ~,2f pt ~:[below~;above~] its line"))
  "For each way a run of text is unlike its line (LINE-UNLIKE), in order:
the words of the finding (a format control of the page and the count), its
rule, and the format control of each run's detail.")

(defun unlike-run-detail (kind control text own usual)
  "The detail of a run of TEXT unlike its line in the way KIND: CONTROL (of
*UNLIKE-RUN-WORDS*) given the run's value OWN and the line's USUAL one, as
each kind shows them."
  (ecase kind
    (:size (format nil control text own usual))
    (:weight (format nil control text (render-mode-words own) (render-mode-words usual)))
    (:setting (format nil control text (round (* 100 own)) (round (* 100 usual))))
    (:spacing (format nil control text own usual))
    (:ink (format nil control text (colour-figures own) (colour-figures usual)))
    (:baseline (format nil control text (abs (- own usual)) (> own usual)))))

(defun check-unlike-runs (check unlike &optional (place (constantly nil)))
  "Add to CHECK, for each way runs of text are unlike their line (UNLIKE,
from LINE-UNLIKE), one finding of those runs; those of them PLACE (a
function of a run) gives :PROSE, in running text or boilerplate, one finding
for the record (PLACE-WORTH-CHANGING)."
  (loop for (kind words rule control) in *unlike-run-words*
        for all = (remove kind unlike :key #'first :test-not #'eq)
        for prose = (remove-if-not (lambda (run) (eq (funcall place (second run)) :prose)) all)
        do (loop for runs in (list (set-difference all prose :test #'eq) prose)
                 for noted in '(nil t)
                 when runs
                   do (page-found check (if noted :record :look)
                                  (format nil "~?~:[~; It lies in running text or boilerplate, where a change would ~
                                               serve no one: for the record.~]"
                                          words (list (page-check-number check) (length runs)) noted)
                                  rule
                                  (mapcar #'second runs)
                                  :kind :layout
                                  :place (cond (noted :prose)
                                               ((some (lambda (run) (eq (funcall place (second run)) :field)) runs)
                                                :field))
                                  :method (ecase kind
                                            ((:size :setting :spacing) :fitted)
                                            ((:weight :ink) :retyped)
                                            (:baseline :placed-by-hand))
                                  :details (loop for (nil m own usual) in runs
                                                 collect (format nil "~a~@[ (~a)~]"
                                                                 (unlike-run-detail kind control
                                                                                    (shorten-string (mark-text m) 60
                                                                                                    :one-line t)
                                                                                    own usual)
                                                                 (mark-place m)))))))

(defun check-text-set-apart (check)
  "Add to CHECK the lines of text its page draws that were set apart from the
rest: drawn a character at a time, spaced one by one, figures in a font of
their own, runs unlike their line, lines a little off the edge the lines
around them keep. Only text that shows is judged: invisible text
\(INVISIBLE-TEXT-P), as text recognition lays over a scan, is set as its
program sets it, and is named, when it is no recognition layer, by
CHECK-UNSEEN-TEXT."
  (let* ((p (page-check-number check))
         (shown (remove-if #'invisible-text-p (page-check-texts check)))
         (lines (page-lines-of shown))
         (unlike (loop for line in lines append (line-unlike line)))
         ;; each run's line, and what that line is to a forger
         (line-of (let ((table (make-hash-table :test 'eq)))
                    (dolist (line lines table)
                      (let ((entry (cons line (place-worth-changing (values (line-text line))))))
                        (dolist (m line) (setf (gethash m table) entry))))))
         (place (lambda (m) (cdr (gethash m line-of)))))
    (flet ((line-words (line) (marks-text line 100)))
      (multiple-value-bind (one-by-one spaced retyped) (lines-set-apart shown lines)
        (when one-by-one
          (page-found check :look
                      (format nil "~:d line~:p on page ~d ~:*~:*~[~;is~:;are~] drawn a character at a time, unlike ~
                                   the rest of the page: retyped, or added by another program."
                              (length one-by-one) p)
                      (format nil "Programs draw a line of text in a few runs; a line drawn character by character ~
                                   where the rest is not was written another way.")
                      (apply #'append one-by-one)
                      :details (mapcar #'line-words one-by-one) :method :retyped :kind :layout))
        (when spaced
          (page-found check :look
                      (format nil "~:d line~:p on page ~d ~:*~:*~[~;is~:;are~] spaced oddly, ~:*~[~;its~:;their~] ~
                                   characters set apart one by one: fitted into a gap."
                              (length spaced) p)
                      (format nil "Characters set apart by moving the text on, nearly one by one, where the rest of ~
                                   the page is not, are how text is fitted into a gap.")
                      (apply #'append spaced)
                      :details (mapcar #'line-words spaced) :method :fitted :kind :layout))
        (let ((passing (remove-if-not (lambda (r) (figure-passes-p (first r) (car (gethash (first r) line-of))))
                                      retyped)))
          (loop for runs in (list passing (set-difference retyped passing :test #'eq))
                for pass in '(t nil)
                when runs
                  do (page-found check :look
                                 (format nil "On page ~d, ~:d figure~:p ~:*~[~;is~:;are~] in another font than the ~
                                              line around ~:*~[~;it~:;them~]~:[~;, at the line's size and on its ~
                                              baseline~]: retyped."
                                         p (length runs) pass)
                                 (format nil "Figures in a font used nowhere else on the page, in a line whose own ~
                                              font has figures of its own, were set apart from it, as a retyped number ~
                                              is.~
                                              ~:[~; A superscript or a label is set smaller or raised; a figure at ~
                                              its line's size on its baseline is set to pass for the line's own.~]"
                                         pass)
                                 (mapcar #'first runs)
                                 :details (loop for (m main) in runs
                                                collect (format nil "~s in ~a, its line in ~a~@[ (~a)~]"
                                                                (mark-text m) (font-base (mark-font m)) main
                                                                (mark-place m)))
                                 :method :retyped :kind (if pass :figure-passing :layout) :place :field)))
        (let* ((characters (reduce #'+ (remove-if (lambda (m) (or (null (mark-font m))
                                                                   (font-embedded (mark-font m))))
                                                         shown)
                                   :key #'mark-characters))
               (unkept (loop for line in lines append (line-not-kept line characters))))
          (when unkept
            (page-found check :look
                        (format nil "On page ~d, ~:d run~:p of text ~:*~[~;is~:;are~] set in a font not kept in the ~
                                     file (~{~a~^, ~}), in ~:*~:*~[~;a line~:;lines~]~* whose other text is set in ~
                                     fonts kept in it: put in by another program."
                                p (length unkept)
                                (remove-duplicates (mapcar (lambda (m) (font-base (mark-font m))) unkept)
                                                   :test #'string=))
                        (format nil "A program that keeps the fonts of a page in the file keeps them all, or leaves ~
                                     out the same few everywhere; a few words of a line in a font left out, where ~
                                     the line's other text is in fonts kept, were set by a program that does not ~
                                     embed, as tools that write over a redaction do.")
                        unkept
                        :details (loop for m in unkept
                                       collect (format nil "~s in ~a~@[ (~a)~]"
                                                       (mark-text m) (font-base (mark-font m)) (mark-place m)))
                        :method :other-program))))
      (check-unlike-runs check unlike place)
      (let* ((all (lines-off-edges lines))
             (prose (remove-if-not (lambda (o) (eq (funcall place (first (second o))) :prose)) all)))
        (loop for off in (list (set-difference all prose :test #'eq) prose)
              for noted in '(nil t)
              when off
                do (page-found check (if noted :record :look)
                               (format nil "On page ~d, ~:d line~:p of text ~:*~[~;is~:;are~] set a little off the ~
                                            edge the lines around ~:*~[~;it~:;them~] keep: placed by hand.~:[~; It ~
                                            lies in running text or boilerplate, where a change would serve no one: ~
                                            for the record.~]"
                                       p (length off) noted)
                               (format nil "A program starts the lines of a block, and ends right-aligned ones, on one ~
                                            edge to a hundredth of a point; a line a fraction of a point off it was ~
                                            placed apart.")
                               (loop for (nil line) in off append line)
                               :details (loop for (side line own usual many) in off
                                              collect (format nil "~s ~:[ends~;starts~] at x ~,2f, ~d other lines at ~
                                                                   ~,2f~@[ (~a)~]"
                                                              (line-text line) (eq side :left) own many usual
                                                              (mark-place (if (eq side :left)
                                                                              (first line)
                                                                              (car (last line))))))
                               :method :placed-by-hand :kind :layout
                               :place (cond (noted :prose)
                                            ((some (lambda (o) (eq (funcall place (first (second o))) :field)) off)
                                             :field))))))))

(defun check-tagged-text (check)
  "Add to CHECK each stretch of text its page draws whose tag says it stands
for other words than show (its /ActualText or /Alt), spaces left aside."
  (let ((groups '()))
    (dolist (m (page-check-texts check))
      (when (mark-actual m)
        (if (and groups (eq (car (first groups)) (mark-actual m)))
            (push m (cdr (first groups)))
            (push (list (mark-actual m) m) groups))))
    (flet ((bare (text) (remove-if (lambda (c) (member (char-code c) '(9 10 13 32 160))) text)))
      (dolist (group groups)
        (let ((shown (format nil "~{~a~}" (mapcar #'mark-text (reverse (cdr group))))))
          (unless (string-equal (bare shown) (bare (car group)))
            (page-found check :look
                        (format nil "On page ~d the text shown, ~s, is tagged as standing for ~s."
                                (page-check-number check)
                                (shorten-string shown 80 :one-line t) (shorten-string (car group) 80 :one-line t))
                        (format nil "A tag's /ActualText or /Alt says what the text it marks stands for; read aloud ~
                                     and copied, it replaces what shows.")
                        (reverse (cdr group)) :method :retyped :kind :layout)))))))

(defun check-typed-on-scan (check)
  "Add to CHECK, when its page is one picture, the visible text drawn over
that picture."
  (let ((scan (page-check-scan check)))
    (when scan
      (let ((visible (remove-if (lambda (m) (or (invisible-text-p m) (< (mark-order m) (mark-order scan))))
                                (page-check-texts check))))
        (when visible
          (page-found check :look
                      (format nil "Page ~d is one picture with text drawn over it: ~s; typed onto a scan."
                              (page-check-number check) (marks-text visible 120))
                      (format nil "A page that is a picture of a whole page holds no text of its own; visible text ~
                                   over it was laid on afterwards.")
                      (cons scan visible) :method :typed-on-scan :kind :typed-on-scan))))))

(defparameter *page-content-checks*
  '((check-covered-text "text covered") (check-unseen-text "text unseen") (check-faint-text "faint text")
    (check-content-streams "content appended") (check-text-set-apart "text set apart")
    (check-drawn-pitch "text drawn a character at a time") (check-column-fonts "fonts of a column")
    (check-tagged-text "tagged text") (check-typed-on-scan "text typed on a scan")
    (check-chat-traces "chatbot traces") (check-figures "check digits and totals")
    (check-text-dates "dates of the page"))
  "The checks of one page's content (CHECK-PAGE-CONTENT) in the order they
run, each (FUNCTION WORDS): FUNCTION, given the PAGE-CHECK; WORDS, what it
looks for, named when it cannot finish.")

(defparameter *layout-habit-most* 2
  "The most lines, runs and figures of text set apart from the rest a file's
pages may name in all for each to stay worth a look (LAYOUT-HABIT); a file
naming more sets text so by habit, and they join one note for the record.
See doc/measures.org.")

(defun layout-finding-p (finding)
  "True when FINDING, of the pages' content, names text set apart from the
rest by how it is set, in a way programs set text too (its kind is
:LAYOUT): placed off its line or edge, fitted, or retyped. A figure in
another font set to pass for its line's own (FIGURE-PASSES-P), and a cell
in another font at its column's size, are of the kind :FIGURE-PASSING and
are not among them."
  (and (eq (finding-strength finding) :look) (eq (finding-kind finding) :layout)
       (member (finding-method finding) '(:placed-by-hand :fitted :retyped))))

(defun layout-habit (findings)
  "FINDINGS of a file's pages' content (CHECK-PAGE-CONTENT), those of text
set apart by how it is set (LAYOUT-FINDING-P) put together in one finding
for the record when they name more than *LAYOUT-HABIT-MOST* lines, runs or
figures in all: then it is how the file's writer sets its text, the count
and the pages said once, each finding's words and details kept in it.
Figures in another font set to pass for their line's own (the kind
:FIGURE-PASSING) are not counted among them, and are put with them only
when they stand on more than one page of the file: a forger sets a few
figures of one page again, a program sets its section numbers and years in
another font on page after page."
  (flet ((named (findings) (reduce #'+ findings :key (lambda (f) (max 1 (length (finding-details f)))))))
    (let* ((set-apart (remove-if-not #'layout-finding-p findings))
           (passing (remove-if-not (lambda (f) (eq (finding-kind f) :figure-passing)) findings))
           (layout (append (and (> (named set-apart) *layout-habit-most*) set-apart)
                           (and (rest (remove-duplicates (mapcar #'finding-page passing))) passing)))
           (count (named layout)))
      (if (null layout)
          findings
          (let ((pages (sort (remove-duplicates (remove nil (mapcar #'finding-page layout))) #'<)))
            (append (remove-if (lambda (f) (member f layout :test #'eq)) findings)
                    (list (found :record
                               (format nil "The file sets ~:d lines, runs or figures of its text apart from the rest, ~
                                            on ~a: how the program that wrote it sets text, for the record."
                                       count (pages-words pages :ranges t))
                               :rule (format nil "A program sets the runs of a line on one baseline and in one size, ~
                                                  and lines on one edge, to a hundredth of a point; a run or a line ~
                                                  set apart was set another way. A forger changes a figure or a ~
                                                  line, but a file that sets more than ~d so is set by a program ~
                                                  that does: a manual, a font sample or a table. The findings are ~
                                                  kept here, each with its place."
                                             *layout-habit-most*)
                               :revision (finding-revision (first layout)) :page (first pages)
                               :objects (remove-duplicates (loop for f in layout append (finding-objects f)))
                               :details (loop for f in layout
                                              collect (format nil "page ~d: ~a" (finding-page f) (finding-words f))
                                              append (finding-details f))
                               :evidence (loop for f in layout for e = (finding-evidence f)
                                               repeat 4 append e)))))))))

(defun check-page-content (pdf revision page)
  "The signs in what PAGE of REVISION draws: text covered by shapes, invisible,
clipped away, outside the page, white or tiny text, content appended later, text
drawn a character at a time or in a font of its own, figures placed unlike their
font's widths, cells of a table set apart from their column, tagged text unlike
what shows, a page that is one picture with text over it, words a chatbot leaves
in text pasted from it, numbers whose check digit fails, totals that do not add
up and dates later than the file. A picture covering 85 % of the page or more is
a scan, and invisible text over it the text recognition of it, for the record.
Each check runs apart: one that fails on what the file holds adds that it could
not finish and leaves the findings of the others standing."
  (job-check-stop)
  (multiple-value-bind (marks problems spellings strokes) (marks-of pdf revision page)
    (declare (ignore problems spellings))
    (let* ((page-area (* (- (third (page-media page)) (first (page-media page)))
                         (- (fourth (page-media page)) (second (page-media page)))))
           (scan (and (plusp page-area)
                      (find-if (lambda (m) (and (eq (mark-kind m) :image) (>= (mark-area m) (* 0.85 page-area))))
                               marks)))
           (check (make-page-check pdf revision page marks
                                   (remove-if-not (lambda (m) (eq (mark-kind m) :text)) (coerce marks 'list))
                                   (1+ (page-index page)) scan)))
      (setf (page-check-strokes check) strokes)
      (loop for (each words) in *page-content-checks*
            do (guarding-item ((page-check-findings check) "~a on page ~d" words (page-check-number check))
                 (funcall each check)))
      (page-check-findings check))))

(defun font-maker-key (base)
  "BASE, a font's name without its subset tag, as two values. The first is what
is the same for every maker's name of its family (arial for ArialMT, Arial,Bold
and Arial-BoldMT; liberationsans for LiberationSans and Liberation Sans
Regular), the second how the name was made: \"MT\" when it ends so, as Monotype
names its fonts (ArialMT, Arial-BoldMT, TimesNewRomanPSMT), \"words\" when it is
the font's full name in words with spaces, as a program writes that embeds a
font it found on the machine under the name the font gives itself (Liberation
Sans Regular), else \"\" (Arial, Arial,Bold, LiberationSans)."
  (let* ((words (and (find #\Space base) t))
         (base (if words
                   (let ((joined (remove #\Space base)))
                     (if (uiop:string-suffix-p (string-downcase joined) "regular")
                         (subseq joined 0 (- (length joined) 7))
                         joined))
                   base))
         (cut (position-if (lambda (c) (find c ",-")) base))
         (key (string-downcase (subseq base 0 (or cut (length base))))))
    (dolist (suffix '("psmt" "mt" "ps"))
      (when (and (> (length key) (+ 2 (length suffix))) (uiop:string-suffix-p key suffix))
        (setf key (subseq key 0 (- (length key) (length suffix))))
        (return)))
    (values key (cond (words "words") ((uiop:string-suffix-p (string-downcase base) "mt") "MT") (t "")))))

(defconstant +seconds-1900-to-1904+ (* 4 365 86400)
  "Seconds from 1900 to 1904, where a TrueType font's dates count from.")

(defun font-file-dates (pdf revision font)
  "When FONT's file kept in the PDF says it was made and last changed, as two
universal times, from the head table of a TrueType or OpenType font; NIL for
none, a font file of another kind (a Type 1 or bare CFF font has no dates),
or dates that cannot be (before 1985 or after now)."
  (let* ((data (font-program pdf revision font))
         (at (sfnt-table data "head")))
    (when (and at (<= (+ at 36) (length data)))
      (flet ((u64 (k) (loop for i below 8 sum (ash (aref data (+ k i)) (* 8 (- 7 i))))))
        (let ((made (+ (u64 (+ at 20)) +seconds-1900-to-1904+))
              (changed (+ (u64 (+ at 28)) +seconds-1900-to-1904+))
              (earliest (encode-universal-time 0 0 0 1 1 1985 0)))
          (when (<= earliest changed (get-universal-time))
            (values (and (<= earliest made (get-universal-time)) made) changed)))))))

(defun plain-text-p (text)
  "True when TEXT holds a letter or figure and nothing but the letters A to Z
and a to z, figures, spaces and the marks of amounts and dates: what every
subset of a font for Latin text has room for in its first encoding."
  (and (some #'alphanumericp text)
       (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c " .,:;/-()%$+")))
              text)))

(defun subsets-set-into-lines (pdf revision base)
  "The runs of plain text (PLAIN-TEXT-P) REVISION's pages show that are set
in one subset of the font BASE and stand in a line with plain text in another
subset of it kept in the same form (FONT-SUBTYPE): each (PAGE-NUMBER WORDS),
WORDS naming the run and its place (MARK-WORDS); of two subsets in a line,
the runs of the one that sets fewer characters there. A program that splits
one font over several subsets does so for characters its first encoding has
no room for (a Type 1 font of more than 256 glyphs, a simple and a composite
font); plain letters and figures in a second subset, in a line of the first,
were embedded apart. NIL for none."
  (loop for page in (pages-of pdf revision)
        for texts = (remove-if-not (lambda (m)
                                     (and (eq (mark-kind m) :text) (mark-font m) (font-subset (mark-font m))
                                          (not (invisible-text-p m)) (string= (font-base (mark-font m)) base)
                                          (plain-text-p (mark-text m))))
                                   (coerce (marks-of pdf revision page) 'list))
        append (loop for line in (page-lines-of texts)
                     append (flet ((characters (subset)
                                     (loop for m in line
                                           when (string= (font-subset (mark-font m)) subset)
                                             sum (mark-characters m))))
                              (loop for m in line
                                    for font = (mark-font m)
                                    when (some (lambda (o)
                                                 (let ((other (mark-font o)))
                                                   (and (string/= (font-subset other) (font-subset font))
                                                        (equal (font-subtype other) (font-subtype font))
                                                        (< (characters (font-subset font))
                                                           (characters (font-subset other))))))
                                               line)
                                      collect (list (1+ (page-index page)) (mark-words page m)))))))

(defun shown-runs (pdf revision page font-p)
  "The runs of text PAGE of REVISION shows, in the order drawn, in a font
FONT-P is true of: visible, and more than spaces."
  (loop for m across (marks-of pdf revision page)
        when (and (eq (mark-kind m) :text) (mark-font m) (not (invisible-text-p m))
                  (funcall font-p (mark-font m))
                  (plusp (length (string-trim " " (mark-text m)))))
          collect m))

(defun runs-of-font-file (pdf revision file)
  "Lines for a finding's details naming the runs of text REVISION's pages
show in a font whose file kept in the PDF is FILE (a reference), each with
its page and place (MARK-WORDS): the first *APPENDED-MARKS-LISTED*, then how
many more; and as a second value the pages that show any, numbers from 1."
  (let ((lines '()) (pages '()) (count 0))
    (dolist (page (pages-of pdf revision))
      (job-check-stop)
      (when (some (lambda (entry) (equal (font-file (font-of pdf revision (cdr entry))) file))
                  (page-font-entries pdf revision page))
        (let ((runs (shown-runs pdf revision page (lambda (font) (equal (font-file font) file)))))
          (when runs (push (1+ (page-index page)) pages))
          (dolist (m runs)
            (when (<= (incf count) *appended-marks-listed*)
              (push (format nil "page ~d, set in it: ~a" (1+ (page-index page)) (mark-words page m)) lines))))))
    (values (append (nreverse lines)
                    (and (> count *appended-marks-listed*)
                         (list (format nil "and ~:d more" (- count *appended-marks-listed*)))))
            (nreverse pages))))

(defun runs-of-least-font (pdf revision page bases &optional (most 8))
  "Lines for a finding's details naming the runs of text PAGE of REVISION
shows in the fonts named BASES (names without subset tags) but the one that
sets the most characters there, each with its place (MARK-WORDS), MOST of
them at most: the text the other program set. NIL when none of them shows
text, or two set the most alike."
  (let ((runs (make-hash-table :test 'equal)))
    (dolist (m (shown-runs pdf revision page (lambda (font) (member (font-base font) bases :test #'string=))))
      (push m (gethash (font-base (mark-font m)) runs)))
    (let ((counts (sort (loop for base in (remove-duplicates bases :test #'string=)
                              collect (cons (reduce #'+ (gethash base runs) :key #'mark-characters) base))
                        #'> :key #'car)))
      (when (and (rest counts) (> (car (first counts)) (car (second counts))))
        (loop for m in (loop for (nil . base) in (rest counts) append (reverse (gethash base runs)))
              repeat most
              collect (mark-words page m))))))

(defun numbered-tag-p (tag)
  "True when TAG, a font subset's six letters, is one a program gives that
numbers its subsets from BAAAAA on, as LibreOffice and OpenOffice do
\(BAAAAA, CAAAAA ... ZAAAAA, ABAAAA): its last four letters are A. A tag of
letters drawn at random is one in half a million times."
  (and (= (length tag) 6) (every (lambda (c) (char= c #\A)) (subseq tag 2))))

(defparameter *maker-subset-tags*
  '(("libreoffice" numbered-tag-p "BAAAAA, CAAAAA and on") ("openoffice" numbered-tag-p "BAAAAA, CAAAAA and on"))
  "How programs that make PDFs tag the font subsets they embed, each (WORDS
TEST HOW): a file naming WORDS as its producer whose pages use a subset
tagged otherwise than TEST, a function of the tag, allows was not all
written by that program; HOW says the program's way in words. See
doc/measures.org.")

(defun subset-tag-findings (pdf revision faces)
  "The findings of how the fonts of REVISION's pages are tagged, FACES being a
table of each font name without its tag to its uses, each (FONT PAGE-NUMBER NAME
OBJECT-NUMBER). They are subsets tagged as the producer the file names does not
tag its own (*MAKER-SUBSET-TAGS*), and a numbered tag (NUMBERED-TAG-P) given
twice, to two fonts or to two copies of one, which a program numbering its
subsets does only in separate runs, as in pages joined from more than one file."
  (let ((producer (string-downcase (or (info-text pdf revision "/Producer") "")))
        (tagged (make-hash-table :test 'equal))
        (out '()))
    (loop for base being the hash-keys of faces using (hash-value uses)
          do (loop for (font page nil number) in uses
                   when (and (font-subset font) number)
                     do (pushnew (list base page number (font-file font))
                                 (gethash (font-subset font) tagged)
                                 :test #'equal)))
    (let ((tags (sort (loop for tag being the hash-keys of tagged collect tag) #'string<)))
      (loop for (words test how) in *maker-subset-tags*
            for other = (and (search words producer) (remove-if test tags))
            when other
              do (push (found :look
                              (format nil "The file names ~a as its producer, but ~:d of the font subsets its pages ~
                                           use ~:*~[~;is~:;are~] not tagged as that program tags its own (~{~a~^, ~}): ~
                                           the pages were written by another program, and the producer's name kept ~
                                           or set."
                                      (info-text pdf revision "/Producer") (length other)
                                      (loop for tag in other repeat 6
                                            collect (format nil "~a+~a" tag (first (first (gethash tag tagged))))))
                              :rule (format nil "A program tags each font subset it embeds in a way of its own (~a for ~
                                                 this one); a file that names it as producer and holds subsets tagged ~
                                                 otherwise had its pages written by another program."
                                            how)
                              :revision (revision-index revision)
                              :objects (loop for tag in other append (mapcar #'third (gethash tag tagged)))
                              :evidence (append (let ((number (nth-value 1 (info-of pdf revision))))
                                                  (and number (key-evidence pdf revision number "/Producer")))
                                                (loop for tag in other repeat 4
                                                      append (key-evidence pdf revision
                                                                           (third (first (gethash tag tagged)))
                                                                           "/BaseFont")))
                              :method :metadata-edited)
                       out)
                 (return))
      (dolist (tag tags)
        (let* ((uses (sort (copy-list (gethash tag tagged)) #'< :key #'second))
               (first-use (first uses))
               (same-p (lambda (use)
                         (and (string= (first use) (first first-use)) (equal (fourth use) (fourth first-use)))))
               (others (remove-if same-p uses)))
          (when (and (numbered-tag-p tag) others)
            (let* ((own-pages (remove-duplicates (mapcar #'second (remove-if-not same-p uses))))
                   (other-pages (remove-duplicates (mapcar #'second others)))
                   (apart (if (< (length own-pages) (length other-pages)) own-pages other-pages)))
              (push (found :look
                           (format nil "The subset tag ~a is given twice, to ~a on ~a and to ~a on ~a: a program that ~
                                        numbers its subsets gives each number once in a file, so the pages were ~
                                        written in separate runs and joined, or a page was put in from another file."
                                   tag (first first-use) (pages-words own-pages :ranges t)
                                   (first (first others)) (pages-words other-pages :ranges t))
                           :rule (concatenate 'string "LibreOffice and OpenOffice number the font subsets of a file "
                                                      "BAAAAA, CAAAAA and on, each once; the same number before two "
                                                      "fonts, or before two copies of one font kept apart, comes from "
                                                      "two exports.")
                           :revision (revision-index revision) :page (first apart)
                           :details (loop for (base page number) in uses
                                          collect (format nil "page ~d: ~a+~a (object ~d)" page tag base number))
                           :objects (mapcar #'third uses)
                           :evidence (loop for use in (list first-use (first others))
                                           append (key-evidence pdf revision (third use) "/BaseFont"))
                           :method :pages-changed)
                    out)
              (return))))))
    out))

(defun check-fonts (pdf revision)
  "One face in several subsets, one face both embedded and not, one family
named by two makers on a page, and a font kept in the file changed after the
document was made: more than a day after, so that a font dated in another
time zone than the document is not named."
  (let ((faces (make-hash-table :test 'equal)) (out '()))
    ;; one family named two ways on a page
    (dolist (page (pages-of pdf revision))
      (let ((spellings (make-hash-table :test 'equal)))
        (loop for (name . value) in (page-font-entries pdf revision page :forms :when-none)
              do (let ((font (font-of pdf revision value)))
                   (when (plusp (length (font-base font)))
                     (multiple-value-bind (key spelling) (font-maker-key (font-base font))
                       (pushnew (list spelling (font-base font) name value) (gethash key spellings)
                                :test #'equal :key #'first)))))
        (loop for key in (sort (loop for k being the hash-keys of spellings collect k) #'string<)
              for uses = (reverse (gethash key spellings))
              when (> (length uses) 1)
                do (push (found :look (format nil "On page ~d one font is named the ways two programs name it (~{~a~^, ~
                                                   ~}): text set by another program."
                                              (1+ (page-index page)) (mapcar #'second uses))
                                :rule (concatenate 'string "A program names a font one way throughout (ArialMT, "
                                                           "Arial-BoldMT); the same family named another way (Arial, "
                                                           "Arial,Bold) on the same page was written by another.")
                                :revision (revision-index revision) :page (1+ (page-index page))
                                :details (append (loop for (nil base name) in uses
                                                       collect (format nil "~a as ~a" (subseq name 1) base))
                                                 (runs-of-least-font pdf revision page (mapcar #'second uses)))
                                :objects (remove nil
                                                 (mapcar
                                                   (lambda (u) (and (pdf-ref-p (fourth u)) (second (fourth u))))
                                                   uses))
                                :evidence (loop for u in uses
                                                when (pdf-ref-p (fourth u))
                                                append (key-evidence pdf revision (second (fourth u)) "/BaseFont"))
                                :method :other-program)
                         out))))
    ;; a font kept in the file changed after the document was made
    (let ((made (date-of (info-text pdf revision "/CreationDate"))) (seen (make-hash-table :test 'equal)))
      (when made
        (dolist (page (pages-of pdf revision))
          (loop for (nil . value) in (page-font-entries pdf revision page)
                do (let ((font (font-of pdf revision value)))
                     (when (and (font-file font) (not (gethash (font-file font) seen)))
                       (setf (gethash (font-file font) seen) t)
                       (let ((changed (nth-value 1 (font-file-dates pdf revision font))))
                         (when (and changed (> changed (+ made 86400)))
                           (multiple-value-bind (runs shown) (runs-of-font-file pdf revision (font-file font))
                             (push (found :look (format nil "The font ~a kept in the file was last changed ~a, after ~
                                                               the document was made (~a): it was put in later."
                                                          (font-base font) (utc-time-words changed)
                                                          (utc-time-words made))
                                          :rule (concatenate 'string "A program embeds a font as it writes the "
                                                                     "document, and many date the subset they make "
                                                                     "then; a font changed after the document's "
                                                                     "creation date was embedded by a later edit, or "
                                                                     "that date was set back.")
                                          :revision (revision-index revision)
                                          :page (or (first shown) (1+ (page-index page)))
                                          :tally (and shown (list nil nil shown))
                                          :details runs
                                          :objects (list (second (font-file font)))
                                          :evidence (append (let ((number (nth-value 1 (info-of pdf revision))))
                                                              (and number
                                                                   (key-evidence pdf revision number "/CreationDate")))
                                                            (object-evidence pdf revision
                                                                             (second (font-file font))))
                                          :method :font-added)
                                   out))))))))))
    (dolist (page (pages-of pdf revision))
      (loop for (name . value) in (page-font-entries pdf revision page :forms :when-none)
            do (let ((font (font-of pdf revision value)))
                 (when (plusp (length (font-base font)))
                   (push (list font (1+ (page-index page)) name (pdf-ref-p value)) (gethash (font-base font) faces))))))
    (dolist (base (sort (loop for k being the hash-keys of faces collect k) #'string<))
      (let* ((uses (reverse (gethash base faces)))
             (subsets (remove-duplicates
                        (remove nil (mapcar (lambda (u) (font-subset (first u))) uses))
                        :test #'string=))
             (embedded (remove-duplicates (mapcar (lambda (u) (font-embedded (first u))) uses))))
        (flet ((evidence ()
                 (loop for (font nil nil number) in (remove-duplicates uses :key #'fourth) repeat 6
                       when number
                       append (or (key-evidence pdf revision number "/BaseFont")
                                  (object-evidence pdf revision number)))))
          (when (> (length subsets) 1)
            (let ((set-in (subsets-set-into-lines pdf revision base)))
              (push (found (if set-in :look :record)
                           (format nil "The font ~a is in the file as ~d subsets (~{~a+~a~^, ~})~:[: embedded part by ~
                                        part, as office programs, form designers and programs that print to PDF ~
                                        embed a font, or pages joined. No line sets plain words or figures in two ~
                                        of them: for the record.~;, and ~:*~:d run~:p of plain words or figures ~
                                        ~:*~[~;stands~:;stand~] in a line set in another of them: set into the ~
                                        line at another time or by another program.~]"
                                   base (length subsets) (loop for s in subsets append (list s base))
                                   (and set-in (length set-in)))
                           :rule (concatenate 'string "A program embeds a font as subsets tagged ABCDEF+Name, and may "
                                                      "split one font over several, each for other text or other "
                                                      "characters its first encoding has no room for. Plain letters "
                                                      "and figures of a line in a second subset of the same form "
                                                      "were embedded apart.")
                           :revision (revision-index revision)
                           :page (and set-in (first (first set-in)))
                           :details (append (loop for (font page name) in uses
                                                  collect (format nil "page ~d: ~a as ~:[~a~;~:*~a+~a~]"
                                                                  page
                                                                  (subseq name 1)
                                                                  (font-subset font)
                                                                  base))
                                            (loop for (number words) in set-in
                                                  collect (format nil "page ~d: ~a" number words)))
                           :objects (remove nil (remove-duplicates (mapcar #'fourth uses)))
                           :evidence (evidence) :method :font-added :kind (and set-in :font-subsets))
                    out)))
          (when (> (length embedded) 1)
            (push (found (if
                           (= 1
                              (length (remove-duplicates
                                        (mapcar (lambda (u) (font-subtype (first u))) uses)
                                        :test #'equal)))
                           :look :record)
                         (format nil "The font ~a is embedded on some pages and not on others: text added by another ~
                                      program, or ~:*~a written two ways by one (a simple and a composite font)." base)
                         :rule "One program writing one document embeds a font everywhere or nowhere."
                         :revision (revision-index revision)
                         :details (loop for (font page name) in uses
                                        collect (format nil "page ~d: ~a ~:[not embedded~;embedded~]"
                                                        page
                                                        (subseq name 1)
                                                        (font-embedded font)))
                         :objects (remove nil (remove-duplicates (mapcar #'fourth uses)))
                         :evidence (evidence) :method :font-added)
                  out)))))
    (append (subset-tag-findings pdf revision faces) out)))
