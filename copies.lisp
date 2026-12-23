;;;; copies.lisp --- Characters copied within a scan: prints of a character too alike to be prints.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; No scanner draws a character twice alike. The characters of the scanned
;;;; pages are cut apart, measured for grain and set beside the others of their
;;;; shape; those sharing pixels the same, or nearer than prints of one character
;;;; are, are named as copies.

(in-package #:palimpsest)

(defstruct (copy-group (:type list) (:constructor nil) (:copier nil) (:predicate nil))
  "A group of copies as COPIED-GLYPHS gives it, the list
\((GLYPH...) DIFFERENCE BLOCK ALIKE STRENGTH WHY LAID), read by name."
  glyphs difference block alike strength why laid)

(defstruct (likeness-entry (:type list) (:constructor nil) (:copier nil) (:predicate nil) (:conc-name likeness-))
  "What PICTURE-LIKENESS gives of one scanned picture, the list
\((PICTURE . PAGE) ALIKE CHARACTERS SAMPLED NEAR MIDDLE SHARES UNEVEN), read by
name."
  key alike characters sampled near middle shares uneven)

;;; Characters copied within a scan

(defparameter *glyph-least-shape* 1/3
  "The least shape a character must have for the likeness of its ink alone
to another's to tell a copy (SHAPELESS-GLYPH-P): how many times its rows
and columns cross its ink more than once, over its width and height
together.")

(defun glyph-crossings (glyph)
  "How much shape GLYPH has: of each row and each column of its box, how
many times more than once it crosses the character's ink (darker than
halfway from its lightest grey to its darkest, GLYPH-INK-LEVEL), over its
width and height together. A stroke alone (l, I, a dash, a bar) crosses
each once, 0; i, j, r, t, f, 1, 7, L and T a little, 0.3 at most; c, v
and the rounder letters and figures 0.4 and more, 8, g and B about 1."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph))
         (w (glyph-box-width glyph)) (h (glyph-box-height glyph))
         (ink (car (svref (glyph-inks glyph) 0))) (more 0))
    (declare (type grey-pixels pixels) (type fixnum across w h ink more))
    (flet ((ink-p (i j) (< (aref pixels (+ (* (+ 2 j) across) 2 i)) ink)))
      (dotimes (j h)
        (let ((runs 0) (was nil))
          (declare (type fixnum runs))
          (dotimes (i w) (let ((now (ink-p i j))) (when (and now (not was)) (incf runs)) (setf was now)))
          (incf more (max 0 (1- runs)))))
      (dotimes (i w)
        (let ((runs 0) (was nil))
          (declare (type fixnum runs))
          (dotimes (j h) (let ((now (ink-p i j))) (when (and now (not was)) (incf runs)) (setf was now)))
          (incf more (max 0 (1- runs))))))
    (/ more (max 1 (+ w h)))))

(defun shapeless-glyph-p (glyph)
  "True when GLYPH has too little shape (GLYPH-CROSSINGS under
*GLYPH-LEAST-SHAPE*) for the likeness of its ink alone to another's to tell
a copy from a print: strokes alone come alike by chance."
  (< (glyph-crossings glyph) *glyph-least-shape*))

(defun rule-piece-p (glyph tallest &optional typical)
  "True when GLYPH is no character but a piece of a rule or a frame. That
is so when it is taller by half than TALLEST, the height of the page's
taller characters (UPPER-HEIGHT). It is so when it is five times as tall
as it is wide or more. It is so when it is taller by a tenth than TALLEST
and three times as tall as it is wide or more, as no l, I or 1 is. And it
is so when it is three times as wide as it is tall or more and wider by
half than TYPICAL, how wide the page's characters typically are
\(TYPICAL-WIDTH). Such a mark is a bar standing or lying, or a rule's
remains. A hyphen, a minus sign or a dash is narrower, and a character."
  (let ((w (glyph-box-width glyph)) (h (glyph-box-height glyph)))
    (or (and tallest (> h (* 3/2 tallest)))
        (>= h (* 5 w))
        (and tallest (> h (* 11/10 tallest)) (>= h (* 3 w)))
        (and typical (>= w (* 3 h)) (> w (* 3/2 typical))))))

(defun glyph-ring-distance (a b)
  "How unlike the characters A and B (GLYPHs) are over their boxes and the
two pixels of paper round them (GLYPH-CUT), set together at their boxes'
top left corners: the root of the mean squared difference of their grey
levels, over what both cuts hold. A character copied with the paper about
it keeps that paper; two prints of a stroke have paper of their own."
  (let* ((pa (glyph-pixels a)) (pb (glyph-pixels b)) (wa (glyph-width a)) (wb (glyph-width b))
         (w (min wa wb)) (h (min (floor (length pa) wa) (floor (length pb) wb))) (sum 0))
    (declare (type grey-pixels pa pb) (type fixnum wa wb w h) (type (integer 0) sum))
    (dotimes (j h)
      (dotimes (i w)
        (let ((d (- (aref pa (+ (* j wa) i)) (aref pb (+ (* j wb) i))))) (incf sum (* d d)))))
    (sqrt (/ sum (max 1 (* w h))))))

(defun glyph-distance (a b limit)
  "How unlike the characters A and B (GLYPHs) are in their ink. It is the mean
of the squared differences of their grey levels over the pixels inked in either
\(darker than halfway from A's lightest to its darkest). The narrower set is laid
along the wider, from a pixel before its left edge to a pixel past its right,
and a pixel higher and lower too (their tops alike within a pixel, as one
character's are), so that A beside B and B beside A are measured alike. The
closest way counts, so a character copied with a sliver of its neighbour is
found in its copy. The paper about them is left out: a copy laid with a Darken
blend keeps its ink, not its paper. So is ink the scanner clipped in both, as
dark as or darker than each one's GLYPH-CLIPPED: it is one grey in every print,
and would make any two prints alike. NIL when no way of setting them together
comes under LIMIT. As a second value, true, but NIL (with NIL for the
first) when some way of setting them together leaves fewer than 20 pixels
once the clipped ink is set aside (as few as a character's least ink,
WORD-GLYPHS). The two cannot then be told apart, and are not judged. As a
third value, how many pixels the closest way counted, and as a fourth how
many of those were the same grey in both."
  (when (> (glyph-box-width a) (glyph-box-width b)) (rotatef a b))
  (let* ((w (+ (glyph-box-width a) 2))
         (h (+ (min (glyph-box-height a) (glyph-box-height b)) 2))
         (wider (- (glyph-box-width b) (glyph-box-width a)))
         (pa (glyph-pixels a)) (pb (glyph-pixels b)) (wa (glyph-width a)) (wb (glyph-width b))
         (ca (glyph-clipped a)) (cb (glyph-clipped b)) (both-clipped (and (>= ca 0) (>= cb 0)))
         (ink 0) (most 0) (best nil) (counted 0) (same-counted 0))
    (declare (type grey-pixels pa pb) (type fixnum w h wider wa wb ca cb ink most counted same-counted)
             (optimize speed))
    ;; within each one's cut (GLYPH-CUT) its box begins two pixels in; A's window from a pixel before it
    (unless (<= (* (+ 1 h) wa) (length pa))
      (return-from glyph-distance (values nil t)))
    (let* ((k (- h (glyph-box-height a) 1))
           (level (if (<= 0 k 1) (svref (glyph-inks a) k) (glyph-ink-level a h))))
      (setf ink (car level) most (cdr level)))
    ;; no comparison counts more pixels than both hold ink: a bound to stop early by
    (incf most (aref (the (simple-array (unsigned-byte 32) (17)) (glyph-darker b)) (min 16 (1+ (ash ink -4)))))
    (when (plusp most)
      (let ((bound (ceiling (* limit most))))
        (declare (type fixnum bound))
        (dolist (dy '(0 -1 1))
          (declare (type fixnum dy))
          (loop for dx fixnum from 0 to (+ 2 wider)
                do (let ((bx dx) (by (+ 1 dy)) (sum 0) (n 0) (out 0) (same 0) (whole t))
                     (declare (type fixnum bx by sum n out same))
                     (when (and (>= bx 0) (>= by 0) (<= (+ bx w) wb) (<= (* (+ by h) wb) (length pb)))
                       (block rows
                         (dotimes (j h)
                           (let ((ra (+ (* (+ 1 j) wa) 1)) (rb (+ (* (+ by j) wb) bx)))
                             (declare (type fixnum ra rb))
                             (macrolet ((each-pixel (clipped)
                                          `(dotimes (i w)
                                             (let ((ga (aref pa (+ ra i))) (gb (aref pb (+ rb i))))
                                               (when (or (< ga ink) (< gb ink))
                                                 (if (and ,clipped (<= ga ca) (<= gb cb))
                                                     (incf out)
                                                     (progn (incf n)
                                                            (let ((d (- ga gb)))
                                                              (declare (type fixnum d))
                                                              (when (zerop d) (incf same))
                                                              (incf sum (* d d))))))))))
                               ;; only characters that reach the clipped level have ink to set aside
                               (if both-clipped (each-pixel t) (each-pixel nil)))
                             ;; past the bound, stopped once 20 pixels are counted: a way that leaves fewer is
                             ;; told whatever it sums to, so that which way is tried first changes nothing
                             (when (and (>= sum bound) (>= n 20)) (setf whole nil) (return-from rows))))
                         ;; set together this way, too few pixels left once the clipped ink is set aside:
                         ;; the two cannot be told apart, nor judged
                         (when (and whole (plusp out) (< n 20))
                           (return-from glyph-distance (values nil nil)))
                         (when (plusp n)
                           (let ((mean (/ sum n)))
                             (when (and (< mean limit) (or (null best) (< mean best)))
                               (setf best mean counted n same-counted same
                                     bound (min bound (ceiling (* mean most))))))))))))))
    (values best t counted same-counted)))

(defparameter *glyph-peers-most* 300
  "The most characters one is set beside for copies (GLYPH-PEERS): those
nearest it in ink, a page holding seldom more prints of one character.")

(defstruct (peer-bucket (:constructor make-peer-bucket (glyphs inks places)) (:copier nil) (:predicate nil))
  "The characters of one width, height and page, as GLYPH-PEERS keeps them:
GLYPHS from the least ink to the most, those of the same ink in the order
they were given; INKS, their ink; PLACES, where each was in that order."
  (glyphs #() :type simple-vector)
  (inks (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*)))
  (places (make-array 0 :element-type 'fixnum) :type (simple-array fixnum (*))))

(defun glyph-peers (glyphs)
  "A function of a GLYPH giving those of GLYPHS that could be the same
character. They are as tall within a pixel, as wide within three, and of as
much ink within an eighth or so (a copy keeps its ink, give or take a few
pixels). Of these, the *GLYPH-PEERS-MOST* nearest it in ink are taken, on
its page or two pages either side. A character is copied from near at hand,
and so a long scan takes time as its pages do, not as their pairs. Of those
as near in ink, those of the greater width come first, then the taller,
then the later page, and of one size and page those first in GLYPHS. They
are given in a vector with a fill pointer, the same vector each time, its
contents those of the last call: a long scan's search makes no garbage for
each character. Not for two threads at once."
  (let* ((span (+ 4 (reduce #'max glyphs :key (lambda (g) (max (glyph-box-width g) (glyph-box-height g)))
                            :initial-value 0)))
         (buckets (make-hash-table)) (around (make-hash-table))
         (low (make-array 105 :element-type 'fixnum)) (high (make-array 105 :element-type 'fixnum))
         (room (make-array *glyph-peers-most* :fill-pointer 0)))
    (labels ((key (w h page)
               ;; one number for each width, height and page; none for those no character of GLYPHS is near
               (and (< -1 w span) (< -1 h span) (>= page 0) (+ w (* span (+ h (* span page))))))
             (glyph-key (g) (key (glyph-box-width g) (glyph-box-height g) (glyph-page g)))
             (beside (g)
               ;; the buckets of the sizes and pages beside G's, the widest, tallest and latest first
               (let ((w (glyph-box-width g)) (h (glyph-box-height g)) (page (glyph-page g)))
                 (coerce (loop for dw from 3 downto -3
                               nconc (loop for dh from 1 downto -1
                                           nconc (loop for dp from 2 downto -2
                                                       for bucket = (let ((k (key (+ w dw) (+ h dh) (+ page dp))))
                                                                      (and k (gethash k buckets)))
                                                       when bucket collect bucket)))
                         'simple-vector)))
             (near-buckets (g)
               ;; those of G's size and page worked out once
               (let ((own (glyph-key g)))
                 (if own
                     (or (gethash own around) (setf (gethash own around) (beside g)))
                     (beside g)))))
      (let ((given (make-hash-table)))
        (loop for g in glyphs for place fixnum from 0
              do (push (cons place g) (gethash (glyph-key g) given)))
        (loop for k being the hash-keys of given using (hash-value members)
              do (let ((members (stable-sort (nreverse members) #'< :key (lambda (m) (glyph-ink (cdr m))))))
                   (setf (gethash k buckets)
                         (make-peer-bucket (map 'simple-vector #'cdr members)
                                           (map '(simple-array fixnum (*)) (lambda (m) (glyph-ink (cdr m))) members)
                                           (map '(simple-array fixnum (*)) #'car members))))))
      (lambda (g)
        (let* ((near (near-buckets g)) (most *glyph-peers-most*) (count 0)
               (ink (glyph-ink g)) (limit (max 3 (* 0.12 ink))))
          (declare (type simple-vector near) (type fixnum most count ink))
          (when (< (array-dimension room 0) most) (setf room (make-array most :fill-pointer 0)))
          ;; in each bucket, HIGH the first of as much ink or more, LOW the last of less
          (loop for i from 0 for bucket across near
                do (let ((inks (peer-bucket-inks bucket)) (a 0) (b 0))
                     (declare (type fixnum a b))
                     (setf b (length inks))
                     (loop while (< a b)
                           do (let ((m (ash (+ a b) -1)))
                                (if (< (aref inks m) ink) (setf a (1+ m)) (setf b m))))
                     (setf (aref high i) a (aref low i) (1- a))))
          ;; ink a distance D away, the nearest first, bucket by bucket; in a bucket, those first given first
          (block peers
            (loop
             (let ((d nil))
               (loop for i from 0 for bucket across near
                     do (let ((inks (peer-bucket-inks bucket)) (h (aref high i)) (l (aref low i)))
                          (when (< h (length inks))
                            (let ((e (- (aref inks h) ink))) (when (or (null d) (< e d)) (setf d e))))
                          (when (>= l 0) (let ((e (- ink (aref inks l)))) (when (or (null d) (< e d)) (setf d e))))))
               (when (or (null d) (> d limit)) (return))
               (loop for i from 0 for bucket across near
                     do (let* ((inks (peer-bucket-inks bucket)) (places (peer-bucket-places bucket))
                               (members (peer-bucket-glyphs bucket)) (n (length inks))
                               (h (aref high i)) (h-end h) (l-end (aref low i)) (l l-end))
                          (declare (type fixnum h h-end l l-end n))
                          (loop while (and (< h-end n) (= (aref inks h-end) (+ ink d))) do (incf h-end))
                          (loop while (and (>= l 0) (= (aref inks l) (- ink d))) do (decf l))
                          (setf (aref high i) h-end (aref low i) l)
                          ;; those of less ink are L+1 to L-END, of more H to H-END, each in the order given
                          (incf l)
                          (loop while (or (< h h-end) (<= l l-end))
                                do (let ((p (if (and (<= l l-end) (or (>= h h-end) (< (aref places l) (aref places h))))
                                                (prog1 (svref members l) (incf l))
                                                (prog1 (svref members h) (incf h)))))
                                     (unless (eq p g)
                                       (setf (aref room count) p)
                                       (incf count)
                                       (when (>= count most) (return-from peers))))))))))
          (setf (fill-pointer room) count)
          room)))))

(defun numbers-hash (octets-each &rest numbers)
  "The 64-bit FNV-1a hash (OCTETS-HASH) of the lowest OCTETS-EACH octets of
each of NUMBERS in turn, the lowest octet first."
  (declare (dynamic-extent numbers))
  (let ((octets (make-array (* octets-each (length numbers)) :element-type '(unsigned-byte 8))) (i 0))
    (declare (dynamic-extent octets) (type fixnum i))
    (dolist (n numbers)
      (dotimes (k octets-each)
        (setf (aref octets i) (ldb (byte 8 (* 8 k)) n))
        (incf i)))
    (octets-hash octets)))

(defun glyph-place-hash (glyph)
  "A number for where GLYPH is, the same however many characters are about
it: the 64-bit FNV-1a hash of its picture, page and box's top left corner,
cut to a fixnum."
  (ldb (byte 62 0)
       (numbers-hash 4 (or (glyph-picture glyph) 0) (or (glyph-page glyph) 0) (glyph-x0 glyph) (glyph-y0 glyph))))

(defun likeness-sample (glyphs most)
  "Up to MOST of GLYPHS, those of the lowest GLYPH-PLACE-HASH: a sample that
characters coming or going change only by themselves, so that how alike a
page's characters are does not move because a few more were read."
  (if (<= (length glyphs) most)
      glyphs
      (mapcar #'cdr (subseq (sort (mapcar (lambda (g) (cons (glyph-place-hash g) g)) glyphs) #'< :key #'car) 0 most))))

(defparameter *judged-alike-least* 4
  "How unlike, at least, in grey levels, characters of the same shape must
typically be on a scanned picture for it to be judged by their likeness
\(JUDGED-ALIKE-P): under it, prints of a page drawn, made black and white or
smoothed look like copies of one another.")

(defparameter *alike-within* 30
  "How unlike, at most, in grey levels, two prints of a character may be to be
counted alike when a scanned picture is measured (ALIKE-CHARACTERS).")

(defparameter *alike-sampled-least* 40
  "How many characters of a scanned picture, at least, must have a print of
their shape within *ALIKE-WITHIN*, of as many or more set beside others, for
how alike its prints are to be told (ALIKE-CHARACTERS).")

(defun judged-alike-p (alike)
  "True when ALIKE, how alike a scanned picture's prints of one shape
typically are, lets the picture be judged by their likeness:
*JUDGED-ALIKE-LEAST* or more."
  (and alike (>= alike *judged-alike-least*)))

(defparameter *uneven-within* 60
  "How unlike, at most, in grey levels, two prints of a character may be to be
counted alike on a scanned picture too uneven to be judged at *ALIKE-WITHIN*
\(:UNEVEN, UNJUDGED-REASONS). A phone's photograph sharpens and lights each print
apart. See doc/measures.org.")

(defun alike-characters (glyphs peers &key (most 400) (beside (constantly t)) (within *alike-within*))
  "How alike characters of the same shape typically are among GLYPHS: of the
root of the mean squared difference of each, over up to MOST of them
\(LIKENESS-SAMPLE), to the nearest of its PEERS (GLYPH-PEERS) it may be set
BESIDE (a function of the character and a peer), each counted when under WITHIN
grey levels, the middle. Measured on characters as they were found, no pieces of
rules (RULE-PIECE-P), which come alike as no prints do. Hyphens or dashes under
6 rows tall were left out too, which come near one another by chance. So were
marks wider than half as wide again as a typical character (TYPICAL-WIDTH).
Letters the blur joined, and pieces cut from them (SPLIT-JOINED), have no print
as alike as two prints of a letter are, for the paper and the neighbour's ink
cut with them. On a page set so tight that fewer than a quarter of its
letter-sized marks stand alone, those left alone are the letters by a space or a
stop and not the page's prints; there it is measured on every letter-sized mark,
pieces too, and the lower quarter of them is taken, below which the further
pieces seldom reach. NIL for fewer than *ALIKE-SAMPLED-LEAST* such characters,
too few to tell. As
three values more: how many characters were set beside others, how many of them
had one within WITHIN grey levels, and how alike those were, taken as the first
value is, NIL for none. As a fifth, each of those with its nearest, as (GLYPH
. SHARE), SHARE how much of their ink the two have the same grey level for
grey level."
  (flet ((width (g) (glyph-box-width g)))
    (let* ((typical (typical-width glyphs))
           (tallest (upper-height glyphs))
           (letters (and typical (remove-if (lambda (g) (or (eq (glyph-split g) :unsure) (> (width g) (* 3/2 typical))
                                                            (rule-piece-p g tallest typical)
                                                            (< (glyph-box-height g) 6)))
                                            glyphs)))
           (whole (remove-if #'glyph-split letters))
           (tight (< (length whole) (/ (length letters) 4)))
           (measured (likeness-sample (if tight letters whole) most))
           (shares '())
           (nearest (loop for g in measured
                          do (job-check-stop)
                          append (let ((best nil) (share 0))
                                   (loop for p across (funcall peers g)
                                         when (funcall beside g p)
                                           do (multiple-value-bind (d judged n same)
                                                  (glyph-distance g p (or best (expt within 2)))
                                                (declare (ignore judged))
                                                (when (and d (or (null best) (< d best)))
                                                  (setf best d share (/ same (max n 1))))))
                                   (when best (push (cons g share) shares))
                                   (and best (list (sqrt best)))))))
      (let* ((near (length nearest))
             (alike (and nearest
                         (if tight
                             (nth (floor near 4) (sort nearest #'<))
                             (median-of nearest)))))
        (values (and (>= near *alike-sampled-least*) alike) (length measured) near alike shares)))))

(defun nearest-glyph (glyph peers limit &optional but)
  "The one of PEERS (a vector) nearest GLYPH, BUT apart, as four values: it and
the root of its GLYPH-DISTANCE, NIL for both when none is nearer than LIMIT (a
root too); true when GLYPH was judged beside one of them at least, or
there are none (GLYPH-DISTANCE); and how many pixels were counted beside
the nearest."
  (let ((best nil) (bound (expt limit 2)) (judged (zerop (length peers))) (counted 0))
    (loop for p across peers
          unless (eq p but)
            do (multiple-value-bind (d judged-here n) (glyph-distance glyph p bound)
                 (when judged-here (setf judged t))
                 (when (and d (< d bound)) (setf best p bound d counted n))))
    (values best (and best (sqrt bound)) judged counted)))

(defun glyph-box-hash (glyph)
  "A number for GLYPH's pixels, the same for characters of the same pixels:
the 64-bit FNV-1a hash of its box's width and height and every grey level
in it, row by row, cut to a fixnum. Characters of different numbers differ
in some pixel; two of the same number may still differ (SAME-PIXELS-P
tells)."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph))
         (w (glyph-box-width glyph)) (h (glyph-box-height glyph))
         (hash (numbers-hash 2 w h)))
    (declare (type grey-pixels pixels) (type fixnum across w h) (type (unsigned-byte 64) hash) (optimize speed))
    ;; within its cut (GLYPH-CUT) the box begins two pixels in
    (dotimes (j h)
      (let ((row (+ (* (+ 2 j) across) 2)))
        (declare (type fixnum row))
        (setf hash (octets-hash pixels :start row :end (+ row w) :hash hash))))
    (ldb (byte 62 0) hash)))

(defun same-pixels-p (a b)
  "True when the characters A and B (GLYPHs) are of the same size and every
grey level of their boxes is the same."
  (let ((w (glyph-box-width a)) (h (glyph-box-height a))
        (pa (glyph-pixels a)) (pb (glyph-pixels b)) (wa (glyph-width a)) (wb (glyph-width b)))
    (declare (type grey-pixels pa pb) (type fixnum w h wa wb))
    (and (= w (glyph-box-width b)) (= h (glyph-box-height b))
         (loop for j below h
               for ra = (+ (* (+ 2 j) wa) 2) and rb = (+ (* (+ 2 j) wb) 2)
               never (mismatch pa pb :start1 ra :end1 (+ ra w) :start2 rb :end2 (+ rb w))))))

(defun core-spread (pixels across x0 y0 x1 y1 counts)
  "How far the grey levels of the core of the ink in a box of PIXELS, ACROSS wide,
stray, as two values. The box is the columns X0 below X1 and the rows Y0 below
Y1. The first value is the middle of their distances from their middle (the
median absolute deviation) of the core's pixels, those no lighter than halfway
from the darkest to the lightest of the box. The second is the darkest grey of
the box. Both are NIL for a core of fewer than 8 pixels. COUNTS is a buffer of
256 fixnums."
  (declare (type grey-pixels pixels) (type (simple-array fixnum (256)) counts) (type fixnum across x0 y0 x1 y1))
  (let ((lo 255) (hi 0) (n 0))
    (declare (type fixnum lo hi n))
    (fill counts 0)
    (loop for y from y0 below y1
          do (loop for x from x0 below x1
                   do (let ((g (aref pixels (+ (* y across) x)))) (setf lo (min lo g) hi (max hi g)))))
    (let ((half (+ lo (floor (- hi lo) 2))))
      (loop for y from y0 below y1
            do (loop for x from x0 below x1
                     do (let ((g (aref pixels (+ (* y across) x))))
                          (when (<= g half) (incf n) (incf (aref counts g)))))))
    (when (>= n 8)
      (flet ((middle (count-of)
               ;; the grey (or distance) at which half of the core's pixels are reached
               (let ((seen 0))
                 (dotimes (k 256 255)
                   (incf seen (funcall count-of k))
                   (when (>= (* 2 seen) n) (return k))))))
        (let ((median (middle (lambda (k) (aref counts k)))))
          (values (middle (lambda (k) (if (zerop k)
                                          (aref counts median)
                                          (+ (if (<= 0 (- median k)) (aref counts (- median k)) 0)
                                             (if (<= (+ median k) 255) (aref counts (+ median k)) 0)))))
                  lo))))))

(defun glyph-core-spread (glyph &optional (counts (make-array 256 :element-type 'fixnum)))
  "How far the grey levels of the core of GLYPH's ink stray, and the darkest grey
of its box, as two values (CORE-SPREAD). A scanner's grain makes the core of
every print stray by some grey levels; a program that draws text fills its
strokes with one grey, and so does a scanner that clips ink, a stamp or a
coloured ink, to a grey or two. COUNTS, 256 fixnums, a buffer to count the
core's greys in, for a caller measuring many characters."
  (core-spread (glyph-pixels glyph) (glyph-width glyph) 2 2 (+ 2 (glyph-box-width glyph))
               (+ 2 (glyph-box-height glyph)) counts))

(defun glyph-paper-grain (glyph)
  "How far the paper within GLYPH's box strays, in grey levels: the middle
of how far each pixel of it lies from the middle grey of the 9 about it,
taking the pixels lighter than three quarters of the way from the darkest
to the lightest grey of the box whose 9 are all so light, away from the
ink and its smoothed edge. NIL for fewer than 8 such pixels, or for a
character whose pixels are no longer kept. A scanner leaves its grain on
the paper as on the ink, and a copy of a piece of the page carries that
paper with it; a program that draws a figure on a clean ground leaves
none. Measured on paper, it does not take in the smoothed edge of a thin
stroke, which a character's core does (GLYPH-CORE-SPREAD)."
  (let ((pixels (glyph-pixels glyph)))
    (when pixels
      (let* ((across (glyph-width glyph))
             (w (glyph-box-width glyph)) (h (glyph-box-height glyph))
             (n 0)
             (counts (make-array 256 :element-type 'fixnum :initial-element 0))
             (nine (make-array 9 :element-type 'fixnum)))
        (declare (type grey-pixels pixels) (type fixnum across w h n))
        (flet ((at (i j) (aref pixels (+ (* (+ 2 j) across) 2 i))))
          (let ((light (box-light pixels across w h)))
            ;; the box begins two pixels into the cut, so every pixel of it has its 9
            (dotimes (j h)
              (dotimes (i w)
                (let ((k 0) (clear t))
                  (loop for dj from -1 to 1
                        do (loop for di from -1 to 1
                                 do (let ((v (at (+ i di) (+ j dj))))
                                      (setf (aref nine k) v) (incf k)
                                      (when (<= v light) (setf clear nil)))))
                  (when clear
                    (incf n)
                    (incf (aref counts (abs (- (at i j) (aref (sort nine #'<) 4)))))))))))
        (when (>= n 8)
          (counted-fine-middle counts))))))

(defun picture-key (glyph)
  "The picture GLYPH was cut from and its page, (PICTURE . PAGE), a key of the
tables by picture."
  (cons (glyph-picture glyph) (glyph-page glyph)))

(defun grain-levels (glyphs)
  "GLYPHS, each with its GLYPH-BARE, GLYPH-CLIPPED and GLYPH-TYPICAL set from
its page's characters. TYPICAL is the middle of how far their cores stray.
Without grain of its own (BARE) is a character whose core strays
(GLYPH-CORE-SPREAD) by a grey level or less, or by a fifth of what its page's
characters typically stray (the middle of them) or less. CLIPPED is the grey at
or below which its ink is set aside when it is set beside another
(GLYPH-DISTANCE): for one without grain, its own darkest grey and two above it
(a scanner's clipping jitters by a grey or two); for one that reaches the
darkest grey its page's characters reach, that grey; else -1, none."
  (let ((pages (make-hash-table :test 'equal)) (spread (make-hash-table :test 'eq))
        (darkest (make-hash-table :test 'eq))
        (counts (make-array 256 :element-type 'fixnum)))
    (dolist (g glyphs)
      (multiple-value-bind (s lo) (glyph-core-spread g counts)
        (setf (gethash g spread) s (gethash g darkest) (or lo 255)))
      (push g (gethash (picture-key g) pages)))
    (loop for on-page being the hash-values of pages
          do (let* ((spreads (remove nil (mapcar (lambda (g) (gethash g spread)) on-page)))
                    (typical (if spreads (median-of spreads) 0))
                    (floor (reduce #'min on-page :key (lambda (g) (gethash g darkest)))))
               (dolist (g on-page)
                 (let* ((s (gethash g spread)) (bare (and s (<= s (max 1 (/ typical 5))))))
                   (setf (glyph-bare g) bare (glyph-typical g) typical (glyph-spread g) s
                         (glyph-clipped g) (max (if (<= (gethash g darkest) floor) floor -1)
                                                (if bare (+ (gethash g darkest) 2) -1)))))))
    glyphs))

(defun bare-glyphs (on-page)
  "The characters of ON-PAGE, those of one scanned page, without grain of
their own (GRAIN-LEVELS), in a table; NIL when the page cannot tell: when
it has fewer than a hundred characters with a core to measure, or more than
one in twenty of them without grain."
  (let ((measured 0) (out (make-hash-table :test 'eq)))
    (dolist (g on-page)
      (when (glyph-spread g)
        (incf measured)
        (when (glyph-bare g) (setf (gethash g out) t))))
    (and (>= measured 100) (<= (hash-table-count out) (* 1/20 measured)) out)))

(defun strip-width (glyphs)
  "How many columns wide a strip is that SAME-STRIPS sets characters of
GLYPHS beside each other by: two thirds of their typical width
\(TYPICAL-WIDTH), 4 at least (two thirds of a letter, or a narrow letter
and the paper about it)."
  (max 4 (ceiling (* 2 (or (typical-width glyphs) 6)) 3)))

(defun strip-measures (glyphs)
  "What SAME-STRIPS sets the characters GLYPHS beside each other by, as two
values: how many columns wide a strip is (STRIP-WIDTH), and the grey below
which a pixel is ink for a strip's rows, the middle of the characters' own
halfway greys (GLYPH-INKS), the same for every strip wherever it is found."
  (values (strip-width glyphs)
          (or (median-of (mapcar (lambda (g) (car (svref (glyph-inks g) 0))) glyphs)) 128)))

(defun glyph-strip (glyph at k level)
  "The strip of GLYPH's cut (GLYPH-CUT) from its column AT, K columns
wide, as three values. They are its first row and the row after its last,
the rows of those columns that hold a pixel darker than LEVEL, and how
many of its pixels are so dark but not as dark as GLYPH-CLIPPED (ink the
scanner clipped, the same grey in every print). It is NIL when those
columns hold no such pixel, or ink that goes on past the cut's first or
last row (another line's, which the cut does not hold whole)."
  (let* ((pixels (glyph-pixels glyph)) (across (glyph-width glyph)) (down (floor (length pixels) across))
         (clipped (glyph-clipped glyph)) (top nil) (bottom 0) (n 0))
    (declare (type grey-pixels pixels) (type fixnum across down clipped bottom n at k level) (optimize speed))
    (dotimes (j down)
      (let ((row (+ (* j across) at)) (inked nil))
        (declare (type fixnum row))
        (dotimes (i k)
          (let ((p (aref pixels (+ row i))))
            (when (< p level)
              (setf inked t)
              (when (> p clipped) (incf n)))))
        (when inked (unless top (setf top j)) (setf bottom (1+ j)))))
    (and top (> top 0) (< bottom down) (values top bottom n))))

(defun strip-hash (glyph at k top bottom)
  "A number for the pixels of GLYPH's cut from column AT, K columns wide,
in rows TOP to BOTTOM (the last excluded), the same for strips of the same
pixels: the 64-bit FNV-1a hash of its size and every grey level in it,
row by row, cut to 38 bits."
  (let ((pixels (glyph-pixels glyph)) (across (glyph-width glyph)) (hash (numbers-hash 2 k (- bottom top))))
    (declare (type grey-pixels pixels) (type fixnum across at k top bottom) (type (unsigned-byte 64) hash)
             (optimize speed))
    (loop for j from top below bottom
          do (let ((row (+ (* j across) at)))
               (declare (type fixnum row))
               (setf hash (octets-hash pixels :start row :end (+ row k) :hash hash))))
    (ldb (byte 38 0) hash)))

(defun same-strip-p (a at b bt k top bottom b-top)
  "True when the strip of A's cut from column AT and row TOP to BOTTOM, K
columns wide, is the same grey level for grey level as B's from column BT
and row B-TOP."
  (let ((pa (glyph-pixels a)) (pb (glyph-pixels b)) (wa (glyph-width a)) (wb (glyph-width b)))
    (declare (type grey-pixels pa pb) (type fixnum wa wb))
    (loop for j from 0 below (- bottom top)
          for ra = (+ (* (+ top j) wa) at) and rb = (+ (* (+ b-top j) wb) bt)
          never (mismatch pa pb :start1 ra :end1 (+ ra k) :start2 rb :end2 (+ rb k)))))

(defun strip-core-spread (glyph at k top bottom)
  "How far the core of the ink of GLYPH's strip from column AT, K columns
wide, in rows TOP to BOTTOM, strays (CORE-SPREAD); NIL for a core of fewer
than 8 pixels."
  (values (core-spread (glyph-pixels glyph) (glyph-width glyph) at top (+ at k) bottom
                       (make-array 256 :element-type 'fixnum))))

(defun on-one-grid-p (a b grids &optional (dx 0) (dy 0))
  "True when the characters A and B, B moved by DX and DY, lie a whole number
of blocks of 8 by 8 pixels apart, across and down, on the grids of JPEG
blocks of their pictures: GRIDS gives each picture's as (PICTURE COLUMN ROW),
the corner its grid begins at. A JPEG keeps two clean prints the same only
where they fall alike on its grid; a picture not in GRIDS has none."
  (let ((ga (assoc (glyph-picture a) grids)) (gb (assoc (glyph-picture b) grids)))
    (and ga gb
         (zerop (mod (- (+ (glyph-x0 b) dx (- (second gb))) (- (glyph-x0 a) (second ga))) 8))
         (zerop (mod (- (+ (glyph-y0 b) dy (- (third gb))) (- (glyph-y0 a) (third ga))) 8)))))

(defparameter *grid-moves-least* 8
  "How many moves, at least, other than its own, a picture's pairs found the
same on its JPEG grid must lie at (GRID-MOVES) for a pair the same there
over two characters' width or more to be no strong sign (SAME-STRIPS). A
page drawn by a program prints a word alike wherever it falls at the same
place across a pixel, and a JPEG keeps it alike wherever it also falls alike
on the grid: such a page repeats its prints on the grid at many moves. A
scanner's grain keeps two prints from repeating, and a piece pasted whole
blocks from its source repeats at its one move. Pages drawn at 150 to 300
dots an inch and saved straight as JPEGs of quality 20 to 86 gave 2 to 390
moves, and every one of them named strong before gave 37 or more; scanned
pages gave 0 or 1.")

(defun grid-move (a b dx dy)
  "How far the characters A and B lie apart, B moved by DX and DY, as (ACROSS
. DOWN), the same whichever of the two is A."
  (let ((across (- (+ (glyph-x0 b) dx) (glyph-x0 a))) (down (- (+ (glyph-y0 b) dy) (glyph-y0 a))))
    (if (or (minusp down) (and (zerop down) (minusp across)))
        (cons (- across) (- down))
        (cons across down))))

(defun grid-moves (blocks glyphs grids)
  "A table of the moves (GRID-MOVE) at which characters of each picture of
GLYPHS lie a whole number of blocks apart on its JPEG grid (ON-ONE-GRID-P,
given GRIDS) and share a block of the same pixels, keyed by PICTURE-KEY.
BLOCKS is the blocks SAME-STRIPS found, keyed by (A B DX DY), A and B places
in GLYPHS."
  (let ((moves (make-hash-table :test 'equal)))
    (loop for (ga gb dx dy) being the hash-keys of blocks
          do (let ((a (svref glyphs ga)) (b (svref glyphs gb)))
               (when (on-one-grid-p a b grids dx dy)
                 (pushnew (grid-move a b dx dy) (gethash (picture-key a) moves) :test #'equal))))
    moves))

(defun same-strips (glyphs &key grids)
  "The pairs of the characters of GLYPHS with grain of their own that share a
strip of pixels the same grey level for grey level, as two values. The first
is the pairs, each (A B BLOCK GRID). BLOCK is the widest block of them found
the same, (WIDTH HEIGHT INK), INK its pixels of ink the scanner did not
clip. GRID is true when the two lie on one grid of JPEG blocks
\(ON-ONE-GRID-P, given GRIDS) and the block is less than two characters wide,
or wider on a picture whose pairs on its grid lie at *GRID-MOVES-LEAST*
moves or more besides the pair's own (GRID-MOVES), as a page drawn by a
program and saved as a JPEG gives. The second is how many strips were not
set beside others, past the most a file's characters may give (a strip's
place packed in a number) or of a character over 1,000 pixels across. A
strip is a run of columns of a character's cut, STRIP-WIDTH wide, from any
column of it, and the rows of those columns that hold ink (GLYPH-STRIP).
Take the ink of a letter laid over another. Every strip within what was laid
is the same as its source's. That holds wherever the letters about it begin
and end, and whether or not the blur joined it to a neighbour, at its source
or where it was laid. Strips holding fewer than 20 pixels of ink once ink
the scanner clipped is set aside are not set beside others (as
GLYPH-DISTANCE does not judge characters with fewer). Nor is a strip whose
own core strays no more than a character without grain of its own does, a
grey level or a fifth of what its page's characters typically stray
\(STRIP-CORE-SPREAD). Such a strip is alike in every print where the grain is
faint. Nor is a strip set beside one of the same pixels of the picture (the
cuts of characters side by side take in the same paper), nor beside one of
the same character. A JPEG keeps each block of 8 by 8 pixels alike when its
pixels are alike, and so keeps two clean prints the same where they fall
alike on its grid: such a pair is marked GRID. Ink is what is darker than
the grey STRIP-MEASURES gives, so that a strip's rows are the same wherever
it is found; only strips of the same STRIP-HASH are set beside each other,
and of more than 64 of one hash each is set beside the first alone. That is
a limit on work, not on what is found. A character laid 70 times gives one
number 70 times, and every copy is still found, each beside the first."
  (multiple-value-bind (k level) (strip-measures (remove-if #'glyph-bare glyphs))
    (let* ((glyphs (coerce (remove-if #'glyph-bare glyphs) 'simple-vector))
           (typical (or (typical-width (coerce glyphs 'list)) 6))
           (most (min (ash 1 22) (loop for g across glyphs sum (max 0 (1+ (- (glyph-width g) k))))))
           ;; each strip's hash and its number, packed; and its character, column, first row and the row after its last
           (keys (make-array most :element-type 'fixnum))
           (places (make-array most :element-type 'fixnum))
           (count 0) (left 0)
           (blocks (make-hash-table :test 'equal)))
      (declare (type fixnum most count left) (type (simple-array fixnum (*)) keys places))
      (loop for g across glyphs for gi fixnum from 0
            do (when (zerop (mod gi 1000)) (job-check-stop))
               (loop for at from 0 to (- (glyph-width g) k)
                     do (multiple-value-bind (top bottom n) (glyph-strip g at k level)
                          (when (and top (>= n 20))
                            (if (and (< count most) (< (max at bottom) 1024) (< gi (ash 1 20)))
                                (progn (setf (aref keys count) (logior (ash (strip-hash g at k top bottom) 24) count)
                                             (aref places count) (logior (ash gi 30) (ash at 20) (ash top 10) bottom))
                                       (incf count))
                                (incf left))))))
      (let ((sorted (sort (subseq keys 0 count) #'<)) (grained (make-hash-table :test 'equal)))
        (declare (type (simple-array fixnum (*)) sorted))
        (labels ((place (key) (aref places (ldb (byte 24 0) key)))
                 (grained-p (g at top bottom)
                   ;; the strip's core strays as a print's does
                   (let ((key (list g at top)))
                     (multiple-value-bind (known there) (gethash key grained)
                       (if there known
                           (setf (gethash key grained)
                                 (let ((spread (strip-core-spread g at k top bottom)))
                                   (and spread (> spread (max 1 (/ (glyph-typical g) 5))))))))))
                 (try (u v)
                   (let* ((pu (place u)) (pv (place v))
                          (ga (ash pu -30)) (gb (ash pv -30))
                          (a (svref glyphs ga)) (b (svref glyphs gb))
                          (at (ldb (byte 10 20) pu)) (bt (ldb (byte 10 20) pv))
                          (top (ldb (byte 10 10) pu)) (bottom (ldb (byte 10 0) pu))
                          (b-top (ldb (byte 10 10) pv)))
                     (when (and (/= ga gb)
                                (= (- bottom top) (- (ldb (byte 10 0) pv) b-top))
                                ;; the same pixels of the picture, in the cuts of two characters side by side
                                (not (and (eql (glyph-picture a) (glyph-picture b)) (eql (glyph-page a) (glyph-page b))
                                          (= (+ (glyph-x0 a) at) (+ (glyph-x0 b) bt))
                                          (= (+ (glyph-y0 a) top) (+ (glyph-y0 b) b-top))))
                                (same-strip-p a at b bt k top bottom b-top)
                                (grained-p a at top bottom))
                       ;; the block the same: the columns of every strip found so, the tallest rows
                       (let* ((key (list ga gb (- bt at) (- b-top top)))
                              (entry (or (gethash key blocks) (setf (gethash key blocks) (list nil top bottom)))))
                         (loop for c from at below (+ at k) do (pushnew c (first entry)))
                         (setf (second entry) (min (second entry) top) (third entry) (max (third entry) bottom)))))))
          (loop with start fixnum = 0
                while (< start count)
                do (let ((end (1+ start)))
                     (declare (type fixnum end))
                     (loop while (and (< end count) (= (ash (aref sorted end) -24) (ash (aref sorted start) -24)))
                           do (incf end))
                     (cond ((< (- end start) 2))
                           ((<= (- end start) 64)
                            (loop for u from start below end
                                  do (loop for v from (1+ u) below end do (try (aref sorted u) (aref sorted v)))))
                           (t (loop for v from (1+ start) below end do (try (aref sorted start) (aref sorted v)))))
                     (setf start end))))
        (let ((pairs (make-hash-table :test 'equal)) (moves (grid-moves blocks glyphs grids)))
          (loop for (ga gb dx dy) being the hash-keys of blocks using (hash-value (columns top bottom))
                do (let* ((a (svref glyphs ga)) (b (svref glyphs gb))
                          (pixels (glyph-pixels a)) (across (glyph-width a)) (clipped (glyph-clipped a))
                          (ink (loop for j from top below bottom
                                     sum (loop for c in columns
                                               count (let ((g (aref pixels (+ (* j across) c))))
                                                       (and (< g level) (> g clipped))))))
                          (grid (and (on-one-grid-p a b grids dx dy)
                                     (or (< (length columns) (* 2 typical))
                                         ;; or wider, on a page repeating its prints on the grid at other moves
                                         (> (length (gethash (picture-key a) moves)) *grid-moves-least*))))
                          (block (list (length columns) (- bottom top) ink))
                          (was (gethash (list ga gb) pairs)))
                     ;; of the ways a pair is found the same, the widest; a way off the grid before one on it
                     (when (or (null was)
                               (and (third was) (not grid))
                               (and (eq (not (third was)) (not grid)) (> (third block) (third (second was)))))
                       (setf (gethash (list ga gb) pairs) (list ga block grid)))))
          (values (loop for (ga gb) being the hash-keys of pairs using (hash-value (nil block grid))
                        collect (list (svref glyphs ga) (svref glyphs gb) block grid))
                  left))))))

(defun exact-copies (glyphs &key (grained t) grids)
  "The characters of GLYPHS that are copies the same pixel for pixel, in
groups of two or more. Of those with grain of their own (GLYPH-BARE not),
it takes those sharing a strip of the same pixels (SAME-STRIPS, given
GRIDS), with as second and third values its pairs and how many strips it
left out. With GRAINED NIL, of those without, it takes those whose whole
boxes are the same, grey level for grey level (SAME-PIXELS-P). Only those
of the same GLYPH-BOX-HASH are set beside each other."
  (if grained
      (multiple-value-bind (pairs left) (same-strips glyphs :grids grids)
        (let ((index (make-hash-table :test 'eq)) (glyphs '()) (n 0))
          (flet ((id (g) (or (gethash g index) (progn (push g glyphs) (prog1 (setf (gethash g index) n) (incf n))))))
            (dolist (pair pairs) (id (first pair)) (id (second pair))))
          (let ((sets (make-disjoint-sets n)))
            (dolist (pair pairs) (join-sets sets (gethash (first pair) index) (gethash (second pair) index)))
            (values (set-groups sets (coerce (nreverse glyphs) 'simple-vector)) pairs left))))
      (same-pixel-groups (remove-if-not #'glyph-bare glyphs))))

(defun same-pixel-groups (glyphs)
  "The characters of GLYPHS the same pixel for pixel (SAME-PIXELS-P), in
groups of two or more; only those of the same GLYPH-BOX-HASH are set beside
each other."
  (let ((by-hash (make-hash-table)) (out '()))
    (dolist (g glyphs)
      (let* ((key (glyph-box-hash g))
             (group (find-if (lambda (group) (same-pixels-p (first group) g)) (gethash key by-hash))))
        (if group
            (push g (cdr group))
            (push (list g) (gethash key by-hash)))))
    (loop for groups being the hash-values of by-hash
          do (dolist (group groups) (when (cdr group) (push group out))))
    out))

(defparameter *likeness-same-most* 1/2
  "How much of their ink, at most, the prints about a group of copies may
typically share grey level for grey level with the nearest other print of
their shape (FLAT-COPIES) for the group to be a strong sign. A scanner's
grain moves every pixel of a print; a page or a part of a page made black
and white without dithering and then smoothed keeps two prints the same
wherever their black and white fell alike. Nearest prints on real scanned
pictures (185 measured) shared 0.02 to 0.09, on made-up scans of grain 1 to
7 up to 0.31; on pages made black and white from scans of grain 3 and
smoothed by 0.7 pixels 0.82 to 0.94.")

(defun flat-copies (copies pictures stamp-of)
  "COPIES (groups as COPY-GROUPS gives them), each strong group made worth a
look (WHY :FLAT) when the prints on the lines of its characters share
*LIKENESS-SAME-MOST* of their ink or more, grey level for grey level, with the
nearest print of their shape: for each character, the middle of the shares
PICTURES (PICTURE-LIKENESS) gives for the characters of its picture whose rows
meet its own, three of them at least, those in a group of COPIES or a stamp
\(STAMP-OF, STAMP-COPIES) or read in a mark too faint to be letters left out;
where fewer are left, those in groups too but for prints the same as their
nearest in all their ink, as copies laid whole are, else the five in no group
nearest its row; and so for half the group's characters so measured or more.
Where a part of a page was made black and white without dithering and then
smoothed, its prints are the same wherever their black and white fell alike, and
copies cannot be told from prints there; copies laid with their grain on the
grey lines of such a page, or a line of copies alone, stay strong. Returns
COPIES."
  (let ((grouped (make-hash-table :test 'eq)))
    (dolist (c copies) (dolist (g (copy-group-glyphs c)) (setf (gethash g grouped) t)))
    (dolist (c copies copies)
      (when (eq (copy-group-strength c) :strong)
        (let* ((samples (likeness-shares (assoc (picture-key (first (copy-group-glyphs c))) pictures :test #'equal)))
               (flat (loop for own in (copy-group-glyphs c)
                           for line = (loop for sample in samples
                                            for g = (car sample)
                                            when (and (not (gethash g stamp-of))
                                                      (not (member g (copy-group-glyphs c) :test #'eq))
                                                      (not (and (glyph-word g) (word-box-faint (glyph-word g))))
                                                      (< (glyph-y0 g) (glyph-y1 own)) (< (glyph-y0 own) (glyph-y1 g)))
                                              collect sample)
                           for alone = (loop for (g . share) in line unless (gethash g grouped) collect share)
                           ;; too few prints in no group: those in groups too, but copies the same in all their ink
                           for within = (loop for (nil . share) in line when (< share 1) collect share)
                           for shares = (cond ((>= (length alone) 3) alone)
                                              ((>= (length within) 3) within)
                                              ;; a line of too few prints: the five nearest it in no group
                                              (t (loop for (nil . share)
                                                         in (sort (loop for sample in samples
                                                                        for g = (car sample)
                                                                        unless (or (gethash g grouped)
                                                                                   (gethash g stamp-of)
                                                                                   (and (glyph-word g)
                                                                                        (word-box-faint
                                                                                         (glyph-word g))))
                                                                          collect sample)
                                                                  #'< :key (lambda (sample)
                                                                             (abs (- (glyph-y0 (car sample))
                                                                                     (glyph-y0 own)))))
                                                       repeat 5
                                                       collect share)))
                           when (>= (length shares) 3)
                             collect (>= (median-of shares) *likeness-same-most*))))
          (when (and flat (>= (* 2 (count t flat)) (length flat)))
            (setf (copy-group-strength c) :look (copy-group-why c) :flat)))))))

(defun picture-likeness (glyphs peers)
  "How alike characters of the same shape typically are on each scanned picture
of GLYPHS (ALIKE-CHARACTERS), as a list of ((PICTURE . PAGE) ALIKE CHARACTERS
SAMPLED NEAR MIDDLE SHARES UNEVEN): SAMPLED how many of its own characters were
set beside its own, NEAR how many of them had one within *ALIKE-WITHIN* grey
levels, MIDDLE how alike those were and SHARES how much of its ink each shared
with its nearest (ALIKE-CHARACTERS); and each character's GLYPH-ALIKE set to its
picture's, or NIL where it cannot be judged by it (JUDGED-ALIKE-P). On a picture
too uneven to be told (fewer than *ALIKE-SAMPLED-LEAST* of as many or more
sampled with a print of their shape within *ALIKE-WITHIN* grey levels), UNEVEN
and each character's GLYPH-ALIKE are how alike its prints are within
*UNEVEN-WITHIN* instead, its ALIKE left NIL: its copies are sought there, worth
a look at most (COPIED-GLYPHS). UNEVEN is NIL on any
other picture. Each picture is first measured by its own prints alone, set
beside its own characters only: a page whose grain is too faint to tell prints
apart is not judged, whatever the other pages of its file are. A picture judged
is then measured again with the prints of the pictures judged near it too, as a
character is set beside them; a page of more grain is never measured against a
cleaner one left unjudged. Both times up to 400 of its characters are measured,
the same ones however many others are read beside them (LIKENESS-SAMPLE)."
  (let ((pictures (make-hash-table :test 'equal)) (judged (make-hash-table :test 'equal))
        (own (make-hash-table :test 'equal)) (uneven (make-hash-table :test 'equal))
        (counts (make-hash-table :test 'equal)))
    (dolist (g glyphs) (push g (gethash (picture-key g) pictures)))
    (loop for key being the hash-keys of pictures using (hash-value members)
          do (let ((own-peers (glyph-peers members)))
               (multiple-value-bind (alone sampled near middle shares) (alike-characters members own-peers)
                 (setf (gethash key own) alone (gethash key counts) (list sampled near middle shares))
                 (cond ((judged-alike-p alone) (setf (gethash key judged) t))
                       ((and (null alone) (>= sampled *alike-sampled-least*))
                        (setf (gethash key uneven)
                              (alike-characters members own-peers :within *uneven-within*)))))))
    (loop for key being the hash-keys of pictures using (hash-value members)
          collect (let ((alike (if (gethash key judged)
                                   (alike-characters members
                                                     peers
                                                     :beside (lambda (g p)
                                                               (declare (ignore g))
                                                               (gethash (picture-key p) judged)))
                                   (gethash key own))))
                    (dolist (g members)
                      (setf (glyph-alike g) (if (gethash key judged)
                                                (and (judged-alike-p alike) alike)
                                                (gethash key uneven))))
                    (list* key alike (length members) (append (gethash key counts) (list (gethash key uneven))))))))

(defparameter *exact-grain-least* 1
  "How alike, at least, characters of the same shape must typically be
on a scanned picture, in grey levels, for its characters to be sought
for copies the same pixel for pixel when they are too alike to be judged
by their likeness (under 4, COPIED-GLYPHS). Prints that differ by this
much carry grain of their own, which no two prints share pixel for
pixel.")

(defun stepped-picture-p (glyphs &optional (grid t))
  "True when the characters GLYPHS of one scanned picture show its grey
levels stepped alike for every print, so that two honest prints of a
character can come out the same pixel for pixel, grain and all. One case
is a picture of few grey levels: fewer than half of the grey levels its
characters' pixels use, between their darkest and lightest fiftieth, next
to another used. Posterising or a picture of 16 or 32 levels leaves this,
where a scan of two inks with nothing between them fills each with its
neighbours. The other case is a picture that carries a JPEG's grid of
blocks (PICTURE-BLOCK-GRID, over up to 400 of its characters), as a page
saved as a JPEG and kept without loss since does. That is asked only with
GRID. A picture kept as a JPEG carries its grid as it is, and its pairs
on the grid are told so by SAME-STRIPS."
  (let ((counts (make-array 256 :element-type 'fixnum :initial-element 0)) (n 0))
    (declare (type fixnum n))
    (dolist (g glyphs)
      (grey-histogram (glyph-pixels g) :into counts)
      (incf n (length (glyph-pixels g))))
    (or (and (plusp n)
             (let* ((dark (counted-level counts (max 1 (floor n 50))))
                    (light (counted-level counts (max 1 (- n (floor n 50)))))
                    (used (loop for v from dark to light count (plusp (aref counts v))))
                    (beside (loop for v from dark to light
                                  count (and (plusp (aref counts v))
                                             (or (and (> v 0) (plusp (aref counts (1- v))))
                                                 (and (< v 255) (plusp (aref counts (1+ v)))))))))
               (< (* 2 beside) used)))
        (and grid (>= (length glyphs) 40)
             (let ((rows (make-array 0 :element-type 'double-float)))
               (nth-value 2 (picture-block-grid
                             (loop for g in (likeness-sample glyphs 400)
                                   collect (multiple-value-bind (scores room) (glyph-block-scores g rows)
                                             (setf rows room)
                                             scores)))))))))

;;; Characters copied among the scanned pictures
;;;
;;; How alike characters of the same shape typically are is measured on each
;;; picture apart, and only pictures where they differ by *JUDGED-ALIKE-LEAST* or more
;;; are judged: on a picture drawn rather than scanned, or smoothed, every e is
;;; the same. A picture whose blank paper strays by less than half a grey level
;;; and whose characters' cores by a grey level or less was drawn by a program,
;;; and its characters have no grain of their own; paper alone tells nothing, as
;;; a scanner set to make its paper white leaves the grain of the ink untouched.
;;; The characters of a picture whose characters differ by less than 4 grey
;;; levels, but by *EXACT-GRAIN-LEAST* or more, are sought for copies the same
;;; pixel for pixel alone, worth a look at most: the steps of a JPEG saved and
;;; kept without loss, or of a picture of few grey levels, can make two honest
;;; prints the same, grain and all.
;;;
;;; Two characters are set beside each other by the less of their pictures'
;;; likeness, ALIKE. They are copies when they share a block of pixels the same,
;;; grey level for grey level, with grain of their own (EXACT-COPIES): a strong
;;; sign, but not on a JPEG's grid. They are also copies when they are alike
;;; to half of ALIKE in their ink, worth a look; a strong sign only when their
;;; ink is the same in every pixel, and then not for characters without grain of
;;; their own, of pictures kept as JPEGs, of fewer than 20 pixels of ink, or
;;; whose cores stray by less than half what their page's typically do (smoothed
;;; by the scanner's software). Or they are copies when each is the other's
;;; nearest, nearer than three quarters of ALIKE, and at least twice as near each
;;; other as either is to the next of its shape: two prints of a character are as
;;; far from each other as from the rest, but a copy saved again as a JPEG is
;;; near its source alone. Copies told by strong signs are gathered into groups,
;;; and copies worth a look into groups of their own, so that a character comes
;;; into a strong group only by a strong sign. Marks twice as tall as the taller
;;; characters, pieces of a table's border, are no characters; a group taller by
;;; half than the type of its pages, or at the same place on most pages, is laid
;;; on by software (a stamp, a logo, a signature), which only says how it is
;;; named.

(defun faint-pictures (pictures)
  "A table of the pictures of PICTURES (PICTURE-LIKENESS) whose prints differ,
though too little to be judged by their likeness: those sought for copies
the same pixel for pixel alone, each its likeness."
  (let ((kept (make-hash-table :test 'equal)))
    (loop for (key alike) in pictures
          when (and alike (>= alike *exact-grain-least*) (not (judged-alike-p alike)))
            do (setf (gethash key kept) alike))
    kept))

(defun stepped-pictures (glyphs dct)
  "A table of the pictures of GLYPHS whose grey levels are stepped alike for
every print (STEPPED-PICTURE-P), each :LEVELS when by its few grey levels and
:GRID when by the JPEG blocks its characters show, DCT listing the pictures
kept as JPEGs, which are not asked the second (their pairs on the grid are
told by SAME-STRIPS)."
  (let ((by (make-hash-table :test 'equal)) (out (make-hash-table :test 'equal)))
    (dolist (g glyphs) (push g (gethash (picture-key g) by)))
    (loop for key being the hash-keys of by using (hash-value members)
          do (cond ((stepped-picture-p members nil) (setf (gethash key out) :levels))
                   ((and (not (member (car key) dct)) (stepped-picture-p members t)) (setf (gethash key out) :grid))))
    out))

(defun stepped-pair-p (a b stepped grids)
  "True when the characters A and B may be the same pixel for pixel by their
picture's steps (STEPPED, STEPPED-PICTURES): one is on a picture of few grey
levels, or on one whose characters show a JPEG's blocks, and then, when its
grid is known from the whole picture (GRIDS, JPEG-HISTORY), only a whole
number of blocks apart on it (ON-ONE-GRID-P). Pairs at any other offset are
judged as on any page: a piece pasted at a chance place lies off the grid 63
times in 64."
  (flet ((stepped-p (g)
           (case (gethash (picture-key g) stepped)
             (:levels t)
             (:grid (or (not (assoc (glyph-picture g) grids)) (on-one-grid-p a b grids))))))
    (or (stepped-p a) (stepped-p b))))

(defun uneven-pictures (pictures)
  "A table of the pictures of PICTURES (PICTURE-LIKENESS) too uneven to be
judged whose characters are sought for copies all the same, by (PICTURE .
PAGE): those with an UNEVEN likeness."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key nil nil nil nil nil nil uneven) in pictures when uneven do (setf (gethash key table) t))
    table))

(defun apart-peers (judged uneven)
  "A function of a character of JUDGED giving those that could be the same
character, as GLYPH-PEERS gives them: for one on a picture of UNEVEN
\(UNEVEN-PICTURES), those of its own picture and of the pictures not
UNEVEN; for any other, those of the pictures not UNEVEN only. Prints of a
picture too uneven to judge are no measure of a judged page's, nor its
neighbours' uneven prints of its own; but a letter brought from a judged
page onto it is sought there. The vector given is the same each time, as
GLYPH-PEERS gives it."
  (let ((even (glyph-peers (remove-if (lambda (g) (gethash (picture-key g) uneven)) judged)))
        (own (make-hash-table :test 'equal))
        (room (make-array 0 :adjustable t :fill-pointer 0)))
    (loop for key being the hash-keys of uneven
          do (setf (gethash key own) (glyph-peers (remove key judged :key #'picture-key :test-not #'equal))))
    (lambda (g)
      (let ((mine (gethash (picture-key g) own)))
        (if (null mine)
            (funcall even g)
            (progn (setf (fill-pointer room) 0)
                   (loop for p across (funcall mine g) do (vector-push-extend p room))
                   (loop for p across (funcall even g) do (vector-push-extend p room))
                   room))))))

(defun uneven-pair-p (a b uneven)
  "True when the character A or B is on a picture of UNEVEN (UNEVEN-PICTURES)."
  (or (gethash (picture-key a) uneven) (gethash (picture-key b) uneven)))

(defstruct (copy-joins (:constructor %make-copy-joins) (:copier nil) (:predicate nil))
  "The groups of copies being gathered among GLYPHS: INDEX, each glyph's place
in them; STRONG and LOOK, the parents of the groups of each strength (each
place its own root at first, as MAKE-DISJOINT-SETS makes them), and BACKED,
those of the pairs told copies only by a sign of another kind at one of them,
kept apart so that they neither take on nor lend a reason; CLOSEST, the least
difference of each group by (FAMILY . ROOT), FAMILY :strong, :look or :backed;
BLOCKS, the widest block found the same of each glyph by (FAMILY . GLYPH); WHY,
why a glyph's copy is worth a look at most."
  glyphs (index (make-hash-table :test 'eq)) strong look backed
  (closest (make-hash-table :test 'equal)) (blocks (make-hash-table :test 'equal)) (why (make-hash-table :test 'eq)))

(defun make-copy-joins (glyphs)
  "New COPY-JOINS of GLYPHS, each a group of its own."
  (let ((joins (%make-copy-joins :glyphs glyphs :strong (make-disjoint-sets (length glyphs))
                                 :look (make-disjoint-sets (length glyphs))
                                 :backed (make-disjoint-sets (length glyphs)))))
    (loop for g in glyphs for k from 0
          do (setf (gethash g (copy-joins-index joins)) k))
    joins))

(defun copy-family (joins family)
  "The parents of the groups of FAMILY in JOINS: :strong, :look or :backed."
  (ecase family
    (:strong (copy-joins-strong joins))
    (:look (copy-joins-look joins))
    (:backed (copy-joins-backed joins))))

(defun join-copies (joins a b d &key block reason (strength :strong))
  "Join in JOINS the glyphs A and B as copies of STRENGTH, D apart, BLOCK the
widest block they share the same, REASON why they are worth a look at most.
STRENGTH :backed joins a pair told a copy only by a sign of another kind at
one of the two, in groups of their own (COPY-GROUPS)."
  (let* ((parent (copy-family joins strength))
         (index (copy-joins-index joins)) (closest (copy-joins-closest joins)) (blocks (copy-joins-blocks joins))
         (ra (set-root parent (gethash a index))) (rb (set-root parent (gethash b index))))
    (setf (gethash (cons strength (join-sets parent ra rb)) closest)
          (min d (or (gethash (cons strength ra) closest) d) (or (gethash (cons strength rb) closest) d)))
    (dolist (g (list a b))
      (when block
        (let ((was (gethash (cons strength g) blocks)))
          (when (or (null was) (> (third block) (third was)))
            (setf (gethash (cons strength g) blocks) block))))
      (when reason (setf (gethash g (copy-joins-why joins)) reason)))))

(defun join-exact-copies (joins grids stepped uneven)
  "Join in JOINS the characters of the same pixels (EXACT-COPIES), however
far apart: worth a look on a JPEG's grid, on a page STEPPED, on one whose
prints are too alike to judge, or on one too UNEVEN to judge
\(UNEVEN-PICTURES), however many pixels of ink they share: no count of pixels
keeps honest pairs out and copies in there (doc/measures.org). Two values:
how many strips were left out, and a table of those within two pages of
their copy, set beside no other."
  (let ((settled (make-hash-table :test 'eq)))
    (multiple-value-bind (groups pairs left) (exact-copies (copy-joins-glyphs joins) :grids grids)
      (declare (ignore groups))
      (loop for (a b block grid) in pairs
            do (cond (grid (join-copies joins a b 0 :block block :reason :grid :strength :look))
                     (t (cond ((stepped-pair-p a b stepped grids)
                               (join-copies joins a b 0 :block block :reason :stepped :strength :look))
                              ((uneven-pair-p a b uneven)
                               (join-copies joins a b 0 :block block :reason :uneven :strength :look))
                              ((and (glyph-alike a) (glyph-alike b))
                               (join-copies joins a b 0 :block block))
                              ;; the same pixels may be the same steps of a JPEG's or a posterising's levels
                              (t (join-copies joins a b 0 :block block :reason :faint :strength :look)))
                        (when (<= (abs (- (glyph-page a) (glyph-page b))) 2)
                          (setf (gethash a settled) t (gethash b settled) t)))))
      (values left settled))))

(defun nearest-copies (judged peers settled)
  "Two values: a table of each character of JUDGED not SETTLED to its nearest
among its PEERS (GLYPH-PEERS) (P D NEXT COUNTED) when nearer than three quarters
of its picture's likeness, NEXT the distance to the next within twice it; and
the characters not judged, too few pixels left beside any other."
  (let ((nearest (make-hash-table :test 'eq)) (not-judged '()))
    (loop for g in judged for k from 0
          do (when (zerop (mod k 50)) (job-check-stop))
             (unless (gethash g settled)
               (let ((near (funcall peers g)) (alike (glyph-alike g)))
                 (multiple-value-bind (p d judged counted) (nearest-glyph g near (* 3/4 alike))
                   (unless judged (push g not-judged))
                   (when p
                     (setf (gethash g nearest)
                           (list p d (nth-value 1 (nearest-glyph g near (* 2 alike) p)) counted)))))))
    (values nearest (nreverse not-judged))))

(defparameter *backed-stroke-times* 4
  "How many times as near as prints of one character typically come, and as
the next print of either, two strokes alone must lie for a sign of another
kind at one of them to tell them a copy (NEAREST-COPY-P).")

(defun nearest-copy-p (g p d next theirs type-height type-width &optional backed)
  "True when the characters G and P, D apart, are copies by likeness: alike
to half of their likeness, or each the other's nearest (THEIRS, P's nearest
entry) twice as near as the NEXT of either; no marks without grain, pieces
of rules (TYPE-HEIGHT and TYPE-WIDTH being the type's), or strokes alone but
by the paper about them too. Strokes whose paper differs are copies still
when a sign of another kind stands at one of them and not at the other
\(BACKED, a function of a character, or NIL), each the other's nearest and
*BACKED-STROKE-TIMES* as near as their likeness and as the next of either:
a copy laid where the page was changed, its source where it was not. For
those the value is :BACKED, so that they are told so and back no other
sign in turn (JOIN-NEAREST-COPIES)."
  (let ((both (min (glyph-alike g) (glyph-alike p))))
    (and (or (<= d (/ both 2))
             (and theirs (eq (first theirs) g) next (third theirs) (< d (* 3/4 both))
                  (<= (* 2 d) next) (<= (* 2 d) (third theirs))))
         ;; the same pixel for pixel without grain of their own: marks, not copies
         (not (and (glyph-bare g) (same-pixels-p g p)))
         ;; pieces of rules are no characters; strokes alone come alike by chance, and tell a copy only by the paper
         ;; about them too, each the other's nearest
         (not (and (plusp d) (or (rule-piece-p g type-height type-width) (rule-piece-p p type-height type-width))))
         (or (not (plusp d))
             (not (or (shapeless-glyph-p g) (shapeless-glyph-p p)))
             (and theirs (eq (first theirs) g)
                  (or (<= (glyph-ring-distance g p) (/ both 2))
                      (let ((far (* *backed-stroke-times* d)))
                        (and backed next (third theirs) (<= far both) (<= far next) (<= far (third theirs))
                             (not (eq (not (funcall backed g)) (not (funcall backed p))))
                             :backed))))))))

(defparameter *uneven-counted-share* 1/4
  "How much, at least, of the ink of a typical character of their picture
two characters on a picture too uneven to judge must be set beside each
other over, the ink the scanner clipped left out, the lesser of the two ways
\(UNEVEN-COPY-P): a fragment holds too little to tell. Measured on the
picture's own characters, so a photograph at a smaller scale than the scans
beside it is judged by its own type. See doc/measures.org.")

(defun uneven-scales (judged uneven)
  "A table of each picture of UNEVEN (UNEVEN-PICTURES), by (PICTURE . PAGE),
to the size of its type, measured on its characters among JUDGED: (TALL .
INK), TALL the height of its taller type (UPPER-HEIGHT), INK the middle of
its characters' ink."
  (let ((by (make-hash-table :test 'equal)) (out (make-hash-table :test 'equal)))
    (dolist (g judged) (when (gethash (picture-key g) uneven) (push g (gethash (picture-key g) by))))
    (loop for key being the hash-keys of by using (hash-value members)
          do (setf (gethash key out) (cons (or (upper-height members) 0) (median-of (mapcar #'glyph-ink members)))))
    out))

(defun isolated-pair-p (g mine theirs)
  "True when the character G and its nearest, MINE (P D NEXT COUNTED as
NEAREST-COPIES gives them, THEIRS P's), are each the other's nearest and
three times as near as the next of either: a pair standing apart from the
other prints of its shape, as a copy and its source do."
  (destructuring-bind (p d next counted) mine
    (declare (ignore p counted))
    (and theirs (eq (first theirs) g) next (third theirs) (<= (* 3 d) next) (<= (* 3 d) (third theirs)))))

(defun moved-alike-p (o q g p)
  "True when the character Q lies from O as P lies from G, or as G lies from
P, to 3 pixels each way: O and Q moved as one with G and P, as the letters
of a word copied together are."
  (let ((dx (- (glyph-x0 p) (glyph-x0 g))) (dy (- (glyph-y0 p) (glyph-y0 g)))
        (ex (- (glyph-x0 q) (glyph-x0 o))) (ey (- (glyph-y0 q) (glyph-y0 o))))
    (or (and (<= (abs (- ex dx)) 3) (<= (abs (- ey dy)) 3))
        (and (<= (abs (+ ex dx)) 3) (<= (abs (+ ey dy)) 3)))))

(defun likeness-about (g p judged peers nearest &optional own-line)
  "How alike the prints about the characters G and P typically are: the
middle of ALIKE-CHARACTERS within *UNEVEN-WITHIN* of the characters of their
picture among JUDGED whose rows meet the rows of either, set beside their
PEERS. Left out are those whose nearest (NEAREST) lies from them as P lies
from G, or G from P, to 3 pixels, as the other letters of a word copied with
G or P do. Each is set first beside the prints of its own line only, so that
a line from a calmer source, a receipt's photographed on a letter, is
measured by its own prints and not the page's; where fewer than 5 of them
have one so near, beside the page's, but for those of the other line when G
and P stand on different lines, as a word copied from one to the other
leaves its letters alike across them. Where fewer than 5 are left: :PAGE when
some were left out, a line of little but the pair and its fellows, to be
judged by the page; else NIL, a line too short to tell. With OWN-LINE, the
prints of their own line only, NIL where those cannot tell."
  (flet ((meets (o c) (and (< (glyph-y0 o) (glyph-y1 c)) (< (glyph-y0 c) (glyph-y1 o)))))
    (let* ((rows (remove-if-not (lambda (o)
                                  (and (equal (picture-key o) (picture-key g)) (not (eq o g)) (not (eq o p))
                                       (or (meets o g) (meets o p))))
                                judged))
           (about (remove-if (lambda (o)
                               (let ((mine (gethash o nearest))) (and mine (moved-alike-p o (first mine) g p))))
                             rows))
           (apart (not (meets g p))))
      (multiple-value-bind (alike sampled near middle)
          (alike-characters about peers :within *uneven-within* :beside #'meets)
        (declare (ignore alike))
        (cond ((< sampled 5) (and (not own-line) (< (length about) (length rows)) :page))
              ((>= near 5) middle)
              (own-line nil)
              (t (multiple-value-bind (alike sampled near middle)
                     (alike-characters about peers
                                       :within *uneven-within*
                                       :beside (lambda (o q)
                                                 (not (and apart
                                                           (or (and (meets o g) (meets q p))
                                                               (and (meets o p) (meets q g)))))))
                   (declare (ignore alike sampled))
                   (and (>= near 5) middle))))))))

(defun uneven-copy-p (g mine theirs scales judged peers nearest)
  "True when the character G, on a picture too uneven to judge
\(UNEVEN-PICTURES), and its nearest, MINE (P D NEXT COUNTED as NEAREST-COPIES
gives them, THEIRS P's), are copies by likeness. Each is at least half as tall
as its picture's taller type, not both without grain of their own (GLYPH-BARE:
bold letters clipped to one grey and strokes of a monospace column so clipped
came alike by their edges on honest phone pages), and the two are set beside
each other over *UNEVEN-COUNTED-SHARE* of its typical character's ink or more
\(SCALES, UNEVEN-SCALES), the next of G's shape three times as far. On one
picture they also stand apart from the other prints of their shape
\(ISOLATED-PAIR-P) and are alike to a quarter of the lesser of their likeness
within *UNEVEN-WITHIN* and the likeness of the prints about them
\(LIKENESS-ABOUT, among JUDGED, set beside their PEERS, by NEAREST; for a stroke
alone, SHAPELESS-GLYPH-P, the prints of their own line only). P on a judged
page, whose prints a character of an uneven page is set beside but not the other
way, as a letter brought from a clean page leaves it, need be alike to a quarter
of that page's likeness only. On such a picture prints come near each other far
more often than on a scan judged, so only a pair as near as a copy stays comes
through; specks, dots and dashes are left out, which come near by chance."
  (destructuring-bind (p d next counted) mine
    (destructuring-bind (tall . ink) (gethash (picture-key g) scales)
      (and next (<= (* 3 d) next)
           (every (lambda (c) (>= (* 2 (glyph-box-height c)) tall)) (list g p))
           (not (and (glyph-bare g) (glyph-bare p)))
           (if (equal (picture-key g) (picture-key p))
               (and (isolated-pair-p g mine theirs)
                    (>= (min counted (fourth theirs)) (* *uneven-counted-share* ink))
                    (<= (* 4 d) (min (glyph-alike g) (glyph-alike p)))
                    ;; strokes alone come alike by chance: only their own line's prints can say how alike
                    (let ((about (likeness-about g p judged peers nearest
                                                 (or (shapeless-glyph-p g) (shapeless-glyph-p p)))))
                      (or (eq about :page) (and about (<= (* 4 d) about)))))
               (and (>= counted (* *uneven-counted-share* ink)) (<= (* 4 d) (glyph-alike p))))))))

;;; Copies saved again as a JPEG with the page's own steps

(defstruct (jpeg-cut (:copier nil) (:predicate nil))
  "The 8-by-8 blocks of a picture kept as a JPEG round one of its characters
\(JPEG-CUT-OF). X0 Y0 is the first pixel of the first block in the
picture, WIDTH and HEIGHT the blocks' size in pixels, PIXELS their grey
levels a row after another, and STEPS the JPEG's 64 luminance steps, each
at its frequency across plus eight times down, a vector shared by every
character of the picture."
  (x0 0 :type fixnum) (y0 0 :type fixnum) (width 0 :type fixnum) (height 0 :type fixnum) pixels steps)

(defparameter *jpeg-cut-margin* 2
  "How many pixels round a character's box a copy of it is taken to carry
with it (RESAVED-COPY): its blur and the paper next to its ink. The blocks
of a JPEG-CUT reach this far at least.")

(defun jpeg-corner-steps (grey width height colours table)
  "The steps of TABLE (a JPEG's 64 luminance steps in the order it keeps
them), each at its frequency across plus eight times down, as 64 double
floats, when the picture GREY (WIDTH by HEIGHT, in COLOURS as PICTURE-GREY
gives them) lies on them on the grid from its corner, within
*REQUANTISED-CORNER-OFF* of a step (JPEG-GRID): a JPEG decoded as it was
saved. NIL for a picture turned, cropped or changed after it was decoded,
or for a table holding a step of nothing, which no JPEG save rounds by."
  (when (and (= (length table) 64) (every (lambda (q) (and (realp q) (>= q 1))) table))
    (let ((steps (make-array 64 :element-type 'double-float))
          (first (loop for k from 1 to 5 collect (aref *zigzag* k))))
      (dotimes (k 64) (setf (aref steps (aref *zigzag* k)) (float (elt table k) 1d0)))
      (multiple-value-bind (x y off)
          (jpeg-grid grey (clipped-pixels grey colours) width height (coerce first '(simple-array fixnum (*)))
                     (map '(simple-array double-float (*)) (lambda (p) (aref steps p)) first) '(0))
        (and x (= x 0) (= y 0) (<= off *requantised-corner-off*) steps)))))

(defun jpeg-cut-of (grey width height glyph steps)
  "The JPEG-CUT of GLYPH on the picture GREY (WIDTH by HEIGHT) kept as a JPEG
whose grid begins at its corner and whose steps are STEPS (JPEG-CORNER-STEPS):
the blocks holding its box and *JPEG-CUT-MARGIN* pixels round it. NIL when
they would pass the picture's edge."
  (declare (type grey-pixels grey) (type fixnum width height))
  (let* ((m *jpeg-cut-margin*)
         (x0 (* 8 (floor (- (glyph-x0 glyph) m) 8))) (y0 (* 8 (floor (- (glyph-y0 glyph) m) 8)))
         (x1 (* 8 (ceiling (+ (glyph-x1 glyph) m) 8))) (y1 (* 8 (ceiling (+ (glyph-y1 glyph) m) 8))))
    (when (and (>= x0 0) (>= y0 0) (<= x1 width) (<= y1 height))
      (let* ((across (- x1 x0)) (down (- y1 y0))
             (pixels (make-array (* across down) :element-type '(unsigned-byte 8))))
        (dotimes (j down)
          (replace pixels grey :start1 (* j across) :start2 (+ (* (+ y0 j) width) x0)))
        (make-jpeg-cut :x0 x0 :y0 y0 :width across :height down :pixels pixels :steps steps)))))

(defstruct (resave-room (:copier nil) (:predicate nil))
  "Room for trial saves (RESAVED-COPY), made once for many: LAID the blocks
of a character with another laid over them, grown as a larger character
needs, and ROWS, OUT and BACK the work of one block's frequencies."
  (laid (make-array 4096 :element-type '(unsigned-byte 8)) :type grey-pixels)
  (rows (make-array 64 :element-type 'double-float) :type (simple-array double-float (64)))
  (out (make-array 64 :element-type 'double-float) :type (simple-array double-float (64)))
  (back (make-array 64 :element-type 'double-float) :type (simple-array double-float (64))))

(defun requantise-block (pixels across x0 y0 steps room)
  "The 8-by-8 block of PIXELS (grey levels, ACROSS to a row) whose first pixel
is at X0, Y0 saved as a JPEG with STEPS (JPEG-CUT-STEPS) and decoded again,
in place: its frequencies (BLOCK-ALL-FREQUENCIES) taken about the grey level
128 as a JPEG takes them, rounded to whole steps, turned back into pixels
and made whole grey levels from 0 to 255. ROOM is a RESAVE-ROOM."
  (declare (type grey-pixels pixels) (type (simple-array double-float (*)) steps) (type fixnum across x0 y0)
           (optimize speed))
  (let ((basis *block-basis*) (out (resave-room-out room)) (back (resave-room-back room)))
    (declare (type (simple-array double-float (64)) basis out back))
    (unless (block-all-frequencies pixels across x0 y0 (resave-room-rows room) out)
      ;; a block of one grey has its mean alone
      (fill out 0d0)
      (setf (aref out 0) (* 8d0 (aref pixels (+ (* y0 across) x0)))))
    (decf (aref out 0) 1024d0)
    (dotimes (k 64)
      (let* ((q (aref steps k)) (r (/ (aref out k) q)))
        (declare (type (double-float -1d6 1d6) r))
        (setf (aref out k) (* q (the fixnum (round r))))))
    ;; back: the rows' sums of the frequencies down, then each pixel's across
    (dotimes (y 8)
      (dotimes (u 8)
        (let ((s 0d0))
          (declare (type double-float s))
          (dotimes (v 8) (incf s (* (aref basis (+ (* v 8) y)) (aref out (+ (* v 8) u)))))
          (setf (aref back (+ (* y 8) u)) s))))
    (dotimes (y 8)
      (dotimes (x 8)
        (let ((s 128d0))
          (declare (type double-float s))
          (dotimes (u 8) (incf s (* (aref basis (+ (* u 8) x)) (aref back (+ (* y 8) u)))))
          (setf (aref pixels (+ (* (+ y0 y) across) x0 x))
                (max 0 (min 255 (the fixnum (round (max -1d6 (min 1d6 s))))))))))
    pixels))

(defun resaved-copy (copy source room)
  "How near COPY comes to what a JPEG save makes of SOURCE laid over it, two
characters on pictures kept as JPEGs with the same steps (JPEG-CUT-OF).
SOURCE, moved by up to a pixel either way to lie best over COPY, is laid
over COPY's box and *JPEG-CUT-MARGIN* pixels round it; the blocks holding
them are saved with the JPEG's steps and decoded again (REQUANTISE-BLOCK),
in ROOM, a RESAVE-ROOM. As two values, over COPY's box: the root of the mean
squared difference of COPY from that, and of COPY from SOURCE as it lies. A
character copied within a JPEG and saved again with the same steps comes
out as that save makes it, so the first is far less than the second; the
next print of a character differs by its grain, which no save takes away,
unless the steps are coarse beside the grain (RESAVED-COPIES). NIL when
either has no cut, their steps differ, their boxes differ in size by more
than a pixel, or SOURCE lies a whole number of blocks across and down from
COPY, where a save makes two clean prints alike block for block."
  (let ((c (glyph-jpeg-cut copy)) (s (glyph-jpeg-cut source)) (m *jpeg-cut-margin*))
    (unless (and c s (let ((a (jpeg-cut-steps c)) (b (jpeg-cut-steps s))) (or (eq a b) (equalp a b)))
                 (<= (abs (- (glyph-box-width copy) (glyph-box-width source))) 1)
                 (<= (abs (- (glyph-box-height copy) (glyph-box-height source))) 1))
      (return-from resaved-copy nil))
    (let ((cx (jpeg-cut-x0 c)) (cy (jpeg-cut-y0 c)) (cw (jpeg-cut-width c)) (ch (jpeg-cut-height c))
          (cp (jpeg-cut-pixels c)) (sx (jpeg-cut-x0 s)) (sy (jpeg-cut-y0 s)) (sw (jpeg-cut-width s))
          (sh (jpeg-cut-height s)) (sp (jpeg-cut-pixels s))
          (ox (- (glyph-x0 source) (glyph-x0 copy))) (oy (- (glyph-y0 source) (glyph-y0 copy)))
          (x0 (glyph-x0 copy)) (y0 (glyph-y0 copy)) (x1 (glyph-x1 copy)) (y1 (glyph-y1 copy)))
      (declare (type grey-pixels cp sp) (type fixnum cx cy cw ch sx sy sw sh ox oy x0 y0 x1 y1 m))
      (flet ((source-at (x y dx dy)
               ;; the source's grey at the copy's pixel X, Y, the source moved DX, DY; -1 off its cut
               (declare (type fixnum x y dx dy))
               (let ((u (- (+ x ox dx) sx)) (v (- (+ y oy dy) sy)))
                 (declare (type fixnum u v))
                 (if (and (< -1 u sw) (< -1 v sh)) (aref sp (+ (* v sw) u)) -1)))
             (copy-at (x y)
               (declare (type fixnum x y))
               (aref cp (+ (* (- y cy) cw) (- x cx)))))
        (declare (inline source-at copy-at))
        (let ((best nil) (bdx 0) (bdy 0))
          (declare (type fixnum bdx bdy))
          (loop for dy of-type fixnum from -1 to 1
                do (loop for dx of-type fixnum from -1 to 1
                         do (when (loop for y of-type fixnum from (- y0 m) below (+ y1 m)
                                        always (loop for x of-type fixnum from (- x0 m) below (+ x1 m)
                                                     always (>= (source-at x y dx dy) 0)))
                              (let ((sum 0))
                                (declare (type fixnum sum))
                                (loop for y of-type fixnum from y0 below y1
                                      do (loop for x of-type fixnum from x0 below x1
                                               do (incf sum (expt (- (copy-at x y) (source-at x y dx dy)) 2))))
                                (when (or (null best) (< sum best)) (setf best sum bdx dx bdy dy))))))
          ;; a whole number of blocks apart, a save makes two clean prints alike block for block
          (when (and best (not (and (zerop (mod (+ ox bdx) 8)) (zerop (mod (+ oy bdy) 8)))))
            (when (< (length (resave-room-laid room)) (* cw ch))
              (setf (resave-room-laid room) (make-array (* cw ch) :element-type '(unsigned-byte 8))))
            (let ((laid (resave-room-laid room)) (n (* (- x1 x0) (- y1 y0))) (sum 0))
              (declare (type grey-pixels laid) (type fixnum n sum))
              (replace laid cp :end2 (* cw ch))
              (loop for y of-type fixnum from (- y0 m) below (+ y1 m)
                    do (loop for x of-type fixnum from (- x0 m) below (+ x1 m)
                             do (setf (aref laid (+ (* (- y cy) cw) (- x cx)))
                                      ;; never off the cut here, where the source was found to lie
                                      (max 0 (source-at x y bdx bdy)))))
              (loop for by of-type fixnum from 0 below ch by 8
                    do (loop for bx of-type fixnum from 0 below cw by 8
                             do (requantise-block laid cw bx by (jpeg-cut-steps c) room)))
              (loop for y of-type fixnum from y0 below y1
                    do (loop for x of-type fixnum from x0 below x1
                             do (incf sum (expt (- (copy-at x y) (aref laid (+ (* (- y cy) cw) (- x cx)))) 2))))
              (values (sqrt (/ sum n 1d0)) (sqrt (/ best n 1d0))))))))))

(defparameter *resaved-copy-most* 1/2
  "How near, at most, a character must come to what a JPEG save with its
page's steps makes of another laid over it, against how near it comes to
that other as it lies (RESAVED-COPY), for the two to be named a copy saved
again: half as far. Characters copied within a JPEG and saved again with
the same steps came to 0.18 to 0.37 of it; the nearest prints of the honest
pages they were made from to 0.63 at the least (doc/measures.org).")

(defparameter *resaved-copy-least* 2
  "How far apart, at least, in grey levels (the root of the mean squared
difference over its box), a character and another must lie as they are
for a save to be told from their likeness (RESAVED-COPY): nearer, two clean
prints come out of a JPEG's steps alike.")

(defparameter *resaved-alike-most* 1/4
  "How near, at most, a character must come to what a JPEG save with its
page's steps makes of another laid over it, against how alike prints of
one character typically are on its page (GLYPH-ALIKE), for the two to be
named a copy saved again (RESAVED-CLOSE-P). See doc/measures.org.")

(defparameter *resaved-ink-least* 100
  "How many pixels of ink, at least, each of two characters must have to be
set beside what a JPEG save makes of the other (RESAVED-PAIR-P). A stroke
alone, a dash or a stop lies in a block or two, which a JPEG's steps make
alike for clean prints. See doc/measures.org.")

(defparameter *resaved-controls* 4
  "How many other prints of a character's shape, the nearest to it, are laid
over it as its source was, to see whether a save with the page's steps
makes them into it too (RESAVED-CONTROLS-P).")

(defparameter *resaved-controls-within* 30
  "How far, at most, in grey levels (the root of the mean squared difference
of their ink, GLYPH-DISTANCE), another print may lie from a character to be
laid over it as its source was (RESAVED-CONTROLS-P): as far as prints of one
character are counted alike at all (ALIKE-CHARACTERS).")

(defun resaved-close-p (copy other room)
  "True when COPY comes as near to what a JPEG save makes of OTHER laid over
it as a copy saved again does (RESAVED-COPY, in ROOM): *RESAVED-COPY-MOST*
of the way or less, within *RESAVED-ALIKE-MOST* of how alike their page's
prints are; as a second value, true when it was measured at all, and as a
third how far apart the two lie as they are."
  (multiple-value-bind (laid apart) (resaved-copy copy other room)
    (values (and laid (<= laid (* *resaved-copy-most* apart))
                 (<= laid (* *resaved-alike-most* (min (glyph-alike copy) (glyph-alike other)))))
            (and laid t)
            apart)))

(defparameter *resaved-page-sample* 60
  "How many characters of a page, at most, spread over it, are each set
beside the nearest print of their shape by a trial save (RESAVED-PAGE-P),
to see how the page's steps treat honest prints.")

(defparameter *resaved-page-least* 20
  "How many of those, at least, must be measured for a character of the page
to be named a copy saved again (RESAVED-PAGE-P): fewer tell nothing of how
the page's steps treat honest prints.")

(defparameter *resaved-page-most* 1/50
  "The largest share of the characters measured on a page whose nearest print
may come as near to a trial save as a copy does for any of its characters to
be named (RESAVED-PAGE-P). Where a JPEG's steps are coarse beside the
prints' grain, or the prints were drawn alike, a print laid over another
falls within the steps' rounding of it and comes back as it, and many do;
a copy is one character among hundreds.")

(defun resaved-pair-p (copy source type-height type-width)
  "True when COPY and SOURCE may be set beside each other by a trial save
\(RESAVED-COPY): both on pictures kept as JPEGs (GLYPH-JPEG-CUT) whose
prints were judged (GLYPH-ALIKE), each of *RESAVED-INK-LEAST* pixels of ink
or more, neither a mark without grain of its own nor a piece of a rule
\(TYPE-HEIGHT and TYPE-WIDTH being the type's). A stroke alone is set beside
others so too: the save takes away no print's grain, whatever its shape."
  (and (glyph-jpeg-cut copy) (glyph-jpeg-cut source) (glyph-alike copy) (glyph-alike source)
       (notany (lambda (g) (or (< (glyph-ink g) *resaved-ink-least*) (glyph-bare g)
                               (rule-piece-p g type-height type-width)))
               (list copy source))))

(defun resaved-controls-p (copy source others room)
  "True when none of the *RESAVED-CONTROLS* prints of OTHERS (COPY's peers,
GLYPH-PEERS) nearest COPY, within *RESAVED-CONTROLS-WITHIN*, SOURCE apart,
comes as near to a trial save laid over COPY as a copy does
\(RESAVED-CLOSE-P, in ROOM): only the source gives a copy back."
  (let ((nearest (sort (loop for o across others
                             for d = (and (not (eq o copy)) (not (eq o source)) (glyph-jpeg-cut o) (glyph-alike o)
                                          (glyph-distance copy o (expt *resaved-controls-within* 2)))
                             when d collect (cons d o))
                       #'< :key #'car)))
    (loop for (nil . o) in nearest
          repeat *resaved-controls*
          never (resaved-close-p copy o room))))

(defun resaved-page-p (members suspects peers type-height type-width room)
  "True when a trial save leaves honest prints apart on a page: of up to
*RESAVED-PAGE-SAMPLE* of its characters MEMBERS spread over it, SUSPECTS
apart, fit to be so measured (RESAVED-PAIR-P, TYPE-HEIGHT and TYPE-WIDTH
being the type's) beside the nearest of their PEERS within twice their
likeness, *RESAVED-PAGE-LEAST* or more are measured and *RESAVED-PAGE-MOST*
of them or fewer come as near as a copy (RESAVED-CLOSE-P, in ROOM)."
  (let* ((fit (remove-if (lambda (g) (or (member g suspects) (not (glyph-jpeg-cut g))
                                         (< (glyph-ink g) *resaved-ink-least*)))
                         members))
         (step (max 1 (floor (length fit) *resaved-page-sample*))) (measured 0) (close 0))
    (loop for g in fit by (lambda (rest) (nthcdr step rest))
          repeat *resaved-page-sample*
          do (let ((p (nearest-glyph g (funcall peers g) (* 2 (glyph-alike g)))))
               (when (and p (resaved-pair-p g p type-height type-width))
                 (multiple-value-bind (is counted) (resaved-close-p g p room)
                   (when counted (incf measured))
                   (when is (incf close))))))
    (and (>= measured *resaved-page-least*) (<= close (* *resaved-page-most* measured)))))

(defun resaved-copies (judged nearest type-height type-width peers)
  "The characters of NEAREST (NEAREST-COPIES) that are copies saved again as a
JPEG with their page's steps, as a table of each to its source: each comes
as near to a trial save of its nearest laid over it as a copy does
\(RESAVED-CLOSE-P), the two *RESAVED-COPY-LEAST* grey levels apart or more
and fit to be so set beside each other (RESAVED-PAIR-P, TYPE-HEIGHT and
TYPE-WIDTH being the type's); none of its other PEERS nearest it does
\(RESAVED-CONTROLS-P); and on its picture, of the characters JUDGED, a trial
save leaves honest prints apart (RESAVED-PAGE-P)."
  (let ((room (make-resave-room)) (close '()) (pages (make-hash-table :test 'equal))
        (out (make-hash-table :test 'eq)))
    (loop for g being the hash-keys of nearest using (hash-value (p))
          do (when (resaved-pair-p g p type-height type-width)
               (multiple-value-bind (is counted apart) (resaved-close-p g p room)
                 (declare (ignore counted))
                 (when (and is (>= apart *resaved-copy-least*))
                   (push (cons g p) close)))))
    (let ((suspects (mapcar #'car close)))
      (loop for (g . p) in close
            for key = (picture-key g)
            when (and (multiple-value-bind (fair seen) (gethash key pages)
                        (if seen
                            fair
                            (setf (gethash key pages)
                                  (resaved-page-p (remove key judged :key #'picture-key :test-not #'equal)
                                                  suspects peers type-height type-width room))))
                      (resaved-controls-p g p (copy-seq (funcall peers g)) room))
              do (setf (gethash g out) p)))
    out))

(defun join-nearest-copies (joins judged nearest type-height type-width dct grids stepped uneven peers
                            &optional backed)
  "Join in JOINS the characters of NEAREST (NEAREST-COPIES) that are copies by
likeness (NEAREST-COPY-P), on a picture too UNEVEN to judge (UNEVEN-PICTURES)
only those far nearer still (UNEVEN-COPY-P): worth a look at most, but for ink
the same in every pixel with the page's grain, on a picture not kept as a JPEG
\(DCT) nor STEPPED nor UNEVEN, over 20 pixels of ink or more, and not a whole
number of JPEG blocks apart on a picture once saved as a JPEG (ON-ONE-GRID-P,
GRIDS). Join too, but on an UNEVEN picture, worth a look, those that are what
a JPEG save with their page's steps makes of their nearest laid over them and
of no other of their PEERS, on a page whose other characters among JUDGED a
trial save leaves apart (RESAVED-COPIES), alike or not. BACKED is as
NEAREST-COPY-P takes it; strokes it alone tells a copy are joined apart,
:backed, worth a look."
  (loop with resaved-copies = (resaved-copies judged nearest type-height type-width peers)
        with scales = (uneven-scales judged uneven)
        for g being the hash-keys of nearest using (hash-value (p d next counted))
        for resaved = (gethash g resaved-copies)
        for theirs = (gethash p nearest)
        for near = (nearest-copy-p g p d next theirs type-height type-width backed)
        when (if (uneven-pair-p g p uneven)
                 (and near (uneven-copy-p g (list p d next counted) theirs scales judged peers nearest))
                 (or resaved near))
          do (cond ((uneven-pair-p g p uneven) (join-copies joins g p d :strength :look :reason :uneven))
                   (resaved (join-copies joins g p d :strength :look :reason :resaved))
                   ((eq near :backed) (join-copies joins g p d :strength :backed))
                   ((or (plusp d) (glyph-bare g) (glyph-bare p))
                    (join-copies joins g p d :strength :look))
                   ;; a JPEG keeps clean prints alike: their likeness proves nothing there
                   ((or (member (glyph-picture g) dct) (member (glyph-picture p) dct))
                    (join-copies joins g p d :strength :look :reason :jpeg))
                   ;; ink alike to the pixel is found at any offset: a JPEG of low quality flattens the cores of clean
                   ;; prints, wherever its grid falls on them
                   ((or (gethash (picture-key g) stepped) (gethash (picture-key p) stepped))
                    (join-copies joins g p d :strength :look :reason :stepped))
                   ((and (zerop d) (< counted 20))
                    (join-copies joins g p d :strength :look))
                   ((on-one-grid-p g p grids)
                    (join-copies joins g p d :strength :look :reason :grid))
                   ;; a print smoothed by the scanner's software keeps little of its grain, and comes near another so
                   ;; smoothed: likeness is proof only of prints with their page's grain
                   ((notevery (lambda (c) (and (glyph-spread c) (>= (* 2 (glyph-spread c)) (glyph-typical c))))
                              (list g p))
                    (join-copies joins g p d :strength :look :reason :smooth))
                   (t (join-copies joins g p d)))))

(defparameter *alike-near-most* 1/4
  "How near two prints of a picture that are not the same pixel for pixel
must lie, as a share of how alike its prints of one shape typically are, for
the picture to be one whose prints come alike with no grain between them
\(PICTURES-MADE-ALIKE). See doc/measures.org.")

(defparameter *alike-signs-least* 3
  "How many signs that a picture's prints come alike it must show, at the
least, to be one whose prints have no grain between them
\(PICTURES-MADE-ALIKE): pairs of prints nearer than *ALIKE-NEAR-MOST*, one
of them at the least, and groups the same pixel for pixel. See
doc/measures.org.")

(defparameter *alike-groups-least* 10
  "How many moves a picture's groups of characters the same pixel for pixel
must lie at, more than this, for it to be one that repeats its prints
\(PICTURES-MADE-ALIKE), when they also hold *ALIKE-GROUPS-SHARE* of its
characters. See doc/measures.org.")

(defparameter *alike-groups-share* 1/20
  "The share of a picture's judged characters that must lie in groups the
same pixel for pixel for the picture to be one that repeats its prints
\(PICTURES-MADE-ALIKE), when those moves number more than
*ALIKE-GROUPS-LEAST*.")

(defparameter *doubled-share-least* 1/12
  "The share of a picture's columns or rows that must be the same as the one
before them (REPEATED-PIXELS) for the picture to be one made larger by the
nearest pixel (PICTURES-MADE-ALIKE). A picture made 11/10 times as large
repeats one in eleven. See doc/measures.org.")

(defun pictures-made-alike (judged nearest copies grids doubled)
  "A table of the pictures of the characters JUDGED whose making lays prints
alike, each (PICTURE . PAGE) with the sign of it. :DOUBLED is one of
DOUBLED, the pictures whose columns or rows repeat. :NEAR is one with two
prints not the same but nearer than *ALIKE-NEAR-MOST* of how alike its
prints typically are (NEAREST, NEAREST-COPIES), not a whole number of JPEG
blocks apart on a picture of GRIDS, when such pairs and its groups of
COPIES the same pixel for pixel by a strong sign number *ALIKE-SIGNS-LEAST*
or more together. :MANY is one whose groups the same pixel for pixel by a
strong sign lie at more than *ALIKE-GROUPS-LEAST* moves and hold
*ALIKE-GROUPS-SHARE* of its judged characters or more. A move is how far
the two characters of a pair lie apart (GRID-MOVE): the letters of a word
or a line laid again share one move and count once there, as one piece."
  (let ((made (make-hash-table :test 'equal)) (characters (make-hash-table :test 'equal))
        (groups (make-hash-table :test 'equal)) (moves (make-hash-table :test 'equal))
        (held (make-hash-table :test 'equal)) (near (make-hash-table :test 'equal))
        (partners (make-hash-table :test 'eq)))
    (dolist (g judged) (incf (gethash (picture-key g) characters 0)))
    (loop for (members difference nil nil strength) in copies
          do (when (and (eq strength :strong) (zerop difference))
               (dolist (key (remove-duplicates (mapcar #'picture-key members) :test #'equal))
                 (incf (gethash key groups 0))
                 (pushnew (grid-move (first members) (second members) 0 0) (gethash key moves) :test #'equal)
                 (incf (gethash key held 0) (count key members :key #'picture-key :test #'equal)))))
    (loop for key being the hash-keys of moves using (hash-value pieces)
          do (when (and (> (length pieces) *alike-groups-least*)
                        (>= (gethash key held) (* *alike-groups-share* (gethash key characters 1))))
               (setf (gethash key made) :many)))
    (loop for g being the hash-keys of nearest using (hash-value (p d))
          do (when (and (plusp d) (< d (* *alike-near-most* (min (glyph-alike g) (glyph-alike p))))
                        (not (on-one-grid-p g p grids))
                        ;; a pair is found from each of its two characters, and counts once
                        (not (member g (gethash p partners))))
               (push p (gethash g partners))
               (dolist (key (remove-duplicates (list (picture-key g) (picture-key p)) :test #'equal))
                 (incf (gethash key near 0)))))
    (loop for key being the hash-keys of near using (hash-value pairs)
          do (when (>= (+ pairs (gethash key groups 0)) *alike-signs-least*)
               (setf (gethash key made) :near)))
    (dolist (g judged)
      (when (member (glyph-picture g) doubled) (setf (gethash (picture-key g) made) :doubled)))
    made))

(defun copies-made-alike (copies made)
  "COPIES, the groups COPIED-GLYPHS gathers, with every group the same pixel
for pixel by a strong sign that holds a character of a picture of MADE
\(PICTURES-MADE-ALIKE) made worth a look, its reason that picture's sign."
  (dolist (group copies copies)
    (when (and (eq (copy-group-strength group) :strong) (zerop (copy-group-difference group)))
      (let ((sign (some (lambda (g) (gethash (picture-key g) made)) (copy-group-glyphs group))))
        (when sign (setf (copy-group-strength group) :look (copy-group-why group) sign))))))

(defun bare-marks (judged bare)
  "The groups of the characters JUDGED the same pixel for pixel without grain
of their own, each within two pages of another, those of the words and
lines BARE (BARE-WORDS) left out."
  (let ((in-bare (make-hash-table :test 'eq)))
    (loop for (nil nil members) in bare do (dolist (g members) (setf (gethash g in-bare) t)))
    (loop for group in (exact-copies judged :grained nil)
          for near = (remove-if-not (lambda (g)
                                      (and (not (gethash g in-bare))
                                           (find-if (lambda (o)
                                                      (and (not (eq o g))
                                                           (<= (abs (- (glyph-page o) (glyph-page g))) 2)))
                                                    group)))
                                    group)
          when (cdr near) collect near)))

(defun laid-group-p (group middle pictures)
  "True when GROUP, characters copied, was laid on by software: each taller by
half than the type of its page (MIDDLE, a table by picture of that
height), or one of them at the same place on two pages of PICTURES and half
of them or more."
  (or (every (lambda (g) (> (glyph-box-height g) (* 3/2 (gethash (picture-key g) middle)))) group)
      (some (lambda (g)
              (let ((pages (remove-duplicates
                            (mapcar #'glyph-page
                                    (remove-if-not (lambda (o) (and (<= (abs (- (glyph-x0 o) (glyph-x0 g))) 3)
                                                                    (<= (abs (- (glyph-y0 o) (glyph-y0 g))) 3)))
                                                   group)))))
                (and (>= (length pages) 2) (>= (* 2 (length pages)) (length pictures)))))
            group)))

(defun type-heights (glyphs)
  "A table of the taller type of each picture of GLYPHS (UPPER-HEIGHT), by
\(PICTURE . PAGE)."
  (let ((by (make-hash-table :test 'equal)) (heights (make-hash-table :test 'equal)))
    (dolist (g glyphs) (push g (gethash (picture-key g) by)))
    (loop for key being the hash-keys of by using (hash-value gs) do (setf (gethash key heights) (upper-height gs)))
    heights))

(defun copy-groups (joins strength faint middle pictures)
  "The groups of copies of STRENGTH gathered in JOINS, each ((GLYPH...)
DIFFERENCE BLOCK ALIKE STRENGTH WHY LAID) as COPIED-GLYPHS gives them; FAINT
and PICTURES as COPIED-GLYPHS reads them, MIDDLE the type's height on each
picture (TYPE-HEIGHTS). For STRENGTH :backed, the pairs told copies only by
a sign of another kind at one of them: worth a look, their WHY :REWRITTEN,
groups of their own whatever other groups their characters stand in."
  (let* ((glyphs (copy-joins-glyphs joins))
         (parent (copy-family joins strength))
         (closest (copy-joins-closest joins)) (blocks (copy-joins-blocks joins))
         (members (make-hash-table)))
    (loop for g in glyphs for k from 0
          do (let ((root (set-root parent k)))
               (when (or (/= root k) (gethash (cons strength k) closest))
                 (push g (gethash root members)))))
    (loop for r being the hash-keys of members using (hash-value group)
          when (cdr group)
            collect (let ((d (gethash (cons strength r) closest)) (group (nreverse group)))
                      (list group d
                            (and (zerop d)
                                 (reduce (lambda (a b) (if (or (null a) (and b (> (third b) (third a)))) b a))
                                         group :key (lambda (g) (gethash (cons strength g) blocks)) :initial-value nil))
                            (reduce #'min group :key (lambda (g) (or (glyph-alike g) (gethash (picture-key g) faint))))
                            (if (eq strength :strong) :strong :look)
                            (case strength
                              (:backed :rewritten)
                              (:look (let ((why (mapcar (lambda (g) (gethash g (copy-joins-why joins))) group)))
                                       ;; an honest cause of likeness named in the group stands before a save
                                       (or (find-if (lambda (w) (and w (not (eq w :resaved)))) why)
                                           (find :resaved why)))))
                            (laid-group-p group middle pictures))))))

(defun read-pictures (glyphs drawn ruled)
  "How alike the characters of GLYPHS are on each picture (PICTURE-LIKENESS),
their grain measured first (GRAIN-LEVELS) and those of the pictures DRAWN by
a program marked as without grain of their own. The pictures RULED, drawn
on a grid by a program (RULED-GRID-P), are not judged: their likeness is
NIL, and so is each of their characters' GLYPH-ALIKE. The grid crossing each
print where it falls makes prints differ that are drawn alike, and two the
same pixel for pixel where they fall alike on it."
  (grain-levels glyphs)
  (dolist (g glyphs)
    (when (and (member (glyph-picture g) drawn) (<= (glyph-typical g) 1))
      (setf (glyph-bare g) t)))
  (let ((pictures (picture-likeness glyphs (glyph-peers glyphs))))
    (dolist (g glyphs)
      (when (member (glyph-picture g) ruled) (setf (glyph-alike g) nil)))
    (dolist (p pictures pictures)
      (when (member (car (likeness-key p)) ruled) (setf (likeness-alike p) nil (likeness-uneven p) nil)))))

(defstruct (scan-reading (:copier nil) (:predicate nil))
  "What reading the scanned pictures of a revision found (SCANS-READ). SCANS
is the SCAN-PICTUREs, COPIES the groups of characters copied among them
\(COPIED-GLYPHS), ALIKE how alike characters typically are, PIECES the
BLOCK-PIECEs (JPEG-PIECES). MARKS is the groups of marks without grain the
same pixel for pixel, BARE the words and lines without grain, NOT-JUDGED the
characters not judged, PICTURES how alike characters are on each picture,
LEFT how many strips were left out (COPIED-GLYPHS), and NOT-READ the scanned
pictures that could not be read, each (PAGE MARK WHY) as SCAN-PICTURES gives
them. RUNS is the runs of characters copied within black and white pages
\(BLACK-AND-WHITE-RUNS)."
  scans copies alike pieces marks bare not-judged pictures (left 0) not-read (runs '()))

(defun copied-glyphs (glyphs &key dct drawn ruled once-jpeg doubled backed)
  "The characters of GLYPHS, those of all the scanned pictures of a file, that
are copies of one another, as a SCAN-READING whose SCANS, PIECES and NOT-READ
are left for SCANS-READ to fill. Its COPIES are the groups of copies, each
\((GLYPH...) DIFFERENCE BLOCK ALIKE STRENGTH WHY LAID). ALIKE is how alike
characters of the same shape typically are, the least of it over the pictures
judged (or over all of them, none judged). MARKS is the groups of marks the same
pixel for pixel without grain of their own (GRAIN-LEVELS), each (GLYPH...),
which are no copies, those of the words and lines of BARE left out. BARE is the
words and lines without grain of their own on pages with it (BARE-WORDS).
NOT-JUDGED is the characters too few of whose pixels are left beside any other
once the ink the scanner clipped is set aside. PICTURES is the pictures
\(PICTURE-LIKENESS), each a LIKENESS-ENTRY, and LEFT how many strips EXACT-COPIES left out. DCT lists the pictures
kept as JPEGs, ONCE-JPEG those kept without loss but once saved as JPEGs
\(JPEG-HISTORY), each (PICTURE COLUMN ROW), the corner of its grid, DRAWN those
whose blank paper strays by less than half a grey level, RULED those drawn on a
grid by a program (READ-PICTURES). DOUBLED lists those kept without loss whose
columns or rows repeat, as a picture made larger by the nearest pixel has them.
BACKED, a function of a character or NIL, is true for one a sign of another kind
stands at (NEAREST-COPY-P). A group the same pixel for pixel on a picture whose
making lays prints alike is worth a look at most (PICTURES-MADE-ALIKE), whatever
told it a copy. STRENGTH is :STRONG or :LOOK; DIFFERENCE the root of the mean
squared difference of the closest pair, 0 for an exact copy; BLOCK the widest
block found the same, (WIDTH HEIGHT INK), else NIL; WHY the reason a group is
worth a look at most (:GRID :STAMP :JPEG :SMOOTH :FAINT :STEPPED :FLAT :UNEVEN
:REGREYED :REWRITTEN, :DOUBLED :NEAR :MANY, or :LIGHT, LIGHT-COPIES); LAID true
when the group was laid on the pages by software."
  (let* ((type-height (upper-height glyphs))
         (type-width (typical-width glyphs))
         (tall (* 2 (or type-height 0)))
         ;; a piece of a table's border, too short to be taken out as a rule, is no character
         (glyphs (remove-if (lambda (g) (> (glyph-box-height g) tall)) glyphs))
         (pictures (read-pictures glyphs drawn ruled))
         (judged-alike (remove nil (mapcar (lambda (p) (and (judged-alike-p (second p)) (second p))) pictures)))
         (alike (if judged-alike
                    (reduce #'min judged-alike)
                    (let ((all (remove nil (mapcar #'second pictures)))) (and all (reduce #'min all)))))
         (faint (faint-pictures pictures))
         (grids (append (mapcar (lambda (object) (list object 0 0)) dct) once-jpeg))
         (stepped (stepped-pictures glyphs dct))
         (uneven (uneven-pictures pictures))
         (judged (remove-if-not #'glyph-alike glyphs))
         (even (remove-if (lambda (g) (gethash (picture-key g) uneven)) judged))
         (glyphs (append judged (remove-if-not (lambda (g) (gethash (picture-key g) faint)) glyphs))))
    (if (null glyphs)
        (make-scan-reading :alike alike :pictures pictures)
        (let ((peers (apart-peers judged uneven)) (joins (make-copy-joins glyphs)))
          (multiple-value-bind (left settled) (join-exact-copies joins grids stepped uneven)
            (multiple-value-bind (nearest not-judged) (nearest-copies judged peers settled)
              (join-nearest-copies joins judged nearest type-height type-width dct grids stepped uneven peers
                                   backed)
              (join-regreyed-copies joins even type-height type-width)
              (let* ((bare (bare-words even))
                     (marks (bare-marks even bare))
                     (told (make-hash-table :test 'eq))
                     (middle (type-heights glyphs)))
                (dolist (group marks) (dolist (g group) (setf (gethash g told) t)))
                (make-scan-reading :copies (let ((copies (append (copy-groups joins :strong faint middle pictures)
                                                                 (copy-groups joins :look faint middle pictures)
                                                                 (copy-groups joins :backed faint middle pictures))))
                                             (copies-made-alike
                                              copies (pictures-made-alike judged nearest copies grids doubled)))
                                   :alike alike :marks marks :bare bare
                                   :not-judged (remove-if (lambda (g) (gethash g told)) not-judged)
                                   :pictures pictures :left left))))))))

(defparameter *regreyed-copy-near* 1/3
  "How near, at most, a character must lie to another of its page with
their greys changed by one rule (REGREYED-DISTANCE), as a share of how near
the page's characters typically lie to the nearest so, for the two to be
named one copied and recoloured (JOIN-REGREYED-COPIES). See
doc/measures.org.")

(defparameter *regreyed-copy-slope* 3/2
  "How many times darker or lighter, at least, one of two characters must
be than the other (the slope REGREYED-DISTANCE gives, or its inverse) for
them to be named one copied and recoloured (JOIN-REGREYED-COPIES): two
prints of one ink lie about 1 apart, and copies with their ink unchanged
are sought by their likeness.")

(defparameter *regreyed-copy-sample* 20
  "The fewest characters of a page that must be set beside their nearest
with their greys changed (REGREYED-DISTANCE) for its characters to be
sought for copies recoloured (JOIN-REGREYED-COPIES).")

(defparameter *regreyed-copy-trials* 2
  "How many of the characters of its size whose greys follow a character's
most closely, laid middle to middle (GLYPH-CORRELATION), are measured in
full for the nearest with its greys changed (REGREYED-NEAREST).")

(defun glyph-correlation (a b)
  "How closely the greys of the characters A and B follow each other, laid
middle to middle over the rows and columns both boxes hold: their
correlation, from -1 to 1, which no change of greys by one rule alters; 0
when either is of one grey there. One placement and every pixel, so cheap
enough to set a character beside every other of its size, where the nine
placements of COARSE-REGREYED-DISTANCE are not."
  (let* ((pa (glyph-pixels a)) (pb (glyph-pixels b)) (wa (glyph-width a)) (wb (glyph-width b))
         (aw (glyph-box-width a)) (ah (glyph-box-height a))
         (bw (glyph-box-width b)) (bh (glyph-box-height b))
         (w (min aw bw)) (h (min ah bh))
         (ax (+ 2 (floor (- aw w) 2))) (ay (+ 2 (floor (- ah h) 2)))
         (bx (+ 2 (floor (- bw w) 2))) (by (+ 2 (floor (- bh h) 2)))
         (n (* w h)) (sx 0) (sy 0) (sxx 0) (syy 0) (sxy 0))
    (declare (type grey-pixels pa pb) (type fixnum wa wb w h ax ay bx by n sx sy sxx syy sxy) (optimize speed))
    (dotimes (j h)
      (let ((ra (+ (* (+ j ay) wa) ax)) (rb (+ (* (+ j by) wb) bx)))
        (declare (type fixnum ra rb))
        (dotimes (i w)
          (let ((x (aref pa (+ ra i))) (y (aref pb (+ rb i))))
            (incf sx x) (incf sy y) (incf sxx (* x x)) (incf syy (* y y)) (incf sxy (* x y))))))
    (let ((vx (- (* n sxx) (* sx sx))) (vy (- (* n syy) (* sy sy))))
      (if (or (<= vx 0) (<= vy 0))
          0d0
          (/ (float (- (* n sxy) (* sx sy)) 1d0) (sqrt (* (float vx 1d0) (float vy 1d0))))))))

(defun regreyed-nearest (glyph others)
  "The character of OTHERS (of GLYPH's page, of a box within two pixels of
GLYPH's either way) whose greys changed by one rule come nearest GLYPH's, as
\(DISTANCE SLOPE OTHER), DISTANCE in OTHER's grey levels
\(REGREYED-DISTANCE), or NIL when none fits. The line runs through OTHER's
grey alone, never through one of its colours: in a colour where an ink is
faint the slope is steep and the distance, taken in that colour's levels,
small, and two honest prints in red came as near as a copy. Of OTHERS, the
*REGREYED-COPY-TRIALS* whose greys follow GLYPH's most closely
\(GLYPH-CORRELATION) are measured. A copy made lighter loses its faintest
edge to the page's level, and its box shrinks by a pixel each side."
  (let ((best nil) (ink (and (glyph-pixels glyph) (copy-ink glyph)))
        (likest (sort (loop for o in others
                            unless (eq o glyph) collect (cons (glyph-correlation glyph o) o))
                      #'> :key #'car)))
    (loop for (nil . o) in likest repeat *regreyed-copy-trials*
          unless (same-pixels-p glyph o)
            do (multiple-value-bind (d slope) (regreyed-distance glyph o :slack 2 :colours nil :ink ink)
                 (when (and d (plusp slope) (or (null best) (< (/ d slope) (first best))))
                   (setf best (list (/ d slope) slope o)))))
    best))

(defun regreyed-candidates (placed k)
  "The characters of PLACED, those of one page in the order read, that the
Kth is set beside for a copy recoloured (REGREYED-NEAREST): those of a box
within two pixels of its own either way, at most *GLYPH-PEERS-MOST* of them,
the nearest to it in that order first. A character is copied from near at
hand, and so a page of many characters of one size takes time as its
characters do, not as their pairs."
  (let* ((g (svref placed k)) (w (glyph-box-width g)) (h (glyph-box-height g))
         (n (length placed)) (out '()) (count 0))
    (flet ((take (o)
             (when (and (<= (abs (- (glyph-box-width o) w)) 2)
                        (<= (abs (- (glyph-box-height o) h)) 2))
               (push o out)
               (incf count))))
      (loop for d from 1
            while (and (< count *glyph-peers-most*) (or (>= (- k d) 0) (< (+ k d) n)))
            do (when (>= (- k d) 0) (take (svref placed (- k d))))
               (when (and (< (+ k d) n) (< count *glyph-peers-most*)) (take (svref placed (+ k d))))))
    out))

(defun join-regreyed-copies (joins judged type-height type-width)
  "Join in JOINS, worth a look, the characters of JUDGED (on pictures judged
and even, COPIED-GLYPHS) that are another character of their page with
their greys changed by one rule, as a character copied and given another
ink is: the nearest so (REGREYED-NEAREST) lies *REGREYED-COPY-NEAR* of how
near the page's characters typically lie to theirs or less, and within half
of how alike the page's prints of one shape are (GLYPH-ALIKE), as copies by
likeness must; and the one is *REGREYED-COPY-SLOPE* times darker or lighter
than the other. Strokes alone (SHAPELESS-GLYPH-P), pieces of rules and marks
wider than a letter, cut at a neck or not (GLYPH-SPLIT), are left out: two
prints of one word joined by the blur, one in bold, come as near. A mark
without grain of its own is set beside the others but not measured: a copy
filled with a flat ink is one, its source keeping the grain. A page of fewer
than *REGREYED-COPY-SAMPLE* characters so measured is not searched."
  (let ((pages (make-hash-table :test 'equal)))
    (dolist (g judged)
      (unless (or (null (glyph-pixels g)) (glyph-split g) (shapeless-glyph-p g)
                  (rule-piece-p g type-height type-width))
        (push g (gethash (picture-key g) pages))))
    (loop for members being the hash-values of pages
          do (job-check-stop)
             (let* ((placed (sort (coerce members 'simple-vector)
                                  (lambda (a b)
                                    (or (< (glyph-y0 a) (glyph-y0 b))
                                        (and (= (glyph-y0 a) (glyph-y0 b)) (< (glyph-x0 a) (glyph-x0 b)))))))
                    (found (loop for k from 0 below (length placed)
                                 for g = (svref placed k)
                                 for best = (progn
                                              (when (zerop (mod k 256)) (job-check-stop))
                                              (and (not (glyph-bare g))
                                                   (regreyed-nearest g (regreyed-candidates placed k))))
                                 when best collect (cons g best)))
                    (typical (and (>= (length found) *regreyed-copy-sample*) (median-of (mapcar #'second found)))))
               (when (and typical (plusp typical))
                 (loop for (g d slope o) in found
                       when (and (<= d (* *regreyed-copy-near* typical))
                                 (<= d (* 1/2 (min (glyph-alike g) (glyph-alike o))))
                                 (or (>= slope *regreyed-copy-slope*) (<= (* slope *regreyed-copy-slope*) 1)))
                         do (join-copies joins g o d :strength :look :reason :regreyed)))))))

(defun bare-words (glyphs)
  "The words and lines of GLYPHS' scanned pages without grain of their own
\(BARE-GLYPHS): each (KIND WORDS CHARACTERS), KIND :WORD for a word of 3
characters or more, 2 of them measured and every one measured without
grain; :LINE for a line of 2 words or more, every character of it measured
without grain, 3 of them at least. Marks standing alone (WORD-BOX-LONE) are
no words, and are not counted here, nor are the characters of marks too
faint to be letters (WORD-BOX-FAINT)."
  (let ((pages (make-hash-table :test 'equal)) (out '()))
    (dolist (g glyphs)
      (unless (or (word-box-lone (glyph-word g)) (word-box-faint (glyph-word g)))
        (push g (gethash (list (glyph-picture g) (glyph-page g)) pages))))
    (loop for on-page being the hash-values of pages
          do (let ((bare (bare-glyphs on-page)))
               (when (and bare (plusp (hash-table-count bare)))
                 (let ((words (make-hash-table :test 'eq)) (lines (make-hash-table)))
                   (dolist (g on-page) (push g (gethash (glyph-word g) words)))
                   (flet ((without (members)
                            ;; every character measured is without grain; how many are
                            (let ((measured (remove-if-not #'glyph-spread members)))
                              (and (every (lambda (g) (gethash g bare)) measured) (length measured)))))
                     (loop for word being the hash-keys of words using (hash-value members)
                           do (push (list word (without members) (length members)) (gethash (word-box-y0 word) lines)))
                     (loop for line being the hash-values of lines
                           do (let* ((all (loop for (nil n) in line always n))
                                     (measured (loop for (nil n) in line sum (or n 0)))
                                     (taken (if (and all (>= (length line) 2) (>= measured 3))
                                                (list (list :line (sort (mapcar #'first line) #'< :key #'word-box-x0)))
                                                (loop for (word n count) in line
                                                      when (and n (>= n 2) (>= count 3))
                                                      collect (list :word (list word))))))
                                (loop for (kind ws) in taken
                                      do (push (list kind ws (loop for w in ws append (gethash w words))) out)))))))))
    out))

(defun scan-of-glyph (scans glyph)
  "The SCAN-PICTURE of SCANS GLYPH is in."
  (find-if (lambda (scan) (and (eql (mark-object (scan-picture-mark scan)) (glyph-picture glyph))
                               (eql (page-index (scan-picture-page scan)) (glyph-page glyph))))
           scans))

(defun glyphs-objects (scans glyphs)
  "The object numbers of the pictures among SCANS that hold GLYPHS, each once:
for a picture joined from strips, the strips holding them (OBJECTS-AT)."
  (remove-duplicates (loop for g in glyphs
                           for scan = (scan-of-glyph scans g)
                           append (if scan
                                      (objects-at (scan-picture-mark scan) (list (cons (glyph-y0 g) (glyph-y1 g))))
                                      (list (glyph-picture g))))))

(defun odd-objects (scan odd)
  "The object numbers of the pictures that hold the words ODD, (WORD WAY...),
of SCAN unlike the rest of it (OBJECTS-AT)."
  (objects-at (scan-picture-mark scan)
              (loop for (word) in odd
                    collect (cons (scan-row scan (word-box-x0 word) (word-box-y0 word))
                                  (scan-row scan (word-box-x0 word) (word-box-y1 word))))))

(defun glyph-words (scans glyph)
  "Where GLYPH is, in words: on the page and in its picture, and whether it
is a piece cut from a wider mark (SPLIT-JOINED)."
  (let* ((scan (scan-of-glyph scans glyph)))
    (destructuring-bind (x0 y0 x1 y1)
        (picture-page-box (scan-picture-mark scan) glyph (scan-picture-width scan) (scan-picture-height scan))
      (declare (ignore x1 y1))
      (format nil "page ~d at x ~d, y ~d (~a~@[, ~a~])"
              (1+ (glyph-page glyph)) (round x0) (round y0)
              (pixels-words (scan-picture-mark scan) (glyph-x0 glyph) (glyph-y0 glyph)
                            (glyph-x1 glyph) (glyph-y1 glyph))
              (case (glyph-split glyph)
                (:sure "cut at a neck from a mark wider than a letter")
                (:unsure "a mark wider than a letter, no neck found to cut it at"))))))

(defun not-judged-words (not-judged)
  "How many characters of NOT-JUDGED were not set beside others, and why, in words."
  (format nil
          "~:d character~:p not judged: too few pixels left once the ink the scanner clipped is set aside"
          (length not-judged)))

(defparameter *ruled-grain-most* 1/2
  "How far, at most, in grey levels, the blank paper of a page drawn on a
grid (RULED-GRID-P) strays pixel by pixel (BLANK-PAPER-NOISE) for the page
to be drawn by a program and its characters not judged (READ-PICTURES).
Pages drawn on grids of 8 and 16 pixels gave 0 to 0.38, with grain of 0.5
added 0.15 to 0.85, and saved as JPEGs up to 3.6, whose copies on the grid
are told by it (ON-ONE-GRID-P). Of the real scanned pictures (264) none holds
such a grid; many whose paper was whitened stray by 0.")

(defun drawn-ruled-p (scan)
  "True when the scanned picture SCAN was drawn on a grid by a program: a
grid in its blank paper (RULED-GRID-P), which strays pixel by pixel by less
than *RULED-GRAIN-MOST*."
  (and (scan-picture-ruled scan) (scan-picture-paper-grain scan)
       (< (scan-picture-paper-grain scan) *ruled-grain-most*)))

(defun drawn-flat-p (scan)
  "True when the scanned picture SCAN was drawn flat by a program, or kept so
by an app's clipping: its blank paper strays by less than half a grey level
and its characters' cores (GLYPH-TYPICAL) by a grey level or less."
  (let ((glyphs (scan-picture-glyphs scan)))
    (and (scan-picture-paper scan) (< (scan-picture-paper scan) 0.5) glyphs
         (<= (reduce #'max glyphs :key #'glyph-typical) 1))))

(defun scans-read (pdf revision)
  "The scanned pictures of REVISION's pages read (SCAN-PICTURES), the characters
copied among them (COPIED-GLYPHS) and the regions of each whose JPEG traces are
unlike the rest of it (JPEG-PIECES, of the words' characters, not the marks
standing alone), as a SCAN-READING. Each SCAN-PICTURE is told whether it was
JUDGED. That means the likeness of its characters is *JUDGED-ALIKE-LEAST* or more, and
it was not drawn by a program (its blank paper straying by less than half a grey
level and its characters' cores by a grey level or less, DRAWN). The words of
one not judged are worth a look at most, as its copies are not told. Its JPEG
pieces are worth a look at most only when it was drawn by a program, as a
screenshot or a chart is. A scan whose grain is too faint to tell prints apart
still keeps a JPEG's blocks where a piece was saved apart, which no grain of the
prints is needed to tell. A piece of blocks of its own stays strong only when
another sign agrees on it (BACKED-PIECES). Read once and kept with PDF, its
characters' pixels let go but for those named, for the drawing
\(OVERLAY-OPERATORS) to find them again."
  (kept-for-pdf (pdf :scans revision)
    (multiple-value-bind (scans not-read) (scan-pictures pdf revision)
      (let* ((reading (copied-glyphs (loop for scan in scans
                                           ;; prints of a black and white page come out alike honestly
                                           unless (black-and-white-p scan) append (scan-picture-glyphs scan))
                                     :drawn (loop for scan in scans
                                                  when (and (scan-picture-paper scan) (< (scan-picture-paper scan) 0.5))
                                                    collect (mark-object (scan-picture-mark scan)))
                                     :ruled (loop for scan in scans
                                                  when (drawn-ruled-p scan)
                                                    collect (mark-object (scan-picture-mark scan)))
                                     :dct (loop for scan in scans
                                                for object = (mark-object (scan-picture-mark scan))
                                                when (picture-jpeg-p pdf revision object) collect object)
                                     :once-jpeg (loop for scan in scans
                                                      when (scan-picture-once-jpeg scan)
                                                        collect (cons (mark-object (scan-picture-mark scan))
                                                                      (scan-picture-once-jpeg scan)))
                                     ;; a picture kept as a JPEG is judged on its grid of blocks
                                     :doubled (loop for scan in scans
                                                    for detail = (scan-picture-detail scan)
                                                    for object = (mark-object (scan-picture-mark scan))
                                                    when (and detail
                                                              (>= (scan-detail-doubled detail) *doubled-share-least*)
                                                              (not (picture-jpeg-p pdf revision object)))
                                                      collect object)
                                     ;; a stroke laid where a later save changed its page
                                     :backed (let ((changed (remove-if-not
                                                             (lambda (scan)
                                                               (consp (cdr (assoc :rewritten
                                                                                  (scan-picture-traces scan)))))
                                                             scans)))
                                               (and changed (lambda (g) (rewritten-at-p changed g))))))
             (copies (scan-reading-copies reading)))
        ;; judged: its characters differ as prints do (the gate of PICTURE-LIKENESS), and not drawn
        (dolist (scan scans)
          (let* ((entry (assoc (scan-picture-key scan) (scan-reading-pictures reading) :test #'equal))
                 ;; a page in black and white holds no grain to tell a scan from a drawing by
                 (drawn (and (not (black-and-white-p scan))
                             (cond ((drawn-flat-p scan) :flat) ((drawn-ruled-p scan) :ruled)))))
            (setf (scan-picture-drawn scan) drawn
                  (scan-picture-judged scan) (and entry (judged-alike-p (second entry)) (not drawn))
                  (scan-picture-rendered scan) (rendered-page-p scan))))
        (dolist (scan scans)
          (let ((twin (scan-picture-twin scan)))
            (when twin (setf (scan-picture-judged scan) (scan-picture-judged twin)
                             (scan-picture-drawn scan) (scan-picture-drawn twin)
                             (scan-picture-rendered scan) (scan-picture-rendered twin)))))
        (let ((pieces (loop for scan in scans
                            for words = (and (not (black-and-white-p scan))
                                             (remove-if (lambda (g) (or (word-box-lone (glyph-word g))
                                                                        (word-box-faint (glyph-word g))))
                                                        (scan-picture-glyphs scan)))
                            for jpeg = (picture-jpeg-p pdf revision (mark-object (scan-picture-mark scan)))
                            append (let ((pieces (jpeg-pieces words :jpeg jpeg)))
                                     ;; a picture drawn by a program gives pieces worth a look at most
                                     (when (scan-picture-drawn scan)
                                       (dolist (p pieces) (setf (block-piece-strength p) :look)))
                                     pieces)))
              (heights (make-hash-table :test 'equal)))
          (dolist (scan scans)
            (let ((upper (upper-height (scan-picture-glyphs scan))))
              (when upper
                (setf (gethash (scan-picture-key scan) heights) upper))))
          (laid-pieces pieces heights)
          (copies-on-piece-grid copies pieces)
          (flat-copies copies (scan-reading-pictures reading) (nth-value 1 (stamp-copies copies scans)))
          (backed-pieces pieces copies)
          (setf (scan-reading-runs reading) (black-and-white-runs pdf revision scans))
          (dolist (scan scans) (setf (scan-picture-glyphs scan) nil))
          (setf (scan-reading-scans reading) scans
                (scan-reading-pieces reading) pieces
                (scan-reading-not-read reading) not-read)
          reading)))))

(defparameter *black-and-white-run-least* 3
  "The fewest characters of a black and white page that must each be the
same pixel for pixel as another of the page, all moved by one offset, for
them to be named a run copied within it (BLACK-AND-WHITE-RUNS). On the
honest pages kept as fax (CCITT), up to two characters lay so, apart from
characters beside each other.")

(defparameter *black-and-white-group-most* 8
  "The most characters of a black and white page the same pixel for pixel for
them to be set beside each other for runs copied (BLACK-AND-WHITE-RUNS): a
shape printed alike so often, as a dot or a bar is, tells nothing.")

(defun picture-jbig2-p (pdf revision number)
  "True when the picture object NUMBER of REVISION is kept as JBIG2, whose
coder may print every character of one shape from one print."
  (let ((object (and (not *picture-file*) (revision-object pdf revision number))))
    (and object
         (assoc "/JBIG2Decode" (pdf-stream-filters (pdf-indirect-get object :value)) :test #'equal)
         t)))

(defun run-parts (pairs reach)
  "The runs among PAIRS, characters and their copies at one offset, each (SOURCE
COPY), as lists of them from the top, each from the left: those whose sources
stand in one line, within the height of its tallest, with no gap wider than REACH
between them, and which hold *BLACK-AND-WHITE-RUN-LEAST* sources or more over
REACH at most. Pairs elsewhere on the page do not hide a run."
  (let ((lines '()) (runs '()))
    (flet ((x0 (pair) (glyph-x0 (first pair)))
           (end (part)
             (when (and (>= (length (remove-duplicates (mapcar #'first part))) *black-and-white-run-least*)
                        (<= (- (glyph-x0 (first (first part))) (glyph-x0 (first (car (last part))))) reach))
               (push (reverse part) runs))))
      (dolist (pair (sort (copy-list pairs) #'< :key (lambda (pair) (glyph-y0 (first pair)))))
        (destructuring-bind (&optional top tall . members) (first lines)
          (if (and top (<= (- (glyph-y0 (first pair)) top) (max tall (glyph-box-height (first pair)))))
              (setf (first lines) (list* top (max tall (glyph-box-height (first pair))) pair members))
              (push (list (glyph-y0 (first pair)) (glyph-box-height (first pair)) pair) lines))))
      (loop for (nil nil . members) in (reverse lines)
            do (let ((part '()))
                 (dolist (pair (sort members #'< :key #'x0))
                   (when (and part (> (- (x0 pair) (x0 (first part))) reach)) (end part) (setf part '()))
                   (push pair part))
                 (end part))))
    (nreverse runs)))

(defun black-and-white-runs (pdf revision scans)
  "The runs of characters copied within the black and white pages of SCANS
\(BLACK-AND-WHITE-P), each (SCAN OFFSET PAIRS): PAIRS, as many as
*BLACK-AND-WHITE-RUN-LEAST* or more, each (SOURCE COPY) of characters the same
pixel for pixel, all the copies lying OFFSET, (ACROSS DOWN) pixels, from their
sources, the sources in one line (RUN-PARTS), or in several copied together. On such a page honest prints of a character
come out the same pixel for pixel, so a pair alone tells nothing; a run of them
moved alike is a word or a figure copied. Pictures kept as JBIG2 are not
searched, nor characters beside each other in a line."
  (loop for scan in scans
        for glyphs = (scan-picture-glyphs scan)
        when (and glyphs (black-and-white-p scan)
                  (not (picture-jbig2-p pdf revision (mark-object (scan-picture-mark scan)))))
          append (let ((offsets (make-hash-table :test 'equal)) (width (or (typical-width glyphs) 1)) (runs '()))
                   (loop for group in (same-pixel-groups (remove-if (lambda (g) (< (glyph-ink g) 20)) glyphs))
                         when (<= (length group) *black-and-white-group-most*)
                           do (loop for (a . rest) on (sort (copy-list group)
                                                            (lambda (p q) (or (< (glyph-y0 p) (glyph-y0 q))
                                                                              (and (= (glyph-y0 p) (glyph-y0 q))
                                                                                   (< (glyph-x0 p) (glyph-x0 q))))))
                                    do (dolist (b rest)
                                         (let ((across (- (glyph-x0 b) (glyph-x0 a)))
                                               (down (- (glyph-y0 b) (glyph-y0 a))))
                                           (unless (and (< (abs down) (glyph-box-height a))
                                                        (< (abs across) (* 3 width)))
                                             (push (list a b) (gethash (list across down) offsets)))))))
                   (loop for offset being the hash-keys of offsets using (hash-value pairs)
                         for parts = (run-parts pairs (* 20 width))
                         when parts do (push (list scan offset (reduce #'append parts)) runs))
                   runs)))
