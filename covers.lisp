;;;; covers.lisp --- What filled shapes hide: the text drawn before them, character by character.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A filled shape hides what was drawn before it where it lies. Its
;;;; outline, its curves cut into straight pieces, is filled row by row as a
;;;; printer fills it, by its own fill rule and within the outlines it is
;;;; clipped to. Each character of a run of text drawn before it is then
;;;; tested in its own frame, along its baseline and up its height, against
;;;; all the shapes of one colour laid over it together.

(in-package #:palimpsest)

(defparameter *coverage-row* 0.5
  "The height, in points, of the rows the coverage of a filled shape is
worked out in, from the page's foot: each row is covered across where the
shape fills it at the row's middle height.")

(defparameter *run-bucket* 36
  "The size, in points, of the squares runs of text are filed under by where
they lie, so that a shape is set beside only the runs near it.")

(defstruct (coverage (:constructor make-coverage (shape)) (:copier nil) (:predicate nil))
  "What the filled SHAPE (a mark with an OUTLINE) covers: ROWS, a table of a
row's number (*COVERAGE-ROW*) to the spans across it the shape covers, each
worked out when first asked for."
  shape (rows (make-hash-table)))

(defun outline-spans (outline y)
  "The spans across, at height Y, that OUTLINE (OUTLINE-OF) fills by its fill
rule, as a list (X0 X1 X0 X1 ...) from left to right."
  (let ((crossings '()))
    (dolist (sub (rest outline))
      (let ((n (length sub)))
        (declare (type (simple-array single-float (*)) sub) (type fixnum n))
        (loop for k fixnum from 0 below n by 2
              do (let* ((j (if (= (+ k 2) n) 0 (+ k 2)))
                        (y0 (aref sub (1+ k))) (y1 (aref sub (1+ j))))
                   (when (or (and (<= y0 y) (< y y1)) (and (<= y1 y) (< y y0)))
                     (let ((x0 (aref sub k)) (x1 (aref sub j)))
                       (push (cons (+ x0 (* (- y y0) (/ (- x1 x0) (- y1 y0)))) (if (< y0 y1) 1 -1)) crossings)))))))
    (let ((spans '()) (winding 0) (count 0) (from nil) (even-odd (first outline)))
      (dolist (c (sort crossings #'< :key #'car))
        (incf winding (cdr c))
        (incf count)
        (let ((inside (if even-odd (oddp count) (/= winding 0))))
          (cond ((and inside (null from)) (setf from (car c)))
                ((and (not inside) from) (push from spans) (push (car c) spans) (setf from nil)))))
      (nreverse spans))))

(defun spans-intersection (a b)
  "Where the spans A and B, each (X0 X1 X0 X1 ...) from left to right, overlap, as such a list."
  (let ((out '()))
    (loop while (and a b)
          do (let ((low (max (first a) (first b))) (high (min (second a) (second b))))
               (when (< low high) (push low out) (push high out))
               (if (< (second a) (second b)) (setf a (cddr a)) (setf b (cddr b)))))
    (nreverse out)))

(defun coverage-spans (coverage row)
  "The spans across ROW (a row's number) that the shape of COVERAGE covers:
filled by its outline within every outline it is clipped to."
  (multiple-value-bind (kept found) (gethash row (coverage-rows coverage))
    (if found
        kept
        (let* ((shape (coverage-shape coverage))
               (y (* (+ row 0.5d0) *coverage-row*))
               (spans (outline-spans (mark-outline shape) y)))
          (dolist (clip (mark-clips shape))
            (when spans (setf spans (spans-intersection spans (outline-spans clip y)))))
          (setf (gethash row (coverage-rows coverage)) spans)))))

(defun covered-point-p (coverages x y)
  "True when the point X Y lies where one of COVERAGES covers."
  (declare (type double-float x y))
  (some (lambda (c)
          (let ((s (coverage-shape c)))
            (and (<= (mark-x0 s) x (mark-x1 s)) (<= (mark-y0 s) y (mark-y1 s))
                 (loop for (a b) on (coverage-spans c (floor y *coverage-row*)) by #'cddr
                       thereis (<= a x b)))))
        coverages))

(declaim (inline frame-point))
(defun frame-point (frame along up)
  "The point on the page ALONG the baseline of a run of text and UP its
height, each a fraction, from its FRAME (MARK-FRAME), as two values."
  (declare (type (simple-array double-float (6)) frame) (type double-float along up))
  (values (+ (aref frame 0) (* along (aref frame 2)) (* up (aref frame 4)))
          (+ (aref frame 1) (* along (aref frame 3)) (* up (aref frame 5)))))

(defun frame-box (frame from to low high)
  "The box (x0 y0 x1 y1) round the part of a run of text from FROM to TO along
its baseline and from LOW to HIGH up its height, fractions, by its FRAME."
  (let ((xs '()) (ys '()))
    (dolist (along (list from to))
      (dolist (up (list low high))
        (multiple-value-bind (x y) (frame-point frame (float along 1d0) (float up 1d0)) (push x xs) (push y ys))))
    (list (reduce #'min xs) (reduce #'min ys) (reduce #'max xs) (reduce #'max ys))))

(defun run-middle (run)
  "The middle of RUN, a run of text, on the page, as two values: halfway
along its baseline, a third of its height up, where its letters have ink."
  (frame-point (mark-frame run) 0.5d0 0.35d0))

(defparameter *character-most-steps* 100
  "The most steps a character is tested in along its baseline, and up its
height (CHARACTER-HIDDEN-P): a character larger than that many rows
\(*COVERAGE-ROW*) is tested at points further apart.")

(defun character-hidden-p (run k coverages)
  "True when the middle of the Kth character of RUN lies wholly where
COVERAGES cover: from a fifth to four fifths of its width along the
baseline, from a tenth to six tenths of the run's height above it, where
the letters of a line all have ink, in the character's own frame however
the text is turned. Points across it, no further apart than a row
\(*COVERAGE-ROW*), are each tested, *CHARACTER-MOST-STEPS* each way at
most. A character of no width (a combining accent) is tested at its stop,
and one whose stops run backwards from its end to its start."
  (let* ((frame (mark-frame run)) (stops (mark-stops run))
         (s0 (float (aref stops (* 2 k)) 1d0)) (s1 (float (aref stops (1+ (* 2 k))) 1d0))
         (from (+ s0 (* 0.2d0 (- s1 s0)))) (to (+ s0 (* 0.8d0 (- s1 s0))))
         (along (* (abs (- to from)) (sqrt (+ (expt (aref frame 2) 2) (expt (aref frame 3) 2)))))
         (up (* 0.5d0 (sqrt (+ (expt (aref frame 4) 2) (expt (aref frame 5) 2)))))
         (across-steps (max 1 (min *character-most-steps* (ceiling along *coverage-row*))))
         (up-steps (max 1 (min *character-most-steps* (ceiling up *coverage-row*)))))
    (declare (type (simple-array double-float (6)) frame)
             (type double-float s0 s1 from to)
             (type fixnum across-steps up-steps))
    (loop for i fixnum from 0 to across-steps
          always (loop for j fixnum from 0 to up-steps
                       always (multiple-value-bind (x y)
                                  (frame-point frame
                                               (+ from (/ (* (- to from) i) across-steps))
                                               (+ 0.1d0 (/ (* 0.5d0 j) up-steps)))
                                (covered-point-p coverages x y))))))

(defun hidden-characters (run coverages)
  "Which characters of RUN, a run of text, COVERAGES hide together
\(CHARACTER-HIDDEN-P), as a vector of booleans, one for each character of its
text, or NIL when they hide none. Spaces are never hidden."
  (let* ((text (mark-text run)) (n (length text)) (hidden nil)
         (reach (let ((boxes (mapcar (lambda (c) (mark-box (coverage-shape c))) coverages)))
                  (list (reduce #'min boxes :key #'first) (reduce #'min boxes :key #'second)
                        (reduce #'max boxes :key #'third) (reduce #'max boxes :key #'fourth)))))
    (when (and (mark-frame run) (mark-stops run))
      (job-check-stop)
      (dotimes (k n)
        (unless (char= (char text k) #\Space)
          (let ((box (frame-box (mark-frame run)
                                (aref (mark-stops run) (* 2 k))
                                (aref (mark-stops run) (1+ (* 2 k)))
                                0.1
                                0.6)))
            (when (and (<= (first reach) (first box)) (<= (third box) (third reach))
                       (<= (second reach) (second box)) (<= (fourth box) (fourth reach))
                       (character-hidden-p run k coverages))
              (unless hidden (setf hidden (make-array n :initial-element nil)))
              (setf (aref hidden k) t))))))
    hidden))

(defun hidden-part (text hidden)
  "The characters of TEXT that HIDDEN (HIDDEN-CHARACTERS) names, each stretch
of them with the spaces between its characters, stretches apart joined by
three dots: \"Total\" or \"Tot ... 0\"."
  (let ((pieces '()) (from nil))
    (dotimes (k (1+ (length text)))
      (let ((in (and (< k (length text)) (or (aref hidden k) (and from (char= (char text k) #\Space))))))
        (cond ((and in (null from)) (setf from k))
              ((and (not in) from)
               (let ((piece (string-trim " " (subseq text from k))))
                 (when (plusp (length piece)) (push piece pieces)))
               (setf from nil)))))
    (format nil "~{~a~^ ... ~}" (nreverse pieces))))

(defun cover-shape-p (mark)
  "True when MARK is a filled shape that can hide what is beneath it: its
outline kept (at least 0.9 opaque) and its colour known, or what a shading
paints, whose colour may not be known. One in a layer that is off is not
drawn, so it hides nothing."
  (and (eq (mark-kind mark) :fill) (mark-outline mark) (>= (mark-alpha mark) 0.9) (not (mark-hidden mark))
       (or (mark-colour mark) (shading-mark-p mark))))

(defun cover-class (colour)
  "The kind of cover COLOUR makes, shapes of one kind hiding text together:
:white (NEARLY-WHITE-P), :black (NEARLY-BLACK-P), :unknown for a colour not
known, else the colour to a fiftieth."
  (cond ((null colour) :unknown)
        ((nearly-white-p colour) :white)
        ((nearly-black-p colour) :black)
        (t (mapcar (lambda (c) (round c 0.02)) colour))))

(defun run-index (runs)
  "RUNS, runs of text, filed by the squares of *RUN-BUCKET* points their
frames lie over, for RUNS-NEAR: a table from a square to its runs, and a
list of those too large to file, as two values."
  (let ((table (make-hash-table)) (large '()))
    (dolist (run runs)
      (destructuring-bind (x0 y0 x1 y1) (frame-box (mark-frame run) 0 1 0 1)
        (let ((bx0 (floor x0 *run-bucket*)) (by0 (floor y0 *run-bucket*))
              (bx1 (floor x1 *run-bucket*)) (by1 (floor y1 *run-bucket*)))
          (if (or (> (* (1+ (- bx1 bx0)) (1+ (- by1 by0))) 256)
                  (> (max (abs bx0) (abs bx1) (abs by0) (abs by1)) 100000))
              (push run large)
              (loop for bx from bx0 to bx1
                    do (loop for by from by0 to by1
                             do (push run (gethash (+ (* bx 1000000) by) table))))))))
    (values table large)))

(defun runs-near (table large x0 y0 x1 y1)
  "The runs filed in TABLE (RUN-INDEX) under the squares the box X0 Y0 X1 Y1
lies over, and LARGE, those too large to file; a run may come more than once."
  (let ((bx0 (max -100000 (floor x0 *run-bucket*))) (by0 (max -100000 (floor y0 *run-bucket*)))
        (bx1 (min 100000 (floor x1 *run-bucket*))) (by1 (min 100000 (floor y1 *run-bucket*)))
        (out large))
    (if (> (* (1+ (- bx1 bx0)) (1+ (- by1 by0))) (* 4 (hash-table-count table)))
        (maphash (lambda (key runs) (declare (ignore key)) (dolist (run runs) (push run out))) table)
        (loop for bx from bx0 to bx1
              do (loop for by from by0 to by1
                       do (dolist (run (gethash (+ (* bx 1000000) by) table)) (push run out)))))
    out))

(defun page-covers (marks)
  "What the filled shapes among MARKS (a page's, in the order drawn) hide of
the text drawn before them, seen (not in render mode 3 or 7, nor in a layer
that is off). A list of
entries, each a list (KIND SHAPES RUNS PART HIDDEN). KIND is :covered when
the shapes of one kind (COVER-CLASS) laid over RUNS hide every character of
them but spaces. KIND is :partly when they hide some of the one run in
RUNS, a letter or figure among them, with PART those characters
\(HIDDEN-PART), HIDDEN which (HIDDEN-CHARACTERS). SHAPES are those of that
kind over the hidden characters. Runs covered by the same shapes come in
one entry. A second value is a function giving, for a shape, the runs whose
middle (RUN-MIDDLE) it covers, drawn before or after it."
  (let* ((runs (remove-if-not (lambda (m)
                                (and (eq (mark-kind m) :text)
                                     (mark-frame m)
                                     (mark-stops m)
                                     (not (mark-hidden m))
                                     (not (invisible-text-p m))))
                              (coerce marks 'list)))
         (shapes (remove-if-not #'cover-shape-p (coerce marks 'list)))
         (coverages (make-hash-table :test 'eq))
         (under (make-hash-table :test 'eq))
         (entries '()))
    (flet ((coverage (shape) (or (gethash shape coverages) (setf (gethash shape coverages) (make-coverage shape)))))
      (multiple-value-bind (table large) (run-index runs)
        (when shapes
          (dolist (shape shapes)
            (dolist (run (runs-near table large (mark-x0 shape) (mark-y0 shape) (mark-x1 shape) (mark-y1 shape)))
              ;; a run met twice for one shape (in two squares of the index) has it first already
              (when (and (< (mark-order run) (mark-order shape)) (not (eq (first (gethash run under)) shape)))
                (push shape (gethash run under)))))
          (dolist (run runs)
            (let ((over (reverse (gethash run under))) (classes '()))
              (dolist (shape over)
                (let ((entry (assoc (cover-class (mark-colour shape)) classes :test #'equal)))
                  (if entry (push shape (cdr entry)) (push (list (cover-class (mark-colour shape)) shape) classes))))
              (dolist (class (reverse classes))
                (let* ((group (reverse (rest class)))
                       (hidden (hidden-characters run (mapcar #'coverage group))))
                  (when hidden
                    (let* ((text (mark-text run))
                           (first (position t hidden)) (last (position t hidden :from-end t))
                           (reach (frame-box (mark-frame run)
                                             (aref (mark-stops run) (* 2 first))
                                             (aref (mark-stops run) (1+ (* 2 last)))
                                             0.1
                                             0.6))
                           (involved (remove-if-not (lambda (s)
                                                      (and (< (mark-x0 s) (third reach)) (< (first reach) (mark-x1 s))
                                                          (< (mark-y0 s) (fourth reach))
                                                          (< (second reach) (mark-y1 s))))
                                                    group)))
                      (cond ((every (lambda (h c) (or h (char= c #\Space))) hidden text)
                             (let ((same (find-if
                                           (lambda (e) (and (eq (first e) :covered) (equal (second e) involved)))
                                           entries)))
                               (if same
                                   (push run (third same))
                                   (push (list :covered involved (list run) nil hidden) entries))))
                            ((loop for k from first to last thereis (and (aref hidden k) (alphanumericp (char text k))))
                             (push (list :partly involved (list run) (hidden-part text hidden) hidden) entries))))))))))
        (values (mapcar (lambda (e)
                          (list* (first e) (second e) (sort (copy-list (third e)) #'< :key #'mark-order) (cdddr e)))
                        (nreverse entries))
                (lambda (shape)
                  (let ((c (list (coverage shape))))
                    (remove-duplicates
                     (remove-if-not (lambda (run) (multiple-value-bind (x y) (run-middle run) (covered-point-p c x y)))
                                    (runs-near table large (mark-x0 shape) (mark-y0 shape)
                                               (mark-x1 shape) (mark-y1 shape)))))))))))

;;; Honest causes of text under a shape

(defun lightness (colour)
  "The CIE lightness L* of COLOUR, (red green blue) each 0 to 1 in sRGB: 0 for
black, 100 for white, as the eye ranks them."
  (flet ((linear (c) (if (<= c 0.04045) (/ c 12.92) (expt (/ (+ c 0.055) 1.055) 2.4))))
    (let ((y (+ (* 0.2126 (linear (first colour)))
                (* 0.7152 (linear (second colour)))
                (* 0.0722 (linear (third colour))))))
      (if (> y 216/24389) (- (* 116 (expt y 1/3)) 16) (* 24389/27 y)))))

(defparameter *light-least* 55
  "The least lightness (LIGHTNESS) of text taken as light, set as watermarks
and background words are. See doc/measures.org.")

(defun light-p (colour)
  "True when COLOUR is light: its lightness *LIGHT-LEAST* or more, a pale grey
or tint as watermarks and background words are set in."
  (and colour (>= (lightness colour) *light-least*)))

(defun run-angle (run)
  "The angle, in degrees, the baseline of RUN, a run of text, is turned by from across the page."
  (let ((frame (mark-frame run))) (* (/ 180 pi) (atan (aref frame 3) (aref frame 2)))))

(defun turn-between (a b)
  "How far apart, in degrees, the angles A and B are, 0 to 180."
  (abs (- (mod (+ (- a b) 180) 360) 180)))

(defun page-text-usual (runs)
  "The angle (RUN-ANGLE, to a degree) and size most of the characters of RUNS
are set at, as two values."
  (values (line-usual runs (lambda (m) (round (run-angle m))))
          (line-usual runs #'mark-size)))

(defparameter *background-turn* 10
  "The least, in degrees, a background word is turned by from the page's
text to be told by its turn: the watermarks read are turned by 30 to 60
degrees, the lines of a page lie within a degree of one another.")

(defparameter *background-size* 1.25
  "The least a light background word's size is, as a share of the size most
of the page's text is set at, to be told by its size: the watermarks read
are 1.4 to 18.4 times the size of the text. Headings are 1.2 to 1.44 times
it, but dark and drawn among the text, not light under all of it.")

(defun text-counts (runs)
  "How many of RUNS, marks of text, write each text, in a table by text."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (run runs counts) (incf (gethash (mark-text run) counts 0)))))

(defun run-orders (runs counts)
  "Where in the drawing (MARK-ORDER) the first of RUNS, a page's text runs,
is drawn, the first not light (LIGHT-P), and the first written fewer than
three times (COUNTS, as TEXT-COUNTS gives them), as a list of three, each
NIL for none: worked out once for the page, so that each run is set against
them, not against every run."
  (let ((first nil) (dark nil) (unrepeated nil))
    (dolist (m runs (list first dark unrepeated))
      (let ((order (mark-order m)))
        (when (or (null first) (< order first)) (setf first order))
        (when (and (not (light-p (mark-colour m))) (or (null dark) (< order dark))) (setf dark order))
        (when (and (< (gethash (mark-text m) counts 0) 3) (or (null unrepeated) (< order unrepeated)))
          (setf unrepeated order))))))

(defun background-run-p (run angle size counts orders)
  "How RUN, one of a page's runs of text, is a watermark or background
word, or NIL when it is none. It is :LIGHT when it is light (LIGHT-P), drawn
before every text of the page that is not light, so under all of it, and one
of these holds. It is turned from the page's text (ANGLE, PAGE-TEXT-USUAL) by
*BACKGROUND-TURN* degrees or more. It is set at *BACKGROUND-SIZE* times its
usual SIZE or more. It is written on the page three times or more (COUNTS,
the TEXT-COUNTS of the page's runs). It is :TURNED when, of any colour, it is
drawn before every other text of the page and turned by *BACKGROUND-TURN*
degrees or more. ORDERS, the RUN-ORDERS of the page's runs. The second value
is how far it is turned, in degrees."
  (let ((turn (and angle (mark-frame run) (turn-between (run-angle run) angle))))
    (values (and (mark-frame run)
                 (cond ((and (light-p (mark-colour run))
                             (let ((dark (second orders))) (or (null dark) (> dark (mark-order run))))
                             (or (and turn (>= turn *background-turn*))
                                 (and size (plusp size) (>= (mark-size run) (* *background-size* size)))
                                 (>= (gethash (mark-text run) counts 0) 3)))
                        :light)
                       ((and turn (>= turn *background-turn*)
                             (let ((first (first orders))) (or (null first) (>= first (mark-order run)))))
                        :turned)))
            turn)))

(defparameter *outline-least-width* 0.35
  "The least width, in points on the page, of an outline that shows: a
hairline of 0.1 point disappears at a glance; a callout's border is TikZ's
thin line, 0.4 TeX points (0.398 points), or more.")

(defparameter *seen-lightness-most* 80
  "The lightest (LIGHTNESS) a thin line may be and still be seen against
white at a glance, as an outline (OUTLINE-SHOWS-P) or as the ink of a
drawing (SEEN-INK).")

(defun outline-shows-p (shape)
  "True when the filled SHAPE's outline (MARK-STROKE) shows: at least 0.9
opaque, dark enough to see against white (a lightness of 80 or less,
LIGHTNESS), at least *OUTLINE-LEAST-WIDTH* points wide, and with half its
corners or more within what it is clipped to. A blend mode other than
Normal leaves the shape no outline (MARK-OUTLINE) at all. The spans of each
clip are worked out once for each height corners share."
  (let ((stroke (mark-stroke shape)))
    (and stroke (>= (mark-stroke-alpha shape) 0.9) (<= (lightness stroke) *seen-lightness-most*)
         (mark-stroke-width shape) (>= (mark-stroke-width shape) *outline-least-width*)
         (let ((inside 0) (all 0)
               (spans (mapcar (lambda (clip) (cons clip (make-hash-table))) (mark-clips shape))))
           (dolist (sub (rest (mark-outline shape)))
             (loop for k from 0 below (length sub) by 2
                   do (let ((x (aref sub k)) (y (aref sub (1+ k))))
                        (incf all)
                        (when (every (lambda (clip-spans)
                                       (destructuring-bind (clip . kept) clip-spans
                                         (multiple-value-bind (at-y there) (gethash y kept)
                                           (loop for (a b) on (if there
                                                                  at-y
                                                                  (setf (gethash y kept) (outline-spans clip y)))
                                                 by #'cddr
                                                 thereis (<= (- a 0.5) x (+ b 0.5))))))
                                     spans)
                          (incf inside)))))
           (and (plusp all) (>= (* 2 inside) all))))))

(defun own-text-shows-p (text shape run)
  "True when TEXT, the text a filled SHAPE carries, is seen and is words or
figures. It is drawn (not in render mode 3 or 7, nor in a layer that is off), not of the shape's own
kind of colour (COVER-CLASS), at least 0.9 opaque, at least 4 points high
and half the height of RUN, the text the shape lies over (when RUN is
given). It holds two letters or figures or more."
  (and (eq (mark-kind text) :text) (not (invisible-text-p text)) (not (mark-hidden text))
       (mark-colour text) (not (equal (cover-class (mark-colour text)) (cover-class (mark-colour shape))))
       (>= (mark-alpha text) 0.9)
       (>= (mark-size text) (max 4 (if run (* 0.5 (mark-size run)) 0)))
       (>= (count-if #'alphanumericp (mark-text text)) 2)))

(defun text-after (shape marks)
  "The mark drawn straight after the filled SHAPE among MARKS (a page's, in
the order drawn), or NIL."
  (and (< (mark-order shape) (length marks)) (aref marks (mark-order shape))))

(defun label-p (run shape marks)
  "True when RUN, a run of text the filled SHAPE lies over, is a label of its
own under another. RUN is drawn straight after a box of its own, a shape of
SHAPE's kind (COVER-CLASS) lying under all of it and no more than RUN's
height beyond it each way. SHAPE is followed straight away by text of its
own that shows (OWN-TEXT-SHOWS-P), as a drawing lays labels, each a box and
its text, one over another. MARKS are the page's, in the order drawn."
  (let ((before (and (> (mark-order run) 1) (aref marks (- (mark-order run) 2))))
        (after (text-after shape marks)))
    (and before after (mark-frame run)
         (cover-shape-p before)
         (equal (cover-class (mark-colour before)) (cover-class (mark-colour shape)))
         (own-text-shows-p after shape run) (mark-frame after)
         (tight-round-p before run)
         (multiple-value-bind (x y) (run-middle after)
           (covered-point-p (list (make-coverage shape)) x y)))))

(defun stamp-p (run shape marks)
  "True when the filled SHAPE lying over RUN, a run of text, is a stamp or a
note laid across it. It is followed straight away by text of its own that
shows (OWN-TEXT-SHOWS-P), whose middle lies within its box (in a ring's
hole, as a round stamp's). That text is turned from RUN by
*BACKGROUND-TURN* degrees or more, as a stamp is set at a slant over what
it marks. New text set in place of old lies along the old line. MARKS are
the page's, in the order drawn."
  (let ((after (text-after shape marks)))
    (and after (mark-frame run) (own-text-shows-p after shape run) (mark-frame after)
         (>= (turn-between (run-angle after) (run-angle run)) *background-turn*)
         (multiple-value-bind (x y) (run-middle after)
           (and (<= (mark-x0 shape) x (mark-x1 shape)) (<= (mark-y0 shape) y (mark-y1 shape)))))))

(defun tight-round-p (shape text &key (across t))
  "True when the filled SHAPE lies tight round TEXT, a run of text: under
all of its middle, and beyond its frame by no more than its height above
and below, and when ACROSS, to either side, as a pill or a field box is
drawn round its own text."
  (let ((reach (frame-box (mark-frame text) 0 1 0 1)) (height (mark-size text)))
    (and (<= (mark-x0 shape) (first reach)) (<= (third reach) (mark-x1 shape))
         (<= (mark-y0 shape) (+ (second reach) (* 0.1 height))) (<= (- (fourth reach) (* 0.4 height)) (mark-y1 shape))
         (or (not across)
             (and (<= (- (first reach) height) (mark-x0 shape)) (<= (mark-x1 shape) (+ (third reach) height))))
         (<= (- (second reach) height) (mark-y0 shape)) (<= (mark-y1 shape) (+ (fourth reach) height)))))

(defparameter *rule-characters* "_.-‐–—…·"
  "The characters a line to write on is printed with: underscores, dots and dashes.")

(defun rule-run-p (run)
  "True when RUN is a line to write on, printed in text: four or more of
*RULE-CHARACTERS* and nothing else but spaces."
  (let ((text (string-trim " " (mark-text run))))
    (and (>= (length text) 4)
         (every (lambda (c) (or (char= c #\Space) (find c *rule-characters*))) text))))

(defun hint-run-p (run own)
  "True when RUN is a hint printed beside a line to write on: no more than
0.7 of the height of OWN, the text written in the field, and wholly in
brackets or light (LIGHT-P), as \"(write in block letters)\" is."
  (let ((text (string-trim " " (mark-text run))))
    (and (<= (mark-size run) (* 0.7 (mark-size own)))
         (or (and (plusp (length text)) (char= (char text 0) #\() (char= (char text (1- (length text))) #\)))
             (light-p (mark-colour run))))))

(defun form-field-p (runs shape marks)
  "True when the filled SHAPE over RUNS is a form field filled in, as a form
flattened into its page draws one. The box is followed straight away by its
value, text that shows (OWN-TEXT-SHOWS-P), the box tight round it in height
\(within the value's height above and below) and wider than it. What it
hides is a line to write on (RULE-RUN-P), with a hint beside it at most
\(HINT-RUN-P). MARKS are the page's, in the order drawn."
  (let ((value (text-after shape marks)))
    (and value (mark-frame value) (some #'rule-run-p runs)
         (every (lambda (run) (own-text-shows-p value shape run)) (remove-if-not #'rule-run-p runs))
         (every (lambda (run) (or (rule-run-p run) (hint-run-p run value))) runs)
         (tight-round-p shape value :across nil))))

(defun map-label-p (run shape marks counts orders)
  "True when the filled SHAPE over RUN is a label laid on a map. It is a pill
tight round its own text (TIGHT-ROUND-P), which follows it straight away
and shows (OWN-TEXT-SHOWS-P). It lies over RUN set at the same angle as a
street's name, written on the page three times or more, with every text
drawn before it written three times or more too. These are names laid down
first, under the labels, not a line of the document's body. MARKS are the
page's, in the order drawn, COUNTS the TEXT-COUNTS of its runs of text and
ORDERS their RUN-ORDERS."
  (let ((label (text-after shape marks)))
    (flet ((repeated-p (m) (>= (gethash (mark-text m) counts 0) 3)))
      (and label (mark-frame label) (mark-frame run)
           (own-text-shows-p label shape run) (tight-round-p shape label)
           (< (turn-between (run-angle label) (run-angle run)) *background-turn*)
           (repeated-p run)
           (let ((unrepeated (third orders))) (or (null unrepeated) (>= unrepeated (mark-order run))))))))
